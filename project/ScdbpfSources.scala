import sbt._
import java.nio.file.{Files, LinkOption, StandardCopyOption}
import java.security.MessageDigest
import java.util.zip.ZipInputStream

/** Rebuild scdbpf from reviewed upstream sources, never from its binary JAR. */
object ScdbpfSources {
  val excluded = Set("scdbpf/internal/QfsCompression.scala", "scdbpf/QfsDecompression.java", "scdbpf/DbpfPackager.scala")
  def sha256(bytes: Array[Byte]): String = MessageDigest.getInstance("SHA-256").digest(bytes).map(b => f"${b & 255}%02x").mkString
  def noSymlinkAncestors(path: File): Unit = {
    var current = path.toPath.toAbsolutePath
    while (current != null) {
      require(!Files.isSymbolicLink(current), s"Source preparation path has a symlink ancestor: $current")
      current = current.getParent
    }
  }
  def regular(path: File): Boolean = Files.isRegularFile(path.toPath, LinkOption.NOFOLLOW_LINKS)
  def verify(path: File, hash: String): Unit = {
    require(regular(path) && path.length > 0 && path.length <= 10000000, s"Not a regular source archive: $path")
    require(sha256(IO.readBytes(path)) == hash, s"scdbpf source checksum mismatch: $path; move it aside and retry")
  }
  def archive(base: File, log: Logger): File = synchronized {
    val properties = new java.util.Properties
    IO.load(properties, base / "fork/scdbpf/upstream.properties")
    val version = properties.getProperty("version")
    val hash = properties.getProperty("sha256")
    require(version != null && version.matches("[0-9]+\\.[0-9]+\\.[0-9]+"), "Invalid scdbpf source version")
    require(hash != null && hash.matches("[a-f0-9]{64}"), "Invalid scdbpf source SHA-256")
    val metadata = new java.util.Properties
    IO.load(metadata, base / "src/main/resources/ch/jevans/sc4menu/app.properties")
    require(metadata.getProperty("scdbpf.version") == version, "scdbpf source and app version pins disagree")
    val revision = properties.getProperty("revision")
    require(revision != null && revision.matches("[a-f0-9]{40}"), "Invalid scdbpf upstream revision")
    val provenance = IO.read(base / "licenses/third-party/scdbpf-source-fork.txt")
    require(provenance.contains(s"Upstream: io.github.memo33:scdbpf_3:$version source archive") &&
      provenance.contains(s"Revision: $revision") && provenance.contains(s"Source SHA-256: $hash"),
      "scdbpf source provenance notice and upstream pin disagree")
    val cache = base / ".build-cache/scdbpf"
    noSymlinkAncestors(cache)
    IO.createDirectory(cache)
    require(!Files.isSymbolicLink(cache.toPath), "Source cache must not be a symlink")
    val file = cache / s"scdbpf_3-$version-sources.jar"
    if (!Files.exists(file.toPath, LinkOption.NOFOLLOW_LINKS)) {
      val url = s"https://repo.maven.apache.org/maven2/io/github/memo33/scdbpf_3/$version/scdbpf_3-$version-sources.jar"
      log.info(s"Downloading pinned scdbpf $version source archive")
      val temp = Files.createTempFile(cache.toPath, ".download-", ".jar")
      try {
        // Use the same documented curl transport as tools/sbt (including proxy support).
        val process = new ProcessBuilder("curl", "--fail", "--silent", "--show-error",
          "--proto", "=https", "--connect-timeout", "15", "--max-time", "120",
          "--retry", "2", "--output", temp.toString, url).inheritIO().start()
        try require(process.waitFor() == 0, "scdbpf source download failed; check network access and retry")
        finally if (process.isAlive) process.destroyForcibly().waitFor()
        verify(temp.toFile, hash)
        Files.move(temp, file.toPath, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING)
      } finally Files.deleteIfExists(temp)
    }
    verify(file, hash)
    file
  }
  /** Validate the entire archive before producing any managed files. */
  def contents(file: File): Map[String, Array[Byte]] = {
    val input = new ZipInputStream(Files.newInputStream(file.toPath))
    val entries = scala.collection.mutable.Map.empty[String, Array[Byte]]
    try {
      var entry = input.getNextEntry
      while (entry != null) {
        val name = entry.getName
        require(!name.startsWith("/") && !name.contains("\\") && !name.contains(":") && !name.stripSuffix("/").split("/", -1).exists(p => p.isEmpty || p == "." || p == ".."), s"Unsafe source archive path: $name")
        if (!entry.isDirectory) {
          require(!entries.contains(name), s"Duplicate source archive path: $name")
          val bytes = input.readNBytes(10000001)
          require(bytes.length <= 10000000, s"Oversized source entry: $name")
          entries(name) = bytes
        }
        entry = input.getNextEntry
      }
    } finally input.close()
    require(excluded.subsetOf(entries.keySet.toSet), "Upstream codec layout changed; review exclusions and replacements")
    entries.toMap
  }
  def writeManaged(root: File, files: Map[String, Array[Byte]]): Seq[File] = {
    noSymlinkAncestors(root)
    require(!Files.isSymbolicLink(root.toPath), s"Managed source root must not be a symlink: $root")
    val existing = (root ** "*").get
    require(existing.forall(f => !Files.isSymbolicLink(f.toPath)), "Managed source tree contains a symlink")
    val targets = files.map { case (name, bytes) =>
      val target = root / name
      if (!target.isFile || !java.util.Arrays.equals(IO.readBytes(target), bytes)) IO.write(target, bytes)
      target
    }.toSeq
    existing.filter(_.isFile).filterNot(targets.contains).foreach(IO.delete)
    targets
  }
  def sources(base: File, destination: File, log: Logger): Seq[File] = {
    val entries = contents(archive(base, log))
    val sources = entries.filter { case (name, _) => (name.endsWith(".scala") || name.endsWith(".java")) && !excluded(name) }
    val patches = IO.readLines(base / "fork/scdbpf/source-patches.tsv").filterNot(l => l.trim.isEmpty || l.startsWith("#"))
    val patched = patches.foldLeft(sources) { (result, row) =>
      val fields = row.split("\t", -1)
      require(fields.length == 3 && result.contains(fields(0)), "Invalid scdbpf source patch")
      val text = new String(result(fields(0)), java.nio.charset.StandardCharsets.UTF_8)
      require(fields(1).nonEmpty && text.indexOf(fields(1)) >= 0 && text.indexOf(fields(1)) == text.lastIndexOf(fields(1)),
        s"scdbpf patch preimage changed: ${fields(0)}")
      result.updated(fields(0), text.replace(fields(1), fields(2)).getBytes(java.nio.charset.StandardCharsets.UTF_8))
    }
    writeManaged(destination, patched)
  }
  def resources(base: File, destination: File, log: Logger): Seq[File] = {
    val entries = contents(archive(base, log))
    writeManaged(destination, entries.filter { case (name, _) => !name.startsWith("META-INF/") && !name.endsWith(".scala") && !name.endsWith(".java") })
  }
  def checks(log: Logger): Unit = {
    val dir = IO.createTemporaryDirectory.getCanonicalFile
    def rejects(body: => Unit): Unit = {
      val failed = try { body; false } catch { case _: IllegalArgumentException => true }
      require(failed, "Expected source preparation to reject invalid input")
    }
    def zip(name: String, paths: Seq[String]): File = {
      val file = dir / name
      val output = new java.util.zip.ZipOutputStream(Files.newOutputStream(file.toPath))
      try paths.foreach { path =>
        output.putNextEntry(new java.util.zip.ZipEntry(path))
        output.write("source".getBytes(java.nio.charset.StandardCharsets.UTF_8))
        output.closeEntry()
      } finally output.close()
      file
    }
    try {
      val valid = zip("valid.jar", excluded.toSeq :+ "scdbpf/Example.scala")
      verify(valid, sha256(IO.readBytes(valid)))
      rejects { verify(valid, "0" * 64) }
      require(contents(valid).keySet == excluded + "scdbpf/Example.scala")
      rejects { contents(zip("missing.jar", Seq("Example.scala"))); () }
      rejects { contents(zip("traversal.jar", excluded.toSeq :+ "../outside.scala")); () }
      rejects { contents(zip("absolute.jar", excluded.toSeq :+ "/outside.scala")); () }
      rejects { contents(zip("backslash.jar", excluded.toSeq :+ "a\\b.scala")); () }
      val managed = dir / "managed"
      writeManaged(managed, Map("old.scala" -> Array[Byte](1)))
      val expected = Map("new.scala" -> Array[Byte](2))
      writeManaged(managed, expected)
      require(!(managed / "old.scala").exists && IO.readBytes(managed / "new.scala").toSeq == Seq[Byte](2))
      val link = dir / "link"
      Files.createSymbolicLink(link.toPath, valid.toPath)
      rejects { noSymlinkAncestors(link / "child"); () }
      rejects { verify(link, sha256(IO.readBytes(valid))) }
      Files.createSymbolicLink((managed / "linked.scala").toPath, valid.toPath)
      rejects { writeManaged(managed, expected); () }
      require(valid.isFile, "Symlink guard removed the external target")
      log.info("scdbpf source preparation checks passed (checksum/layout/traversal/stale files/symlinks)")
    } catch {
      case error: Exception => log.trace(error); log.error(error.toString); throw error
    } finally IO.delete(dir)
  }

}

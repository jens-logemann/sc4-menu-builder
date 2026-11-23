import java.util.Locale

def appMetadataValue(key: String): String = {
  val properties = new java.util.Properties()
  IO.load(properties, file("src/main/resources/ch/jevans/sc4menu/app.properties"))
  Option(properties.getProperty(key)).filter(_.nonEmpty).getOrElse {
    sys.error(s"Missing app metadata key '$key'")
  }
}

ThisBuild / organization := "ch.jevans"
ThisBuild / scalaVersion := appMetadataValue("scala.version")
ThisBuild / version := appMetadataValue("app.version")
ThisBuild / Test / parallelExecution := false

ThisBuild / scalacOptions ++= Seq(
  "-deprecation",
  "-feature",
  "-unchecked",
  "-Wunused:imports"
)

lazy val verifyScdbpfSources = taskKey[Unit]("Verify source preparation checksum, extraction and filesystem guards")
lazy val ownedTestHome = taskKey[File]("Create the application test JVM's disposable runtime home")

lazy val scdbpfFork = (project in file("fork/scdbpf"))
  .settings(
    name := "scdbpf-local",
    publish / skip := true,
    verifyScdbpfSources := ScdbpfSources.checks(streams.value.log),
    libraryDependencies ++= Seq(
      "org.scala-lang.modules" %% "scala-collection-compat" % "2.9.0",
      "io.github.memo33" % "scala-unsigned_2.13" % "0.2.0",
      "org.parboiled" % "parboiled-scala_2.13" % appMetadataValue("parboiled.version"),
      "io.github.memo33" % "jsquish" % appMetadataValue("jsquish.version"),
      "org.scalameta" %% "munit" % appMetadataValue("munit.version") % Test
    ),
    Compile / sourceGenerators += Def.task {
      ScdbpfSources.sources((LocalRootProject / baseDirectory).value,
        (Compile / sourceManaged).value / "upstream-scdbpf", streams.value.log)
    }.taskValue,
    Compile / resourceGenerators += Def.task {
      ScdbpfSources.resources((LocalRootProject / baseDirectory).value,
        (Compile / resourceManaged).value, streams.value.log)
    }.taskValue
  )

lazy val root = (project in file("."))
  .dependsOn(scdbpfFork)
  .aggregate(scdbpfFork)
  .settings(
    name := "sc4-menu-builder",
    licenses := Seq("MIT" -> url("https://opensource.org/license/mit")),
    libraryDependencies ++= Seq(
      "org.parboiled" % "parboiled-scala_2.13" % appMetadataValue("parboiled.version"),
      "io.github.memo33" % "jsquish" % appMetadataValue("jsquish.version"),
      "com.formdev" % "flatlaf" % appMetadataValue("flatlaf.version"),
      "org.scalameta" %% "munit" % appMetadataValue("munit.version") % Test
    ),
    Compile / mainClass := Some("ch.jevans.sc4menu.ui.MainApp"),
    Test / fork := true,
    Test / baseDirectory := baseDirectory.value,
    Test / ownedTestHome := {
      val home = TestRuntime.createHome()
      streams.value.log.info(s"Isolated test home: $home")
      home
    },
    Test / javaOptions ++= Seq(
      "-Djava.awt.headless=true",
      s"-Dsc4.menu.builder.home=${(Test / ownedTestHome).value.getAbsolutePath}"
    ),
    Test / testOptions += {
      val home = (Test / ownedTestHome).value
      Tests.Cleanup(() => TestRuntime.removeHome(home))
    },
    assembly / mainClass := (Compile / mainClass).value,
    assembly / test := {},
    assembly / assemblyJarName := s"${name.value}-${version.value}.jar",
    assembly / assemblyOutputPath := baseDirectory.value / "dist" / (assembly / assemblyJarName).value,
    Compile / resourceGenerators += Def.task {
      val base = baseDirectory.value
      val licenseRoot = base / "licenses" / "third-party"
      val inventory = licenseRoot / "artifacts.tsv"
      val records = IO.readLines(inventory).filterNot(line => line.trim.isEmpty || line.startsWith("#"))
        .map { line =>
          val fields = line.split("\t", -1)
          require(fields.length == 3, s"Invalid dependency-license inventory row: $line")
          (fields(0), fields(1), fields(2).split(",").toVector)
        }
      require(records.map(_._1).distinct.size == records.size, "Duplicate dependency-license inventory entries")
      val jars = (Runtime / externalDependencyClasspath).value.map(_.data).filter(f => f.isFile && f.getName.endsWith(".jar"))
      require(jars.map(_.getName).sorted == records.map(_._1).sorted,
        "Runtime dependencies changed; review and update THIRD_PARTY_NOTICES.md and licenses/third-party/artifacts.tsv")
      val expected = records.map(r => r._1 -> r).toMap
      jars.foreach { jar =>
        val (_, hash, files) = expected(jar.getName)
        val actual = java.security.MessageDigest.getInstance("SHA-256").digest(IO.readBytes(jar))
          .map(b => f"${b & 0xff}%02x").mkString
        require(actual == hash, s"Dependency bytes changed: ${jar.getName}; repeat the license audit")
        files.foreach { name =>
          require(name.matches("[A-Za-z0-9._-]+") && (licenseRoot / name).isFile,
            s"Missing or invalid dependency notice: $name")
        }
      }
      Vector("scdbpf-MIT.txt", "pureimage-MIT.txt", "apache-2.0.txt", "dbpfsharp-MIT.txt",
        "dbpfsharp-zlib.txt", "scdbpf-source-fork.txt").foreach { name =>
        require((licenseRoot / name).isFile, s"Missing source-fork notice: $name")
      }
      val sources = Vector(base / "LICENSE", base / "THIRD_PARTY_NOTICES.md") ++ (licenseRoot ** "*").get.filter(_.isFile)
      require(sources.forall(_.isFile), "Missing third-party notice sources")
      val destination = (Compile / resourceManaged).value / "META-INF" / "sc4-menu-builder"
      IO.delete(destination)
      sources.map { source =>
        val relative = IO.relativize(base, source).get
        val target = destination / relative
        IO.copyFile(source, target)
        target
      }
    }.taskValue,
    assembly / assemblyMergeStrategy := {
      case PathList("META-INF", "sc4-menu-builder", _*) =>
        MergeStrategy.deduplicate
      case PathList("META-INF", "MANIFEST.MF") =>
        MergeStrategy.discard
      case PathList("META-INF", "services", _*) =>
        MergeStrategy.filterDistinctLines
      case PathList("META-INF", "versions", files @ _*) if files.lastOption.contains("module-info.class") =>
        MergeStrategy.discard
      case PathList("module-info.class") =>
        MergeStrategy.discard
      case PathList("META-INF", files @ _*) if files.exists(isSignatureFile) =>
        MergeStrategy.discard
      case path =>
        val defaultStrategy = (assembly / assemblyMergeStrategy).value
        defaultStrategy(path)
    }
  )

def isSignatureFile(path: String): Boolean = {
  val lower = path.toLowerCase(Locale.ROOT)
  lower.endsWith(".sf") || lower.endsWith(".dsa") || lower.endsWith(".rsa")
}

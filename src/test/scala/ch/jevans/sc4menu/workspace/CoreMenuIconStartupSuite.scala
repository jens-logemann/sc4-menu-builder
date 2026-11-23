package ch.jevans.sc4menu.workspace

import ch.jevans.sc4menu.cache.CoreMenuIconCache
import ch.jevans.sc4menu.config.AppConfig
import ch.jevans.sc4menu.testing.CoreMenuIconFixture

import java.net.URLClassLoader
import java.nio.file.{Files, Path}
import java.util.concurrent.TimeUnit

class CoreMenuIconStartupSuite extends munit.FunSuite:
  test("production startup extracts, caches and publishes icons in an isolated application home") {
    val root = Files.createTempDirectory("sc4-core-icon-startup")
    try
      CoreMenuIconFixture.writeGame(root.resolve("game"))
      // AppPaths is lazy global state: isolate the entire production pipeline in another JVM.
      val loaderPaths = Iterator.iterate(getClass.getClassLoader)(_.getParent).takeWhile(_ != null)
        .collect { case loader: URLClassLoader => loader.getURLs.toVector }.flatten
        .filter(_.getProtocol == "file").map(url => Path.of(url.toURI).toString).toVector.distinct
      val processPaths = System.getProperty("java.class.path", "").split(java.io.File.pathSeparator).toVector.filter(_.nonEmpty)
      val classpath = (loaderPaths ++ processPaths).distinct.mkString(java.io.File.pathSeparator)
      val log = root.resolve("probe.log")
      val process = new ProcessBuilder(
        Path.of(System.getProperty("java.home"), "bin", "java").toString,
        s"-Dsc4.menu.builder.home=${root.resolve("app")}", "-Djava.awt.headless=true",
        "-cp", classpath, "ch.jevans.sc4menu.workspace.CoreMenuIconStartupProbe", root.toString
      ).redirectErrorStream(true).redirectOutput(log.toFile).start()
      try
        assert(process.waitFor(30, TimeUnit.SECONDS), "Snapshot probe timed out")
        assertEquals(process.exitValue(), 0, Files.readString(log))
      finally if process.isAlive then process.destroyForcibly().waitFor()
    finally CoreMenuIconFixture.deleteTree(root)
  }

object CoreMenuIconStartupProbe:
  def main(args: Array[String]): Unit =
    val root = Path.of(args(0))
    val plugins = Files.createDirectories(root.resolve("plugins"))
    val config = AppConfig.Default.copy(gameDataFolder = Some(root.resolve("game")), localeDatFile = None, pluginsFolder = plugins,
      canonicalTreeSourceFolder = None, buttonOverlaySourceFolder = None, outputFolder = root.resolve("output"))
    val cold = MenuBuilderSnapshot.load(config, parallelism = 1)
    require(cold.coreMenuIcons.parentIcons.size == 18)
    require(cold.coreMenuIcons.groupIcons.size == 5)
    require(cold.coreMenuIcons.diagnostics.isEmpty)
    require(Files.isRegularFile(CoreMenuIconCache.DefaultPath))
    require(CoreMenuIconCache.DefaultPath.startsWith(root.resolve("app")))
    val warm = MenuBuilderSnapshot.load(config, parallelism = 1)
    require(warm.coreMenuIcons.parentIcons.size == 18)
    val iconPhase = warm.phaseTimings.find(_.label == "snapshot: core menu icon resolution").get
    require(iconPhase.details.contains("source" -> "local cache"))
    val unavailable = MenuBuilderSnapshot.load(config.copy(gameDataFolder = None), parallelism = 1)
    require(unavailable.coreMenuIcons.parentIcons.isEmpty)
    require(unavailable.coreMenuIcons.groupIcons.isEmpty)

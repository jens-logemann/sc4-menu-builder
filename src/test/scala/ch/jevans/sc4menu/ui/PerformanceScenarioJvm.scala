package ch.jevans.sc4menu.ui

import java.net.URLClassLoader
import java.nio.file.{Files, Path}
import java.util.concurrent.TimeUnit
import scala.jdk.CollectionConverters.*

private[ui] object PerformanceScenarioJvm extends munit.Assertions:
  def runProbe(className: String, probe: String): Unit =
    withRoot { root =>
      val (exit, log) = run(root, className, Vector(probe, root.toString))
      assertEquals(exit, 0, log)
    }

  def run(root: Path, className: String, args: Vector[String]): (Int, String) =
    val loaders = Iterator.iterate(getClass.getClassLoader)(_.getParent).takeWhile(_ != null)
      .collect { case loader: URLClassLoader => loader.getURLs.toVector }.flatten
      .filter(_.getProtocol == "file").map(url => Path.of(url.toURI).toString).toVector
    val processPaths = System.getProperty("java.class.path", "").split(java.io.File.pathSeparator).toVector.filter(_.nonEmpty)
    val classpath = (loaders ++ processPaths).distinct.mkString(java.io.File.pathSeparator)
    val log = root.resolve("process.log")
    val command = Vector(Path.of(System.getProperty("java.home"), "bin", "java").toString,
      s"-Dsc4.menu.builder.home=${root.resolve("app")}", "-Djava.awt.headless=true", "-cp", classpath, className) ++ args
    val process = new ProcessBuilder(command*).redirectErrorStream(true).redirectOutput(log.toFile).start()
    try
      assert(process.waitFor(30, TimeUnit.SECONDS), s"$className timed out")
      process.exitValue() -> Files.readString(log)
    finally if process.isAlive then process.destroyForcibly().waitFor()

  def withRoot(body: Path => Unit): Unit =
    val root = Files.createTempDirectory("performance-jvm-")
    try body(root)
    finally
      val stream = Files.walk(root)
      try stream.iterator().asScala.toVector.sortBy(_.getNameCount).reverse.foreach(Files.delete(_))
      finally stream.close()

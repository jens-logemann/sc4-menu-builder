package ch.jevans.sc4menu.architecture

import ch.jevans.sc4menu.config.AppPaths

import java.awt.GraphicsEnvironment
import java.nio.file.{Files, Path}

class TestRuntimePolicySuite extends munit.FunSuite:
  test("test JVM initializes AWT in headless mode") {
    assertEquals(System.getProperty("java.awt.headless"), "true")
    assert(GraphicsEnvironment.isHeadless)
  }

  test("default runtime paths resolve into an owned temporary test home") {
    val configured = Option(System.getProperty(AppPaths.HomeProperty))
    assert(configured.nonEmpty, "Build must configure an isolated app home before loading application classes")
    val home = Path.of(configured.get).toAbsolutePath.normalize()
    val checkout = Path.of(System.getProperty("user.dir")).toAbsolutePath.normalize()
    assert(Files.isDirectory(home))
    assert(!home.startsWith(checkout), "Test runtime must not use checkout settings/cache/logs")
    assertEquals(AppPaths.baseDirectory, home)
    assert(AppPaths.settingsFile.startsWith(home))
    assert(AppPaths.cacheDirectory.startsWith(home))
    assert(AppPaths.logFile.startsWith(home))
  }
end TestRuntimePolicySuite

package ch.jevans.sc4menu.logging

import ch.jevans.sc4menu.logging.AppLogger

import java.nio.file.Files

class AppLoggerSuite extends munit.FunSuite:
  test("writes a local log file") {
    withIsolatedLogger("sc4-menu-log") { (root, logFile) =>
      assertEquals(AppLogger.configure(logFile), Right(logFile))
      val logger = AppLogger.loggerFor(classOf[AppLoggerSuite])

      logger.info("hello log")
      AppLogger.flush()

      assert(Files.exists(logFile))
      val text = Files.readString(logFile)
      assert(text.contains("INFO"))
      assert(text.contains("hello log"))
    }
  }

  test("rotates an oversized log before opening a new handler") {
    withIsolatedLogger("sc4-menu-log-rotation") { (root, logFile) =>
      Files.writeString(logFile, "old log data")

      assertEquals(AppLogger.configure(logFile, maxLogBytes = 4, rotatingLogCount = 2), Right(logFile))
      AppLogger.loggerFor(classOf[AppLoggerSuite]).info("new log data")
      AppLogger.flush()

      assert(Files.exists(logFile))
      assert(Files.exists(root.resolve("app.log.1")))
      assert(Files.readString(root.resolve("app.log.1")).contains("old log data"))
      assert(Files.readString(logFile).contains("new log data"))
    }
  }

  private def withIsolatedLogger(prefix: String)(test: (java.nio.file.Path, java.nio.file.Path) => Unit): Unit =
    AppLogger.synchronized {
      val root = Files.createTempDirectory(prefix)
      val logFile = root.resolve("app.log")
      try test(root, logFile)
      finally
        AppLogger.close()
        val files = Files.list(root)
        try files.forEach(path => Files.deleteIfExists(path))
        finally files.close()
        Files.deleteIfExists(root)
    }
end AppLoggerSuite

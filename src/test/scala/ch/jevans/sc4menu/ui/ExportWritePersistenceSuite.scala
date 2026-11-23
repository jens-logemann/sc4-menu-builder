package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.menu.MenuExportWriteResult
import java.nio.file.Path
import java.util.logging.{Handler, LogRecord, Logger}

class ExportWritePersistenceSuite extends munit.FunSuite:
  private val result = MenuExportWriteResult(Path.of("output.dat"), 1, 2, 3)
  private def logger =
    val value = Logger.getAnonymousLogger()
    value.setUseParentHandlers(false)
    value

  test("persistence exception keeps committed output and produces a localized warning") {
    val log = logger
    var observed: Throwable = null
    log.addHandler(new Handler:
      override def publish(record: LogRecord): Unit = observed = record.getThrown
      override def flush(): Unit = ()
      override def close(): Unit = ()
    )
    val error = IllegalStateException("synthetic save failure")
    val completion = ExportWritePersistence.complete(result, _ => throw error, log)
    assertEquals(completion.result, result)
    assertEquals(completion.warnings, Vector(I18n.text("managedProject.saveAfterExport.failed", "synthetic save failure")))
    assert(observed eq error)
  }

  test("empty exception message uses its class and cannot discard committed output") {
    val completion = ExportWritePersistence.complete(result, _ => throw IllegalStateException(), logger)
    assertEquals(completion.result, result)
    assertEquals(completion.warnings, Vector(I18n.text("managedProject.saveAfterExport.failed", "IllegalStateException")))
  }

  test("diagnostic handler failure cannot replace the committed output outcome") {
    val log = logger
    log.addHandler(new Handler:
      override def publish(record: LogRecord): Unit = throw IllegalStateException("handler failure")
      override def flush(): Unit = ()
      override def close(): Unit = ()
    )
    val completion = ExportWritePersistence.complete(result, _ => throw IllegalStateException("save failure"), log)
    assertEquals(completion.result, result)
    assertEquals(completion.warnings, Vector(I18n.text("managedProject.saveAfterExport.failed", "save failure")))
  }

  test("interruption is not converted into an ordinary save warning") {
    val error = InterruptedException("interrupted")
    var observed: InterruptedException = null
    try ExportWritePersistence.complete(result, _ => throw error, logger)
    catch case value: InterruptedException => observed = value
    assert(observed eq error)
  }

  test("normal persistence warnings are preserved and callback runs once with written path") {
    var calls = 0
    val completion = ExportWritePersistence.complete(result, path => {
      assertEquals(path, result.output)
      calls += 1
      Vector("first", "second")
    }, logger)
    assertEquals(calls, 1)
    assertEquals(completion, ExportWriteCompletion(result, Vector("first", "second")))
  }

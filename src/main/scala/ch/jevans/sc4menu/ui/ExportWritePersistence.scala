package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.menu.MenuExportWriteResult
import java.nio.file.Path
import java.util.logging.{Level, Logger}
import scala.util.control.NonFatal

/** Completes managed persistence after the DAT has already been committed. */
private[ui] object ExportWritePersistence:
  def complete(result: MenuExportWriteResult, afterWrite: Path => Vector[String], logger: Logger): ExportWriteCompletion =
    val warnings =
      try afterWrite(result.output)
      catch
        case NonFatal(error) =>
          // A failed diagnostic handler must not discard the committed output result.
          try logger.log(Level.WARNING, "Managed project save failed after DBPF output was written", error)
          catch case NonFatal(_) => ()
          val message = Option(error.getMessage).filter(_.nonEmpty).getOrElse(error.getClass.getSimpleName)
          Vector(I18n.text("managedProject.saveAfterExport.failed", message))
    ExportWriteCompletion(result, warnings)

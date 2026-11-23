package ch.jevans.sc4menu.logging

import ch.jevans.sc4menu.config.AppPaths

import java.io.PrintWriter
import java.io.StringWriter
import java.nio.file.{Files, Path, StandardCopyOption}
import java.time.ZoneId
import java.time.format.DateTimeFormatter
import java.util.logging.{FileHandler, Formatter, Level, LogRecord, Logger}
import scala.util.control.NonFatal

object AppLogger:
  val Name: String = "ch.jevans.sc4menu"
  def DefaultLogFile: Path = AppPaths.logFile
  val DefaultMaxLogBytes: Long = 2L * 1024L * 1024L
  val DefaultRotatingLogCount: Int = 5

  private var configured = false

  def configure(
      logFile: Path = DefaultLogFile,
      maxLogBytes: Long = DefaultMaxLogBytes,
      rotatingLogCount: Int = DefaultRotatingLogCount
  ): Either[String, Path] =
    try
      Option(logFile.getParent).foreach(Files.createDirectories(_))
      val root = Logger.getLogger(Name)
      root.synchronized {
        closeHandlers(root)
        rotateIfNeeded(logFile, maxLogBytes, rotatingLogCount)
        val handler = FileHandler(logFile.toString, true)
        handler.setEncoding("UTF-8")
        handler.setFormatter(OneLineFormatter)
        handler.setLevel(Level.ALL)
        root.addHandler(handler)
        root.setLevel(Level.ALL)
        root.setUseParentHandlers(false)
        configured = true
      }
      Right(logFile)
    catch
      case NonFatal(error) =>
        Left(Option(error.getMessage).filter(_.nonEmpty).getOrElse(error.getClass.getSimpleName))

  def loggerFor(owner: Class[?]): Logger =
    Logger.getLogger(owner.getName)

  def flush(): Unit =
    Logger.getLogger(Name).getHandlers.foreach(_.flush())

  def close(): Unit =
    val root = Logger.getLogger(Name)
    root.synchronized {
      closeHandlers(root)
      configured = false
    }

  def isConfigured: Boolean = configured

  private def closeHandlers(root: Logger): Unit =
    root.getHandlers.foreach { handler =>
      root.removeHandler(handler)
      handler.close()
    }

  private def rotateIfNeeded(logFile: Path, maxLogBytes: Long, rotatingLogCount: Int): Unit =
    if maxLogBytes > 0 && rotatingLogCount > 0 && Files.exists(logFile) && Files.size(logFile) >= maxLogBytes then
      val oldest = rotatedPath(logFile, rotatingLogCount)
      Files.deleteIfExists(oldest)
      (rotatingLogCount - 1 to 1 by -1).foreach { index =>
        val source = rotatedPath(logFile, index)
        if Files.exists(source) then
          Files.move(source, rotatedPath(logFile, index + 1), StandardCopyOption.REPLACE_EXISTING)
      }
      Files.move(logFile, rotatedPath(logFile, 1), StandardCopyOption.REPLACE_EXISTING)

  private def rotatedPath(logFile: Path, index: Int): Path =
    logFile.resolveSibling(s"${logFile.getFileName}.$index")

private object OneLineFormatter extends Formatter:
  private val Timestamp =
    DateTimeFormatter.ISO_OFFSET_DATE_TIME.withZone(ZoneId.systemDefault())

  override def format(record: LogRecord): String =
    val loggerName = Option(record.getLoggerName).getOrElse("")
    val source =
      if loggerName.startsWith(AppLogger.Name) then loggerName.stripPrefix(AppLogger.Name).stripPrefix(".")
      else loggerName
    val throwable =
      Option(record.getThrown)
        .map { error =>
          val writer = StringWriter()
          error.printStackTrace(PrintWriter(writer))
          System.lineSeparator() + writer.toString
        }
        .getOrElse("")

    s"${Timestamp.format(record.getInstant)} ${record.getLevel.getName} [$source] ${formatMessage(record)}$throwable${System.lineSeparator()}"

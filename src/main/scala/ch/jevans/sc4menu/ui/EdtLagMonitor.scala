package ch.jevans.sc4menu.ui

import javax.swing.Timer
import scala.concurrent.duration.Duration

final class EdtLagMonitor(logger: java.util.logging.Logger):
  private val intervalMillis = 100
  private val warningMillis = 350
  private var lastTickNanos = System.nanoTime()
  private val timer = Timer(
    intervalMillis,
    _ =>
      val now = System.nanoTime()
      val elapsedMillis = Duration.fromNanos(now - lastTickNanos).toMillis
      val lagMillis = elapsedMillis - intervalMillis
      if lagMillis >= warningMillis then logger.warning(s"EDT lag detected: ${lagMillis} ms")
      lastTickNanos = now
  )

  timer.setCoalesce(true)

  def start(): Unit =
    lastTickNanos = System.nanoTime()
    timer.start()

  def stop(): Unit =
    timer.stop()

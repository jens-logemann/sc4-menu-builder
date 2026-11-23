package ch.jevans.sc4menu.perf

import scala.collection.mutable
import scala.concurrent.duration.Duration

final case class PerformanceSpan(
    label: String,
    elapsed: Duration,
    details: Vector[(String, String)] = Vector.empty
)

final case class PerformanceEvent(
    label: String,
    at: Duration,
    details: Vector[(String, String)] = Vector.empty
)

final case class PerformanceReport(
    label: String,
    spans: Vector[PerformanceSpan],
    events: Vector[PerformanceEvent],
    wallClock: Duration,
    details: Vector[(String, String)] = Vector.empty
):
  def totalMeasured: Duration =
    spans.foldLeft(Duration.Zero: Duration)(_ + _.elapsed)

  def lines: Vector[String] =
    Vector(s"Performance report: $label") ++
      detailLines(details, prefix = "") ++
      Vector(s"Wall clock: ${PerformanceTiming.format(wallClock)}") ++
      Option.when(events.nonEmpty)("") ++
      eventLines ++
      Option.when(spans.nonEmpty)("") ++
      spanLines ++
      Option.when(spans.nonEmpty)(s"Total recorded spans: ${PerformanceTiming.format(totalMeasured)} (nested spans may overlap)")

  private def eventLines: Vector[String] =
    if events.isEmpty then Vector.empty
    else
      Vector("Events:") ++ events.map { event =>
        val suffix = detailSuffix(event.details)
        s"- ${event.label} at ${PerformanceTiming.format(event.at)}$suffix"
      }

  private def spanLines: Vector[String] =
    if spans.isEmpty then Vector.empty
    else
      Vector("Spans:") ++ spans.map { span =>
        val suffix = detailSuffix(span.details)
        s"- ${span.label}: ${PerformanceTiming.format(span.elapsed)}$suffix"
      }

  private def detailLines(values: Vector[(String, String)], prefix: String): Vector[String] =
    values.map { case (key, value) => s"$prefix$key: $value" }

  private def detailSuffix(values: Vector[(String, String)]): String =
    if values.isEmpty then ""
    else values.map { case (key, value) => s"$key=$value" }.mkString(" (", ", ", ")")

final class PerformanceRecorder(label: String):
  private val started = System.nanoTime()
  private val spans = mutable.ArrayBuffer.empty[PerformanceSpan]
  private val events = mutable.ArrayBuffer.empty[PerformanceEvent]
  private val details = mutable.ArrayBuffer.empty[(String, String)]

  def addDetail(key: String, value: Any): Unit =
    details += key -> String.valueOf(value)

  def addDetails(values: IterableOnce[(String, Any)]): Unit =
    values.iterator.foreach { case (key, value) => addDetail(key, value) }

  def addSpan(span: PerformanceSpan): Unit =
    spans += span

  def addSpans(values: IterableOnce[PerformanceSpan]): Unit =
    spans ++= values.iterator

  def event(label: String, details: (String, Any)*): Unit =
    events += PerformanceEvent(label, sinceStart, stringify(details))

  def time[A](label: String, details: => IterableOnce[(String, Any)] = Vector.empty)(body: => A): A =
    val started = System.nanoTime()
    val value = body
    val elapsed = Duration.fromNanos(System.nanoTime() - started)
    spans += PerformanceSpan(label, elapsed, stringify(details))
    value

  def report: PerformanceReport =
    PerformanceReport(label, spans.toVector, events.toVector, sinceStart, details.toVector)

  private def sinceStart: Duration =
    Duration.fromNanos(System.nanoTime() - started)

  private def stringify(values: IterableOnce[(String, Any)]): Vector[(String, String)] =
    values.iterator.map { case (key, value) => key -> String.valueOf(value) }.toVector

final class PerformanceSpanRecorder:
  private val spans = mutable.ArrayBuffer.empty[PerformanceSpan]

  def time[A](label: String)(body: => A): A =
    timeWith(label)(body)(_ => Vector.empty)

  def timeWith[A](label: String)(body: => A)(details: A => IterableOnce[(String, Any)]): A =
    val started = System.nanoTime()
    val value = body
    val elapsed = Duration.fromNanos(System.nanoTime() - started)
    spans += PerformanceSpan(label, elapsed, stringify(details(value)))
    value

  def addSpan(span: PerformanceSpan): Unit =
    spans += span

  def addSpans(values: IterableOnce[PerformanceSpan]): Unit =
    spans ++= values.iterator

  def result: Vector[PerformanceSpan] =
    spans.toVector

  private def stringify(values: IterableOnce[(String, Any)]): Vector[(String, String)] =
    values.iterator.map { case (key, value) => key -> String.valueOf(value) }.toVector

object PerformanceTiming:
  def format(duration: Duration): String =
    val millis = duration.toMillis
    if millis < 1000 then s"$millis ms"
    else f"${duration.toNanos.toDouble / 1000000000.0}%.3f s"

  def formatTopSpans(spans: Iterable[PerformanceSpan], limit: Int = 8): String =
    spans
      .toVector
      .sortBy(_.elapsed.toNanos)
      .reverse
      .take(limit)
      .map { span =>
        val details =
          if span.details.isEmpty then ""
          else span.details.map { case (key, value) => s"$key=$value" }.mkString(" (", ", ", ")")
        s"${span.label}=${PerformanceTiming.format(span.elapsed)}$details"
      }
      .mkString("; ")

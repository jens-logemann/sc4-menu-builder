package ch.jevans.sc4menu.perf

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import scala.concurrent.duration.Duration

final case class PerformanceBudget(
    maxWallClock: Option[Duration] = None,
    maxSpans: Map[String, Duration] = Map.empty
)

final case class PerformanceExpectations(
    requiredDetails: Vector[(String, String)] = Vector.empty,
    requiredSpans: Vector[String] = Vector.empty,
    requiredSpanDetails: Vector[PerformanceDetailExpectation] = Vector.empty,
    forbiddenSpanDetails: Vector[PerformanceForbiddenDetailExpectation] = Vector.empty,
    requiredEvents: Vector[String] = Vector.empty,
    requiredEventDetails: Vector[PerformanceDetailExpectation] = Vector.empty,
    forbiddenEventDetails: Vector[PerformanceForbiddenDetailExpectation] = Vector.empty
)

final case class PerformanceDetailExpectation(
    labelPattern: String,
    key: String,
    predicate: PerformanceDetailPredicate
)

final case class PerformanceForbiddenDetailExpectation(
    labelPattern: String,
    key: String,
    predicate: Option[PerformanceDetailPredicate] = None
)

sealed trait PerformanceDetailPredicate:
  def description: String
  def matches(value: String): Boolean

object PerformanceDetailPredicate:
  final case class Equals(expected: String) extends PerformanceDetailPredicate:
    override def description: String = s"= $expected"
    override def matches(value: String): Boolean = value == expected

  final case class GreaterThan(threshold: Long) extends PerformanceDetailPredicate:
    override def description: String = s"> $threshold"
    override def matches(value: String): Boolean = value.trim.toLongOption.exists(_ > threshold)

  final case class GreaterThanOrEqual(threshold: Long) extends PerformanceDetailPredicate:
    override def description: String = s">= $threshold"
    override def matches(value: String): Boolean = value.trim.toLongOption.exists(_ >= threshold)

object PerformanceBudget:
  def violations(report: PerformanceReport, budget: PerformanceBudget): Vector[String] =
    val wall =
      budget.maxWallClock.toVector.flatMap { max =>
        Option.when(report.wallClock > max)(
          s"wall clock ${PerformanceTiming.format(report.wallClock)} exceeded budget ${PerformanceTiming.format(max)}"
        )
      }
    val spans =
      budget.maxSpans.toVector.flatMap { case (labelPattern, max) =>
        val matching = report.spans.filter(span => PerformanceLabelPattern.matches(labelPattern, span.label))
        if matching.isEmpty then Vector(s"span '$labelPattern' was not recorded")
        else
          val slowest = matching.maxBy(_.elapsed.toNanos)
          Option
            .when(slowest.elapsed > max)(
              s"span '$labelPattern' ${PerformanceTiming.format(slowest.elapsed)} exceeded budget ${PerformanceTiming.format(max)}"
            )
            .toVector
      }
    wall ++ spans

object PerformanceExpectations:
  def violations(report: PerformanceReport, expectations: PerformanceExpectations): Vector[String] =
    detailViolations(report, expectations.requiredDetails) ++
      labelViolations("span", report.spans.map(_.label), expectations.requiredSpans) ++
      itemDetailViolations("span", report.spans.map(span => span.label -> span.details), expectations.requiredSpanDetails) ++
      forbiddenItemDetailViolations("span", report.spans.map(span => span.label -> span.details), expectations.forbiddenSpanDetails) ++
      labelViolations("event", report.events.map(_.label), expectations.requiredEvents) ++
      itemDetailViolations("event", report.events.map(event => event.label -> event.details), expectations.requiredEventDetails) ++
      forbiddenItemDetailViolations("event", report.events.map(event => event.label -> event.details), expectations.forbiddenEventDetails)

  private def detailViolations(report: PerformanceReport, requiredDetails: Vector[(String, String)]): Vector[String] =
    requiredDetails.flatMap { case (key, expected) =>
      val actual = report.details.find(_._1 == key).map(_._2)
      Option.when(!actual.contains(expected))(
        s"detail '$key' expected '$expected' but was ${actual.map(value => s"'$value'").getOrElse("missing")}"
      )
    }

  private def labelViolations(kind: String, labels: Vector[String], requiredPatterns: Vector[String]): Vector[String] =
    requiredPatterns.flatMap { pattern =>
      Option.when(!labels.exists(label => PerformanceLabelPattern.matches(pattern, label)))(s"$kind matching '$pattern' was not recorded")
    }

  private def itemDetailViolations(
      kind: String,
      items: Vector[(String, Vector[(String, String)])],
      expectations: Vector[PerformanceDetailExpectation]
  ): Vector[String] =
    expectations.flatMap { expectation =>
      val matchingItems = items.filter { case (label, _) => PerformanceLabelPattern.matches(expectation.labelPattern, label) }
      if matchingItems.isEmpty then Vector(s"$kind matching '${expectation.labelPattern}' was not recorded")
      else
        val satisfying =
          matchingItems.exists { case (_, details) =>
            details.find(_._1 == expectation.key).exists { case (_, value) => expectation.predicate.matches(value) }
          }
        Option
          .when(!satisfying)(
            s"$kind matching '${expectation.labelPattern}' did not have detail '${expectation.key}' ${expectation.predicate.description}"
          )
          .toVector
    }

  private def forbiddenItemDetailViolations(
      kind: String,
      items: Vector[(String, Vector[(String, String)])],
      expectations: Vector[PerformanceForbiddenDetailExpectation]
  ): Vector[String] =
    expectations.flatMap { expectation =>
      val matchingItems = items.filter { case (label, _) => PerformanceLabelPattern.matches(expectation.labelPattern, label) }
      val offenders =
        matchingItems.filter { case (_, details) =>
          details.find(_._1 == expectation.key).exists { case (_, value) =>
            expectation.predicate.forall(_.matches(value))
          }
        }
      offenders.headOption.map { case (label, details) =>
        val value = details.find(_._1 == expectation.key).map(_._2).getOrElse("")
        val predicateText = expectation.predicate.map(predicate => s" ${predicate.description}").getOrElse("")
        s"$kind '$label' had forbidden detail '${expectation.key}'$predicateText with value '$value'"
      }.toVector
    }

object PerformanceLabelPattern:
  def matches(pattern: String, label: String): Boolean =
    if !pattern.contains("*") then label == pattern
    else
      val parts = pattern.split("\\*", -1).toVector.filter(_.nonEmpty)
      parts.foldLeft(Option(0)) { (from, part) =>
        from.flatMap { start =>
          val index = label.indexOf(part, start)
          Option.when(index >= 0)(index + part.length)
        }
      }.nonEmpty

object PerformanceReportJson:
  val SchemaVersion = 1

  def write(path: Path, reports: Vector[PerformanceReport]): Either[String, Unit] =
    try
      Option(path.toAbsolutePath.getParent).foreach(Files.createDirectories(_))
      Files.writeString(path, json(reports), StandardCharsets.UTF_8)
      Right(())
    catch case error: Exception =>
      Left(Option(error.getMessage).filter(_.nonEmpty).getOrElse(error.getClass.getSimpleName))

  def json(reports: Vector[PerformanceReport]): String =
    val reportJson = reports.map(reportJsonValue).mkString(",\n")
    s"""{
       |  "schemaVersion": $SchemaVersion,
       |  "reports": [
       |$reportJson
       |  ]
       |}
       |""".stripMargin

  private def reportJsonValue(report: PerformanceReport): String =
    s"""    {
       |      "label": ${quote(report.label)},
       |      "wallClockMs": ${report.wallClock.toMillis},
       |      "details": ${pairsJson(report.details)},
       |      "events": [
       |${report.events.map(eventJsonValue).mkString(",\n")}
       |      ],
       |      "spans": [
       |${report.spans.map(spanJsonValue).mkString(",\n")}
       |      ]
       |    }""".stripMargin

  private def spanJsonValue(span: PerformanceSpan): String =
    s"""        {
       |          "label": ${quote(span.label)},
       |          "elapsedMs": ${span.elapsed.toMillis},
       |          "details": ${pairsJson(span.details)}
       |        }""".stripMargin

  private def eventJsonValue(event: PerformanceEvent): String =
    s"""        {
       |          "label": ${quote(event.label)},
       |          "atMs": ${event.at.toMillis},
       |          "details": ${pairsJson(event.details)}
       |        }""".stripMargin

  private def pairsJson(values: Vector[(String, String)]): String =
    values.map { case (key, value) => s"${quote(key)}: ${quote(value)}" }.mkString("{", ", ", "}")

  private def quote(value: String): String =
    value.flatMap {
      case '"'  => "\\\""
      case '\\' => "\\\\"
      case '\b' => "\\b"
      case '\f' => "\\f"
      case '\n' => "\\n"
      case '\r' => "\\r"
      case '\t' => "\\t"
      case char if char.isControl => f"\\u${char.toInt}%04x"
      case char => char.toString
    }.prepended('"').appended('"')

package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.dbpf.{DbpfIndexReader, TgiLookup, TgiOccurrence}
import ch.jevans.sc4menu.model.{ResourceKind, TgiKey}
import ch.jevans.sc4menu.perf.{PerformanceSpan, PerformanceSpanRecorder}
import ch.jevans.sc4menu.resource.DisplayResourcePlan

import java.nio.file.{Files, Path}

final case class ManagedResourceExternalOverride(
    key: ManagedResourceOutputKey,
    managedFiles: Vector[Path],
    effectiveFiles: Vector[Path]
)

final case class ManagedResourceOutputFindings(
    staleResources: Int,
    extraResources: Int,
    externalOverrides: Vector[ManagedResourceExternalOverride],
    diagnostics: Vector[String],
    staleKeys: Set[ManagedResourceOutputKey] = Set.empty,
    outputKeys: Set[ManagedResourceOutputKey] = Set.empty,
    timings: Vector[PerformanceSpan] = Vector.empty
)

object ManagedResourceOutputFindings:
  val Empty: ManagedResourceOutputFindings =
    ManagedResourceOutputFindings(
      staleResources = 0,
      extraResources = 0,
      externalOverrides = Vector.empty,
      diagnostics = Vector.empty
    )

enum ManagedResourceOutputKey:
  case LText(key: TgiKey)
  case Png(key: TgiKey)

  def tgi: TgiKey =
    this match
      case LText(key) => key
      case Png(key)   => key

  def kind: ResourceKind =
    this match
      case LText(_) => ResourceKind.LText
      case Png(_)   => ResourceKind.PngImage

  def label: String =
    this match
      case LText(key) => s"LTEXT ${key.display}"
      case Png(key)   => s"PNG ${key.display}"

object ManagedResourceOutputKey:
  def fromPlan(plan: DisplayResourcePlan): Set[ManagedResourceOutputKey] =
    plan.ltexts.map(resource => ManagedResourceOutputKey.LText(resource.entryTgi)).toSet ++
      plan.pngs.map(resource => ManagedResourceOutputKey.Png(resource.entryTgi)).toSet

object ManagedResourceOutputHealth:
  def evaluate(
      expectedPlan: DisplayResourcePlan,
      outputFiles: Vector[Path],
      pluginsFolder: Path,
      resourceIndex: Option[TgiLookup]
  ): ManagedResourceOutputFindings =
    val timings = PerformanceSpanRecorder()
    val existingOutputFiles =
      timings.timeWith("managed resource output: existing files") {
        outputFiles.filter(Files.exists(_))
      }(files => Vector("count" -> files.size))
    if existingOutputFiles.isEmpty then ManagedResourceOutputFindings.Empty
    else
      val matcher = ManagedOutputPath.matcher(existingOutputFiles, pluginsFolder)
      val expected =
        timings.timeWith("managed resource output: expected resources") {
          ExpectedResources.fromPlan(expectedPlan)
        }(resources => Vector("ltexts" -> resources.ltexts.size, "pngs" -> resources.pngs.size))
      val read =
        timings.timeWith("managed resource output: read generated resources") {
          readOutputResources(existingOutputFiles, expected, timings)
        }(read => Vector("ltexts" -> read.ltexts.size, "pngs" -> read.pngs.size, "keys" -> read.keys.size))
      val staleKeys =
        timings.timeWith("managed resource output: compare resources") {
          expected.staleKeysIn(read)
        }(keys => Vector("stale" -> keys.size))
      val extra =
        timings.timeWith("managed resource output: count extras") {
          read.keys.diff(expected.keys).size
        }(count => Vector("extra" -> count))
      val overrides =
        timings.timeWith("managed resource output: external overrides") {
          externalOverrides(expected.keys, matcher, resourceIndex)
        }(values => Vector("count" -> values.size))
      ManagedResourceOutputFindings(
        staleResources = staleKeys.size,
        extraResources = extra,
        externalOverrides = overrides,
        diagnostics = read.diagnostics,
        staleKeys = staleKeys,
        outputKeys = read.keys,
        timings = timings.result
      )

  private def readOutputResources(
      outputFiles: Vector[Path],
      expected: ExpectedResources,
      timings: PerformanceSpanRecorder
  ): OutputResourceRead =
    val ltexts = scala.collection.mutable.LinkedHashMap.empty[TgiKey, String]
    val pngs = scala.collection.mutable.LinkedHashMap.empty[TgiKey, Vector[Byte]]
    val outputKeys = scala.collection.mutable.LinkedHashSet.empty[ManagedResourceOutputKey]
    val diagnostics = Vector.newBuilder[String]

    outputFiles.foreach { output =>
      val indexResult =
        timings.timeWith("managed resource output: directory index") {
          DbpfIndexReader.readDirectoryIndex(output)
        }(_.fold(_ => Vector("file" -> output.getFileName.toString, "status" -> "failed"), index => Vector("file" -> output.getFileName.toString, "entries" -> index.entries.size)))

      indexResult match
        case Right(index) =>
          index.entries.foreach {
            case entry if entry.kind == ResourceKind.LText =>
              outputKeys += ManagedResourceOutputKey.LText(entry.tgi)
            case entry if entry.kind == ResourceKind.PngImage =>
              outputKeys += ManagedResourceOutputKey.Png(entry.tgi)
            case _ => ()
          }

          val resourcesResult =
            timings.timeWith("managed resource output: targeted resource bodies") {
              DbpfIndexReader.readTextAndImageResources(output, expected.ltexts.keySet, expected.pngs.keySet)
            }(_.fold(_ => Vector("file" -> output.getFileName.toString, "status" -> "failed"), resources =>
              Vector("file" -> output.getFileName.toString, "ltexts" -> resources.ltexts.size, "images" -> resources.images.size)
            ))
          resourcesResult match
            case Right(resources) =>
              diagnostics ++= resources.failures.map(failure => s"${failure.diagnostic(output).message}: $output")
              resources.ltexts.foreach(resource => ltexts += resource.entryTgi -> resource.text)
              resources.images
                .filter(_.kind == ResourceKind.PngImage)
                .foreach(resource => pngs += resource.entryTgi -> resource.bytes.toVector)
            case Left(diagnostic) =>
              diagnostics += s"${diagnostic.message}: $output"
        case Left(diagnostic) =>
          diagnostics += s"${diagnostic.message}: $output"
          readAllOutputResources(output, ltexts, pngs, outputKeys, diagnostics, timings)
    }

    OutputResourceRead(ltexts.toMap, pngs.toMap, outputKeys.toSet, diagnostics.result())

  private def readAllOutputResources(
      output: Path,
      ltexts: scala.collection.mutable.LinkedHashMap[TgiKey, String],
      pngs: scala.collection.mutable.LinkedHashMap[TgiKey, Vector[Byte]],
      outputKeys: scala.collection.mutable.LinkedHashSet[ManagedResourceOutputKey],
      diagnostics: scala.collection.mutable.Builder[String, Vector[String]],
      timings: PerformanceSpanRecorder
  ): Unit =
    val lTextResult =
      timings.timeWith("managed resource output: fallback LTEXT read") {
        DbpfIndexReader.readLTextsDetailed(output)
      }(_.fold(_ => Vector("file" -> output.getFileName.toString, "status" -> "failed"), resources =>
        Vector("file" -> output.getFileName.toString, "count" -> resources.snapshots.size)
      ))
    lTextResult match
      case Right(resources) =>
        diagnostics ++= resources.failures.map(f => s"${f.diagnostic(output).message}: $output")
        resources.snapshots.foreach { resource =>
          ltexts += resource.entryTgi -> resource.text
          outputKeys += ManagedResourceOutputKey.LText(resource.entryTgi)
        }
      case Left(diagnostic) =>
        diagnostics += s"${diagnostic.message}: $output"

    val imageResult =
      timings.timeWith("managed resource output: fallback image read") {
        DbpfIndexReader.readImageResourcesDetailed(output)
      }(_.fold(_ => Vector("file" -> output.getFileName.toString, "status" -> "failed"), resources =>
        Vector("file" -> output.getFileName.toString, "count" -> resources.snapshots.size)
      ))
    imageResult match
      case Right(resources) =>
        diagnostics ++= resources.failures.map(f => s"${f.diagnostic(output).message}: $output")
        resources.snapshots
          .filter(_.kind == ResourceKind.PngImage)
          .foreach { resource =>
            pngs += resource.entryTgi -> resource.bytes.toVector
            outputKeys += ManagedResourceOutputKey.Png(resource.entryTgi)
          }
      case Left(diagnostic) =>
        diagnostics += s"${diagnostic.message}: $output"

  private def externalOverrides(
      expectedKeys: Set[ManagedResourceOutputKey],
      matcher: ManagedOutputPathMatcher,
      resourceIndex: Option[TgiLookup]
  ): Vector[ManagedResourceExternalOverride] =
    resourceIndex.toVector.flatMap { index =>
      val occurrencesByTgi = index.occurrencesFor(expectedKeys.map(_.tgi))
      expectedKeys.toVector.flatMap { key =>
        val occurrences = occurrencesByTgi.getOrElse(key.tgi, Vector.empty).filter(_.kind == key.kind)
        val managedOccurrences = occurrences.filter(isManagedOutput(_, matcher))
        val externalEffectiveFiles =
          occurrences.lastOption
            .filterNot(isManagedOutput(_, matcher))
            .toVector
            .map(_.file.relativePath)
        Option.when(managedOccurrences.nonEmpty && externalEffectiveFiles.nonEmpty) {
          ManagedResourceExternalOverride(
            key = key,
            managedFiles = managedOccurrences.map(_.file.relativePath).distinct,
            effectiveFiles = externalEffectiveFiles.distinct
          )
        }
      }
    }.sortBy(_.key.label)

  private def isManagedOutput(occurrence: TgiOccurrence, matcher: ManagedOutputPathMatcher): Boolean =
    matcher.matches(occurrence.file.path) || matcher.matches(occurrence.file.relativePath)

  private final case class ExpectedResources(
      ltexts: Map[TgiKey, String],
      pngs: Map[TgiKey, Vector[Byte]]
  ):
    def isEmpty: Boolean =
      ltexts.isEmpty && pngs.isEmpty

    def keys: Set[ManagedResourceOutputKey] =
      ltexts.keySet.map(ManagedResourceOutputKey.LText.apply) ++
        pngs.keySet.map(ManagedResourceOutputKey.Png.apply)

    def staleKeysIn(read: OutputResourceRead): Set[ManagedResourceOutputKey] =
      ltexts.collect {
        case (key, text) if !read.ltexts.get(key).contains(text) => ManagedResourceOutputKey.LText(key)
      }.toSet ++
        pngs.collect {
          case (key, bytes) if !read.pngs.get(key).contains(bytes) => ManagedResourceOutputKey.Png(key)
        }.toSet

  private object ExpectedResources:
    def fromPlan(plan: DisplayResourcePlan): ExpectedResources =
      ExpectedResources(
        ltexts = plan.ltexts.map(resource => resource.entryTgi -> resource.text).toMap,
        pngs = plan.pngs.map(resource => resource.entryTgi -> resource.bytes.toVector).toMap
      )

  private final case class OutputResourceRead(
      ltexts: Map[TgiKey, String],
      pngs: Map[TgiKey, Vector[Byte]],
      outputKeys: Set[ManagedResourceOutputKey],
      diagnostics: Vector[String]
  ):
    def keys: Set[ManagedResourceOutputKey] =
      outputKeys

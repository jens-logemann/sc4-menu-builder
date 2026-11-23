package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.AppConfigStore
import ch.jevans.sc4menu.dbpf.{DbpfIndexReader, DbpfPackageIndexer, ImageResourceSnapshot}
import ch.jevans.sc4menu.model.{ResourceKind, TgiKey}
import ch.jevans.sc4menu.resource.{Sc4IconState, Sc4IconStrip}
import ch.jevans.sc4menu.scan.{CoreGameScanner, PluginScanner}

import java.awt.image.BufferedImage
import java.io.ByteArrayInputStream
import java.nio.file.{Files, Path}
import javax.imageio.ImageIO

object IconStripAnalysisCli:
  def main(args: Array[String]): Unit =
    val options = IconStripAnalysisOptions.parse(args.toVector)
    val config = AppConfigStore.load().config
    val files =
      options.source match
        case IconStripAnalysisSource.Core =>
          CoreGameScanner().scan(config.gameDataFolder).files
        case IconStripAnalysisSource.Plugins =>
          val root = options.subfolder.map(config.pluginsFolder.resolve).getOrElse(config.pluginsFolder)
          PluginScanner().scan(root, includeDisabled = false).files
        case IconStripAnalysisSource.All =>
          CoreGameScanner().scan(config.gameDataFolder).files ++
            PluginScanner().scan(options.subfolder.map(config.pluginsFolder.resolve).getOrElse(config.pluginsFolder), includeDisabled = false).files

    val index = DbpfPackageIndexer(options.parallelism).index(files, includeDisabled = false)
    val strips =
      index.packages.flatMap { packageIndex =>
        val targets =
          packageIndex.index.entries
            .filter(_.kind == ResourceKind.PngImage)
            .filter(entry => entry.tgi.gid == TgiKey.LotIconPngGroup || options.includeNonLotGroups)
            .map(_.tgi)
            .toSet
        DbpfIndexReader.readImageResources(packageIndex.file.path, targets).toOption.getOrElse(Vector.empty)
          .filter(isCanonicalStrip)
          .flatMap(snapshot => decode(snapshot).map(snapshot -> _))
      }.take(options.limit)

    println(s"Source: ${options.source.label}")
    println(s"Files: ${files.size}; packages: ${index.packages.size}; diagnostics: ${index.diagnostics.size}")
    println(s"Canonical 176x44 PNG strips analyzed: ${strips.size}")
    println()
    if strips.isEmpty then return

    val report = IconStripStateAnalysis.analyze(strips.map(_._2))
    report.stateReports.foreach { state =>
      println(
        s"${state.state}: changed=${state.changedPixelCount}/${Sc4IconStrip.FrameSize * Sc4IconStrip.FrameSize}, " +
          s"stable=${state.stablePixelCount}, bbox=${state.stableBounds.getOrElse("-")}, " +
          f"meanDelta=${state.meanDelta}%.1f, stableMeanDelta=${state.stableMeanDelta}%.1f"
      )
    }
    println()
    println("Sample strips:")
    strips.take(options.sampleCount).foreach { case (snapshot, _) =>
      println(s"- ${snapshot.entryTgi.display} ${snapshot.width.getOrElse("?")}x${snapshot.height.getOrElse("?")} ${snapshot.byteSize} bytes")
    }

    options.writeDirectory.foreach { directory =>
      Files.createDirectories(directory)
      report.stateTemplates.foreach { case (state, image) =>
        ImageIO.write(image, "png", directory.resolve(s"${state.toString.toLowerCase}-stable-template.png").toFile)
      }
      writeContactSheet(strips.take(options.sampleCount).map(_._2), directory.resolve("sample-strips.png"))
      println()
      println(s"Wrote analysis PNGs to $directory")
    }

  private def isCanonicalStrip(snapshot: ImageResourceSnapshot): Boolean =
    snapshot.width.contains(Sc4IconStrip.Width) && snapshot.height.contains(Sc4IconStrip.Height)

  private def decode(snapshot: ImageResourceSnapshot): Option[BufferedImage] =
    Option(ImageIO.read(ByteArrayInputStream(snapshot.bytes)))

  private def writeContactSheet(strips: Vector[BufferedImage], output: Path): Unit =
    if strips.nonEmpty then
      val gutter = 4
      val sheet = BufferedImage(
        Sc4IconStrip.Width,
        strips.size * Sc4IconStrip.Height + (strips.size - 1).max(0) * gutter,
        BufferedImage.TYPE_INT_ARGB
      )
      var index = 0
      strips.foreach { strip =>
        copy(strip, sheet, 0, index * (Sc4IconStrip.Height + gutter))
        index += 1
      }
      ImageIO.write(sheet, "png", output.toFile)

  private def copy(source: BufferedImage, target: BufferedImage, targetX: Int, targetY: Int): Unit =
    var y = 0
    while y < source.getHeight do
      var x = 0
      while x < source.getWidth do
        target.setRGB(targetX + x, targetY + y, source.getRGB(x, y))
        x += 1
      y += 1

final case class IconStripAnalysisOptions(
    source: IconStripAnalysisSource = IconStripAnalysisSource.Core,
    subfolder: Option[Path] = None,
    limit: Int = 512,
    sampleCount: Int = 12,
    parallelism: Int = Runtime.getRuntime.availableProcessors().max(1),
    includeNonLotGroups: Boolean = false,
    writeDirectory: Option[Path] = None
)

object IconStripAnalysisOptions:
  def parse(args: Vector[String]): IconStripAnalysisOptions =
    args.foldLeft(IconStripAnalysisOptions()) { (options, arg) =>
      if arg.startsWith("--source=") then options.copy(source = IconStripAnalysisSource.parse(arg.stripPrefix("--source=")))
      else if arg.startsWith("--subfolder=") then options.copy(subfolder = Some(Path.of(arg.stripPrefix("--subfolder="))))
      else if arg.startsWith("--limit=") then options.copy(limit = arg.stripPrefix("--limit=").toInt.max(1))
      else if arg.startsWith("--samples=") then options.copy(sampleCount = arg.stripPrefix("--samples=").toInt.max(1))
      else if arg.startsWith("--parallelism=") then options.copy(parallelism = arg.stripPrefix("--parallelism=").toInt.max(1))
      else if arg == "--include-non-lot-groups" then options.copy(includeNonLotGroups = true)
      else if arg.startsWith("--write=") then options.copy(writeDirectory = Some(Path.of(arg.stripPrefix("--write="))))
      else throw IllegalArgumentException(s"Unknown option: $arg")
    }

enum IconStripAnalysisSource(val label: String):
  case Core extends IconStripAnalysisSource("core")
  case Plugins extends IconStripAnalysisSource("plugins")
  case All extends IconStripAnalysisSource("all")

object IconStripAnalysisSource:
  def parse(value: String): IconStripAnalysisSource =
    value.toLowerCase(java.util.Locale.ROOT) match
      case "core"    => IconStripAnalysisSource.Core
      case "plugins" => IconStripAnalysisSource.Plugins
      case "all"     => IconStripAnalysisSource.All
      case other      => throw IllegalArgumentException(s"Unknown source: $other")

final case class IconStateReport(
    state: Sc4IconState,
    changedPixelCount: Int,
    stablePixelCount: Int,
    stableBounds: Option[String],
    meanDelta: Double,
    stableMeanDelta: Double
)

final case class IconStripStateReport(
    stateReports: Vector[IconStateReport],
    stateTemplates: Map[Sc4IconState, BufferedImage]
)

object IconStripStateAnalysis:
  private val Tolerance = 12
  private val StableThreshold = 0.75

  def analyze(strips: Vector[BufferedImage]): IconStripStateReport =
    val stateReports = Vector.newBuilder[IconStateReport]
    val templates = Map.newBuilder[Sc4IconState, BufferedImage]
    Sc4IconState.values.filterNot(_ == Sc4IconState.Normal).foreach { state =>
      val analysis = analyzeState(strips, state)
      stateReports += analysis._1
      templates += state -> analysis._2
    }
    IconStripStateReport(stateReports.result(), templates.result())

  private def analyzeState(strips: Vector[BufferedImage], state: Sc4IconState): (IconStateReport, BufferedImage) =
    val sampleCount = strips.size.max(1)
    val changeCounts = Array.fill(Sc4IconStrip.FrameSize * Sc4IconStrip.FrameSize)(0)
    val deltaSums = Array.fill(Sc4IconStrip.FrameSize * Sc4IconStrip.FrameSize)(0L)
    val alphaSums = Array.fill(Sc4IconStrip.FrameSize * Sc4IconStrip.FrameSize)(0L)
    val redSums = Array.fill(Sc4IconStrip.FrameSize * Sc4IconStrip.FrameSize)(0L)
    val greenSums = Array.fill(Sc4IconStrip.FrameSize * Sc4IconStrip.FrameSize)(0L)
    val blueSums = Array.fill(Sc4IconStrip.FrameSize * Sc4IconStrip.FrameSize)(0L)

    strips.foreach { strip =>
      var y = 0
      while y < Sc4IconStrip.FrameSize do
        var x = 0
        while x < Sc4IconStrip.FrameSize do
          val index = y * Sc4IconStrip.FrameSize + x
          val normal = strip.getRGB(Sc4IconState.Normal.index * Sc4IconStrip.FrameSize + x, y)
          val candidate = strip.getRGB(state.index * Sc4IconStrip.FrameSize + x, y)
          val delta = colorDelta(normal, candidate)
          deltaSums(index) += delta
          alphaSums(index) += (candidate >>> 24) & 0xff
          redSums(index) += (candidate >>> 16) & 0xff
          greenSums(index) += (candidate >>> 8) & 0xff
          blueSums(index) += candidate & 0xff
          if delta > Tolerance then changeCounts(index) += 1
          x += 1
        y += 1
    }

    val template = BufferedImage(Sc4IconStrip.FrameSize, Sc4IconStrip.FrameSize, BufferedImage.TYPE_INT_ARGB)
    var minX = Sc4IconStrip.FrameSize
    var minY = Sc4IconStrip.FrameSize
    var maxX = -1
    var maxY = -1
    var changedPixels = 0
    var stablePixels = 0
    var totalDelta = 0L
    var stableDelta = 0L

    var y = 0
    while y < Sc4IconStrip.FrameSize do
      var x = 0
      while x < Sc4IconStrip.FrameSize do
        val index = y * Sc4IconStrip.FrameSize + x
        val changed = changeCounts(index) > 0
        if changed then changedPixels += 1
        totalDelta += deltaSums(index)
        val stable = changeCounts(index).toDouble / sampleCount >= StableThreshold
        if stable then
          stablePixels += 1
          stableDelta += deltaSums(index)
          minX = minX.min(x)
          minY = minY.min(y)
          maxX = maxX.max(x)
          maxY = maxY.max(y)
          val alpha = (alphaSums(index) / sampleCount).toInt
          val red = (redSums(index) / sampleCount).toInt
          val green = (greenSums(index) / sampleCount).toInt
          val blue = (blueSums(index) / sampleCount).toInt
          template.setRGB(x, y, (alpha << 24) | (red << 16) | (green << 8) | blue)
        else template.setRGB(x, y, 0)
        x += 1
      y += 1

    val bounds =
      Option.when(stablePixels > 0)(s"$minX,$minY-${maxX},$maxY")
    val pixelCount = Sc4IconStrip.FrameSize * Sc4IconStrip.FrameSize
    val report =
      IconStateReport(
        state = state,
        changedPixelCount = changedPixels,
        stablePixelCount = stablePixels,
        stableBounds = bounds,
        meanDelta = totalDelta.toDouble / (pixelCount * sampleCount).toDouble,
        stableMeanDelta = if stablePixels == 0 then 0.0 else stableDelta.toDouble / (stablePixels * sampleCount).toDouble
      )
    report -> template

  private def colorDelta(left: Int, right: Int): Int =
    val da = math.abs(((left >>> 24) & 0xff) - ((right >>> 24) & 0xff))
    val dr = math.abs(((left >>> 16) & 0xff) - ((right >>> 16) & 0xff))
    val dg = math.abs(((left >>> 8) & 0xff) - ((right >>> 8) & 0xff))
    val db = math.abs((left & 0xff) - (right & 0xff))
    da.max(dr).max(dg).max(db)
end IconStripStateAnalysis

package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.dbpf.{ExemplarProperties, ImageResourceSnapshot}
import ch.jevans.sc4menu.model.{ResourceKind, TgiKey}
import ch.jevans.sc4menu.scan.ScanDiagnostic

import java.nio.file.Path

final case class ResolvedButtonIcon(
    iconInstanceId: Option[Int],
    resource: Option[ImageResourceSnapshot]
):
  def isResolved: Boolean = resource.nonEmpty
  def kind: Option[ResourceKind] = resource.map(_.kind)

final case class ResolvedButtonIconDat(
    composition: ButtonDatComposition,
    iconsByButtonId: Map[String, ResolvedButtonIcon]
):
  def iconFor(button: SubmenuButtonDefinition): ResolvedButtonIcon =
    button.buttonId.flatMap(iconsByButtonId.get).getOrElse(ResolvedButtonIcon(None, None))

final case class ButtonIconResourcePayload(
    images: Vector[ImageResourceSnapshot],
    diagnostics: Vector[ScanDiagnostic]
)

final case class ButtonIconResolution(
    resolvedButtons: Vector[ResolvedButtonIconDat],
    diagnostics: Vector[ScanDiagnostic]
):
  lazy val byRelativePath: Map[Path, ResolvedButtonIconDat] =
    resolvedButtons.map(dat => dat.composition.relativePath -> dat).toMap

  def buttonCount: Int = resolvedButtons.map(_.composition.buttons.size).sum
  def resolvedIconCount: Int =
    resolvedButtons.iterator.flatMap(_.iconsByButtonId.values).count(_.isResolved)
  def pngIconCount: Int =
    resolvedButtons.iterator.flatMap(_.iconsByButtonId.values).count(_.kind.contains(ResourceKind.PngImage))
  def fshIconCount: Int =
    resolvedButtons.iterator.flatMap(_.iconsByButtonId.values).count(_.kind.contains(ResourceKind.FshImage))
  def unresolvedIconCount: Int =
    resolvedButtons.iterator.flatMap(_.iconsByButtonId.values).count(!_.isResolved)
  def iconFor(button: LocatedSubmenuButton): ResolvedButtonIcon =
    byRelativePath
      .get(button.relativePath)
      .map(_.iconFor(button.definition))
      .getOrElse(ResolvedButtonIcon(None, None))

object ButtonIconResolver:
  def requestedIconInstanceIds(facts: Vector[SubmenuPackageFacts]): Set[Int] =
    facts
      .flatMap(_.buttonDatComposition.toVector)
      .flatMap(_.buttons)
      .flatMap(_.icon.flatMap(ExemplarProperties.parseU32))
      .toSet

  def resolveFromPayload(facts: Vector[SubmenuPackageFacts], payload: ButtonIconResourcePayload): ButtonIconResolution =
    val imageLookup = ImageLookup(payload.images)
    val resolved = Vector.newBuilder[ResolvedButtonIconDat]
    facts.flatMap(_.buttonDatComposition).foreach { composition =>
      resolved += resolveComposition(composition, imageLookup)
    }

    ButtonIconResolution(resolved.result(), payload.diagnostics)

  def resolveComposition(
      composition: ButtonDatComposition,
      images: Vector[ImageResourceSnapshot]
  ): ResolvedButtonIconDat =
    resolveComposition(composition, ImageLookup(images))

  private def resolveComposition(
      composition: ButtonDatComposition,
      imageLookup: ImageLookup
  ): ResolvedButtonIconDat =
    val icons =
      composition.buttons.flatMap { button =>
        button.buttonId.map { buttonId =>
          val iconInstance = button.icon.flatMap(ExemplarProperties.parseU32)
          buttonId -> ResolvedButtonIcon(iconInstance, imageLookup.resourceFor(iconInstance))
        }
      }.toMap

    ResolvedButtonIconDat(composition, icons)

  private final case class ImageLookup(
      exactByTgi: Map[TgiKey, ImageResourceSnapshot],
      byInstance: Map[Int, Vector[ImageResourceSnapshot]]
  ):
    def resourceFor(iconInstance: Option[Int]): Option[ImageResourceSnapshot] =
      iconInstance.flatMap { iid =>
        exactByTgi
          .get(TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, iid))
          .orElse(byInstance.get(iid).flatMap(_.headOption))
      }

  private object ImageLookup:
    def apply(images: Vector[ImageResourceSnapshot]): ImageLookup =
      ImageLookup(
        exactByTgi = images.map(image => image.entryTgi -> image).toMap,
        byInstance = images.groupBy(_.entryTgi.iid)
      )

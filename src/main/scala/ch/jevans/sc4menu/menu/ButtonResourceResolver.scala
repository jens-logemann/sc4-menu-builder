package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.scan.ScanDiagnostic

import java.nio.file.Path

final case class ButtonTextResourcePayload(
    textsByTgi: Map[TgiKey, String],
    diagnostics: Vector[ScanDiagnostic]
)

final case class ButtonResourceResolution(
    resolvedButtons: Vector[ResolvedButtonDat],
    diagnostics: Vector[ScanDiagnostic]
):
  lazy val byRelativePath: Map[Path, ResolvedButtonDat] =
    resolvedButtons.map(dat => dat.composition.relativePath -> dat).toMap

  def buttonCount: Int = resolvedButtons.map(_.composition.buttons.size).sum
  def nameCount: Int =
    resolvedButtons.iterator.flatMap(_.textsByButtonId.values).count(_.name.nonEmpty)
  def descriptionCount: Int =
    resolvedButtons.iterator.flatMap(_.textsByButtonId.values).count(_.description.nonEmpty)
  def textFor(button: LocatedSubmenuButton): ResolvedButtonText =
    byRelativePath
      .get(button.relativePath)
      .map(_.textFor(button.definition))
      .getOrElse(ResolvedButtonText(None, None))

object ButtonResourceResolver:
  def requestedTextKeys(facts: Vector[SubmenuPackageFacts]): Set[TgiKey] =
    facts
      .flatMap(_.buttonDatComposition.toVector)
      .flatMap(_.buttons)
      .flatMap(button => button.nameKey.toVector ++ button.descriptionKey.toVector)
      .toSet

  def resolveFromPayload(facts: Vector[SubmenuPackageFacts], payload: ButtonTextResourcePayload): ButtonResourceResolution =
    val resolved = Vector.newBuilder[ResolvedButtonDat]
    facts.flatMap(_.buttonDatComposition).foreach { composition =>
      resolved += resolveCompositionWithTextMap(composition, payload.textsByTgi)
    }

    ButtonResourceResolution(resolved.result(), payload.diagnostics)

  private def resolveCompositionWithTextMap(
      composition: ButtonDatComposition,
      textByTgi: Map[TgiKey, String]
  ): ResolvedButtonDat =
    val texts =
      composition.buttons.flatMap { button =>
        button.buttonId.map { buttonId =>
          val name = button.nameKey.flatMap(textByTgi.get)
          val description = button.descriptionKey.flatMap(textByTgi.get)
          buttonId -> ResolvedButtonText(name, description)
        }
      }.toMap

    ResolvedButtonDat(composition, texts)

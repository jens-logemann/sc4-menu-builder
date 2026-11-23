package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.menu.{EntryDisplay, EntryDisplayKey, PatchedItemKind, ResolvedPatchTarget}

import java.nio.file.Path

final case class TargetReferenceTableRow(
    statusLabel: String,
    targetLabel: String,
    kindLabel: String,
    menuLabel: String,
    effectiveFile: Option[Path],
    referenceSourceFile: Option[Path],
    patchLabel: String,
    targetTgi: String,
    parentId: String,
    patchPropertyLabel: String,
    buttonClass: Option[Int],
    description: Option[String],
    installed: Boolean,
    overwritten: Boolean
):
  def cleanupCandidate: Boolean =
    !installed

  lazy val searchText: String =
    Vector(
      statusLabel,
      targetLabel,
      kindLabel,
      menuLabel,
      effectiveFile.map(_.toString).getOrElse(""),
      referenceSourceFile.map(_.toString).getOrElse(""),
      patchLabel,
      targetTgi,
      parentId,
      patchPropertyLabel,
      buttonClass.map(_.toString).getOrElse(""),
      description.getOrElse("")
    ).mkString(" ").toLowerCase(java.util.Locale.ROOT)

  def tableValues: Array[AnyRef] =
    Array[AnyRef](
      targetLabel,
      kindLabel,
      statusLabel
    )

  def detailsText: String =
    val lines =
      Vector(
        I18n.text("diagnostics.target.details.title"),
        I18n.text("diagnostics.target.details.guidance"),
        "",
        I18n.text("details.fact.target", targetLabel),
        I18n.text("details.fact.description", description.getOrElse(I18n.text("common.notLoadedOrUnavailable"))),
        I18n.text("details.fact.status", statusLabel),
        I18n.text("details.fact.menu", menuLabel),
        I18n.text("details.fact.kind", kindLabel),
        "",
        I18n.text("details.section.files"),
        I18n.text("details.fact.patchSourceFile", referenceSourceFile.map(_.toString).getOrElse(I18n.text("common.notAvailable"))),
        I18n.text("details.fact.installedTargetFile", effectiveFile.map(_.toString).getOrElse(I18n.text("common.notInstalled"))),
        "",
        I18n.text("details.section.patch"),
        I18n.text("details.fact.patchCohortTgi", patchLabel),
        I18n.text("details.fact.patchProperty", patchPropertyLabel),
        I18n.text("details.fact.buttonClass", buttonClass.map(_.toString).getOrElse(I18n.text("common.notSet"))),
        "",
        I18n.text("details.section.technicalIdentifiers"),
        I18n.text("details.fact.targetExemplarTgi", targetTgi),
        I18n.text("details.fact.parentMenuId", parentId),
        "",
        I18n.text("details.section.notes"),
        s"- $statusNote"
      )
    lines.mkString(System.lineSeparator())

  def statusTooltip: String =
    HtmlTooltips.rich(
      title = statusLabel,
      paragraphs = Vector(statusNote),
      facts = Vector(
        I18n.text("details.fact.target.label") -> targetLabel,
        I18n.text("details.fact.status.label") -> statusLabel,
        I18n.text("details.fact.menu.label") -> menuLabel,
        I18n.text("details.fact.patchSourceFile.label") -> referenceSourceFile.map(_.toString).getOrElse(I18n.text("common.notAvailable")),
        I18n.text("details.fact.installedTargetFile.label") -> effectiveFile.map(_.toString).getOrElse(I18n.text("common.notInstalled")),
        I18n.text("details.fact.kind.label") -> kindLabel
      )
    )

  def targetTooltip: String =
    HtmlTooltips.rich(
      title = targetLabel,
      description = description,
      facts = Vector(
        I18n.text("details.fact.status.label") -> statusLabel,
        I18n.text("details.fact.menu.label") -> menuLabel,
        I18n.text("details.fact.patchSourceFile.label") -> referenceSourceFile.map(_.toString).getOrElse(I18n.text("common.notAvailable")),
        I18n.text("details.fact.installedTargetFile.label") -> effectiveFile.map(_.toString).getOrElse(I18n.text("common.notInstalled")),
        I18n.text("details.fact.kind.label") -> kindLabel,
        I18n.text("details.fact.technicalId.label") -> targetTgi
      ),
      notes = Vector(
        if targetLabel == targetTgi then I18n.text("diagnostics.target.tooltip.nameUnavailable") else "",
        I18n.text("diagnostics.target.tooltip.rawIdsInDetails")
      ).filter(_.nonEmpty)
    )

  def menuTooltip: String =
    HtmlTooltips.rich(
      title = menuLabel,
      facts = Vector(
        I18n.text("details.fact.parentMenuId.label") -> parentId,
        I18n.text("details.fact.patchProperty.label") -> patchPropertyLabel,
        I18n.text("details.fact.buttonClass.label") -> buttonClass.map(_.toString).getOrElse(I18n.text("common.notSet"))
      ),
      notes = Vector(I18n.text("diagnostics.target.tooltip.menu.note"))
    )

  def fileTooltip: String =
    HtmlTooltips.rich(
      title = I18n.text("diagnostics.target.tooltip.installedTargetFile.title"),
      facts = Vector(
        I18n.text("details.fact.patchSourceFile.label") -> referenceSourceFile.map(_.toString).getOrElse(I18n.text("common.notAvailable")),
        I18n.text("details.fact.installedTargetFile.label") -> effectiveFile.map(_.toString).getOrElse(I18n.text("common.notInstalled")),
        I18n.text("details.fact.status.label") -> statusLabel
      ),
      notes =
        if effectiveFile.nonEmpty then Vector(I18n.text("diagnostics.target.tooltip.installedTargetFile.revealNote"))
        else Vector(I18n.text("diagnostics.target.tooltip.installedTargetFile.missingNote"))
    )

  def patchTooltip: String =
    HtmlTooltips.rich(
      title = I18n.text("diagnostics.target.tooltip.patchCohort.title"),
      facts = Vector(
        I18n.text("details.fact.patchSourceFile.label") -> referenceSourceFile.map(_.toString).getOrElse(I18n.text("common.notAvailable")),
        I18n.text("details.fact.patchCohortTgi.label") -> patchLabel,
        I18n.text("details.fact.patchProperty.label") -> patchPropertyLabel,
        I18n.text("details.fact.targetExemplarTgi.label") -> targetTgi
      ),
      notes = Vector(I18n.text("diagnostics.target.tooltip.patchCohort.note"))
    )

  private def statusNote: String =
    if cleanupCandidate then
      I18n.text("diagnostics.target.statusNote.notInstalled")
    else if overwritten then
      I18n.text("diagnostics.target.statusNote.overwritten")
    else
      I18n.text("diagnostics.target.statusNote.installed")
end TargetReferenceTableRow

object TargetReferenceTableRow:
  def from(target: ResolvedPatchTarget, display: EntryDisplay, parentLabel: String => String): TargetReferenceTableRow =
    val menuLabel = MenuLabelText.withoutTrailingButtonId(parentLabel(target.assignment.parentId))
    TargetReferenceTableRow(
      statusLabel = statusLabel(target),
      targetLabel = display.label,
      kindLabel = kindLabel(target.assignment.itemKind),
      menuLabel = menuLabel,
      effectiveFile = target.effectiveOccurrence.map(_.file.relativePath),
      referenceSourceFile = target.patchFile,
      patchLabel = target.patchTgi.display,
      targetTgi = target.targetTgi.display,
      parentId = target.assignment.parentId,
      patchPropertyLabel = ExportPreviewRow.propertyLabel(target.assignment.sourcePropertyId),
      buttonClass = target.assignment.buttonClass,
      description = display.description,
      installed = target.isInstalled,
      overwritten = target.isOverwritten
    )

  private def statusLabel(target: ResolvedPatchTarget): String =
    if target.isNotInstalled then I18n.text("target.status.notInstalled")
    else if target.isOverwritten then I18n.text("target.status.overwritten")
    else I18n.text("target.status.installed")

  private def kindLabel(kind: PatchedItemKind): String =
    kind match
      case PatchedItemKind.Building => I18n.text("catalog.kind.building")
      case PatchedItemKind.Flora    => I18n.text("catalog.kind.flora")
      case PatchedItemKind.Network  => I18n.text("catalog.kind.network")
      case PatchedItemKind.Unknown  => I18n.text("catalog.kind.unknown")
end TargetReferenceTableRow

object TargetReferenceRows:
  def build(result: TargetAnalysisResult, parentLabel: String => String): Vector[TargetReferenceTableRow] =
    result.resolution.targets
      .sortBy(target => (target.installStatus.ordinal, target.assignment.itemKind.toString, target.targetTgi.display))
      .map { target =>
        val display = result.entryDisplays.displayForKey(EntryDisplayKey(target.assignment.itemKind, target.targetTgi))
        TargetReferenceTableRow.from(target, display, parentLabel)
      }
end TargetReferenceRows

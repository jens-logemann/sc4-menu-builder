package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.{EntryDisplayKey, EntryDisplayResolution, MenuEntryRef, MenuExportPlan, MenuExportTargetKey}

final case class ExportPreviewDisplayResolution(
    signature: Vector[MenuExportTargetKey],
    labelsByEntry: Map[MenuEntryRef, String]
):
  def labelFor(entry: MenuEntryRef): Option[String] =
    labelsByEntry.get(entry)

  def mergedWith(other: ExportPreviewDisplayResolution): ExportPreviewDisplayResolution =
    if signature != other.signature then this
    else copy(labelsByEntry = labelsByEntry ++ other.labelsByEntry)

object ExportPreviewDisplayResolution:
  val Empty: ExportPreviewDisplayResolution =
    ExportPreviewDisplayResolution(Vector.empty, Map.empty)

  def withSignature(plan: MenuExportPlan): ExportPreviewDisplayResolution =
    ExportPreviewDisplayResolution(signature(plan), Map.empty)

  def signature(plan: MenuExportPlan): Vector[MenuExportTargetKey] =
    plan.targets
      .map(_.key)
      .sortBy(key =>
        (
          key.sourcePropertyId,
          key.itemKind.toString,
          key.target.exemplarTgi.display,
          key.buttonClass.getOrElse(Int.MinValue)
        )
      )

  def fromDisplays(
      plan: MenuExportPlan,
      displays: EntryDisplayResolution
  ): ExportPreviewDisplayResolution =
    val labels =
      plan.targets.flatMap { target =>
        val entry = target.key.entry
        val key = EntryDisplayKey(entry.itemKind, entry.targetTgi)
        displays.displaysByKey
          .get(key)
          .flatMap(_.name)
          .map(entry -> _)
      }.toMap
    ExportPreviewDisplayResolution(signature(plan), labels)

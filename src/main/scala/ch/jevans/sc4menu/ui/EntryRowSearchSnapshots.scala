package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.{
  EntryRowDisplayBindingFact,
  EntryRowIconRef,
  EntryRowPatchAssignmentFact,
  EntryRowSearchFact,
  EntryRowSearchIndex,
  EntryRowSnapshotFact
}
import ch.jevans.sc4menu.dbpf.ImageResourceSnapshot
import ch.jevans.sc4menu.menu.{
  DraftMenuAssignment,
  EntryDisplayKey,
  EntryDisplayResourceCache,
  MenuEntryAssignment,
  MenuEntryRef,
  PatchTargetReference
}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.resource.DisplayResourceBinding
import ch.jevans.sc4menu.scan.PluginFile
import ch.jevans.sc4menu.search.SearchTextQuery

import java.nio.file.Path

object EntryRowSearchSnapshots:
  def factsFor(result: EntryTableRowsBuilder.Result): (Vector[EntryRowSearchFact], Vector[EntryRowSnapshotFact]) =
    val rows = result.menuScopeRows
    val searchFacts =
      rows.map(row => EntryRowSearchFact(EntryDisplayKey(row.itemKind, row.targetTgi), stableSearchText(row)))
    val snapshotFacts =
      rows.map(snapshotFact)
    searchFacts -> snapshotFacts

  def stableSearchText(row: EntryTableRow): String =
    SearchTextQuery.normalize(
      Vector(
        row.entryLabel,
        row.description.getOrElse(""),
        row.catalogLotSizeLabel,
        row.kindLabel,
        row.sourceLabel,
        if row.overwritten then "overridden" else "",
        if row.blocked then "blocked" else "",
        row.installStatusLabel,
        row.plopCostLabel,
        row.worthLabel,
        row.targetTgi.display,
        row.menuEditBlockReason.getOrElse(""),
        row.vanillaEntry.map(_.sourceFile.toString).getOrElse(""),
        row.sourcePath.map(_.toString).getOrElse(""),
        row.exemplarSourcePath.map(_.toString).getOrElse("")
      )
    )

  def baseRows(
      index: EntryRowSearchIndex,
      files: Vector[PluginFile],
      resourceCache: EntryDisplayResourceCache
  ): Option[EntryTableRowsBuilder.BaseRows] =
    Option.when(index.snapshotRows.nonEmpty) {
      val paths = PathLookup(files)
      val rows = index.snapshotRows.map(row => toRow(row, cachedIcon(row, paths, resourceCache)))
      EntryTableRowsBuilder.BaseRows(
        menuScopeRows = rows,
        relatedFloraHiddenRows = rows.map(_.relatedFloraHiddenRows).sum,
        scopeLabel = ch.jevans.sc4menu.i18n.I18n.text("entries.scope.allEntries")
      )
    }

  private def snapshotFact(row: EntryTableRow): EntryRowSnapshotFact =
    EntryRowSnapshotFact(
      key = EntryDisplayKey(row.itemKind, row.targetTgi),
      parentId = row.parentId,
      buttonClass = MenuEntryUiKeys.entryRef(row).buttonClass,
      entryLabel = row.displayLabel,
      description = row.displayDescription,
      iconRef = snapshotIconRef(row),
      itemOrder = row.itemOrder,
      installed = row.installed,
      menuLabel = row.menuLabel,
      displayBinding = row.displayBinding.map(binding =>
        EntryRowDisplayBindingFact(binding.targetTgi, binding.nameKey, binding.descriptionKey, binding.iconInstanceId)
      ),
      kindLabel = row.kindLabel,
      sourceLabel = row.sourceLabel,
      sourcePath = row.sourcePath.map(_.toString),
      exemplarSourcePath = row.exemplarSourcePath.map(_.toString),
      overwritten = row.overwritten,
      blocked = row.blocked,
      blockedReason = row.blockedReason,
      sourceLoadOrder = row.sourceLoadOrder,
      patchSourceOrder = row.patchSourceOrder,
      nativeTieOrder = row.nativeTieOrder,
      plopCost = row.plopCost,
      worth = row.worth,
      catalogLotSize = row.catalogLotSize,
      patchAssignment = row.patchAssignment.map(patchAssignmentFact),
      draftAssignmentState = row.draftAssignment.map(_.state),
      draftSourcePlaceholder = row.draftSourcePlaceholder,
      manualDraftOrderHint = row.manualDraftOrderHint,
      manualDraftOrderChanged = row.manualDraftOrderChanged,
      relatedFloraTargets = row.relatedFloraTargets,
      relatedFloraHiddenRows = row.relatedFloraHiddenRows,
      menuEditable = row.menuEditable,
      menuEditBlockReason = row.menuEditBlockReason,
      searchText = row.searchText
    )

  private def patchAssignmentFact(assignment: MenuEntryAssignment): EntryRowPatchAssignmentFact =
    EntryRowPatchAssignmentFact(
      parentId = assignment.parentId,
      itemKind = assignment.itemKind,
      buttonClass = assignment.buttonClass,
      target = assignment.target,
      patchTgi = assignment.patchTgi,
      patchFile = assignment.patchFile.toString,
      sourcePropertyId = assignment.sourcePropertyId,
      sourceOrder = assignment.sourceOrder
    )

  private def toRow(fact: EntryRowSnapshotFact, icon: Option[ImageResourceSnapshot]): EntryTableRow =
    EntryTableRow(
      entryLabel = fact.entryLabel,
      description = fact.description,
      icon = icon,
      itemOrder = fact.itemOrder,
      installed = fact.installed,
      menuLabel = fact.menuLabel,
      parentId = fact.parentId,
      targetTgi = fact.key.targetTgi,
      displayBinding = fact.displayBinding.map(binding =>
        DisplayResourceBinding(binding.targetTgi, binding.nameKey, binding.descriptionKey, binding.iconInstanceId)
      ),
      itemKind = fact.key.itemKind,
      kindLabel = fact.kindLabel,
      sourceLabel = fact.sourceLabel,
      sourcePath = fact.sourcePath.map(Path.of(_)),
      exemplarSourcePath = fact.exemplarSourcePath.map(Path.of(_)),
      overwritten = fact.overwritten,
      blocked = fact.blocked,
      blockedReason = fact.blockedReason,
      sourceLoadOrder = fact.sourceLoadOrder,
      patchSourceOrder = fact.patchSourceOrder,
      nativeTieOrder = fact.nativeTieOrder,
      plopCost = fact.plopCost,
      worth = fact.worth,
      catalogLotSize = fact.catalogLotSize,
      patchAssignment = fact.patchAssignment.map(toPatchAssignment),
      vanillaEntry = None,
      draftAssignment = fact.draftAssignmentState.map { state =>
        DraftMenuAssignment(
          parentId = fact.parentId,
          entry = MenuEntryRef(fact.key.itemKind, PatchTargetReference(fact.key.targetTgi.gid, fact.key.targetTgi.iid), fact.buttonClass),
          state = state,
          sourcePatchFile = None,
          orderHint = fact.manualDraftOrderHint,
          orderChanged = fact.manualDraftOrderChanged
        )
      },
      manualDraftOrderHint = fact.manualDraftOrderHint,
      manualDraftOrderChanged = fact.manualDraftOrderChanged,
      draftSourcePlaceholder = fact.draftSourcePlaceholder,
      relatedFloraTargets = fact.relatedFloraTargets,
      relatedFloraHiddenRows = fact.relatedFloraHiddenRows,
      menuEditable = fact.menuEditable,
      menuEditBlockReason = fact.menuEditBlockReason
    )

  private def toPatchAssignment(fact: EntryRowPatchAssignmentFact): MenuEntryAssignment =
    MenuEntryAssignment(
      parentId = fact.parentId,
      itemKind = fact.itemKind,
      buttonClass = fact.buttonClass,
      target = fact.target,
      patchTgi = fact.patchTgi,
      patchFile = Path.of(fact.patchFile),
      sourcePropertyId = fact.sourcePropertyId,
      sourceOrder = fact.sourceOrder
    )

  private def cachedIcon(
      fact: EntryRowSnapshotFact,
      paths: PathLookup,
      resourceCache: EntryDisplayResourceCache
  ): Option[ImageResourceSnapshot] =
    fact.iconRef
      .orElse(bindingIconRefs(fact).headOption)
      .flatMap { ref =>
        paths.resolve(ref.sourcePath).flatMap(path => resourceCache.cachedTargetedImage(path, ref.resourceTgi))
      }

  private def snapshotIconRef(row: EntryTableRow): Option[EntryRowIconRef] =
    row.sourceGroupingPath.flatMap { path =>
      row.icon
        .map(icon => EntryRowIconRef(path.toString, icon.entryTgi))
        .orElse(
          row.displayBinding
            .flatMap(_.iconInstanceId)
            .map(iid => EntryRowIconRef(path.toString, TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, iid)))
        )
    }

  private def bindingIconRefs(fact: EntryRowSnapshotFact): Vector[EntryRowIconRef] =
    val sourcePaths = Vector(fact.exemplarSourcePath, fact.sourcePath).flatten.distinct
    fact.displayBinding
      .flatMap(_.iconInstanceId)
      .toVector
      .flatMap { iid =>
        val iconTgi = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, iid)
        sourcePaths.map(path => EntryRowIconRef(path, iconTgi))
      }

  private final case class PathLookup(files: Vector[PluginFile]):
    private val byDisplayPath: Map[String, Path] =
      files.flatMap { file =>
        val absolute = file.path.toAbsolutePath.normalize()
        Vector(
          absolute.toString -> absolute,
          file.path.toString -> absolute,
          file.relativePath.toString -> absolute
        )
      }.toMap

    def resolve(value: String): Option[Path] =
      byDisplayPath.get(value).orElse {
        val path = Path.of(value)
        Option.when(path.isAbsolute)(path.toAbsolutePath.normalize())
      }
end EntryRowSearchSnapshots

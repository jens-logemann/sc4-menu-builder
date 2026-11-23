package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.{
  DraftAssignmentState,
  MenuEditDraft,
  PatchedItemKind,
  VanillaMenuEntryIndex
}
import ch.jevans.sc4menu.workspace.PluginVanillaAnalysis

object EntryBatchMoveSourceProjection:
  def build(
      draft: MenuEditDraft,
      pluginAnalysis: PluginVanillaAnalysis,
      coreAnalysis: Option[CoreAnalysisCache]
  ): Vector[EntryBatchMoveCandidate] =
    prefetchTargets(draft, pluginAnalysis, coreAnalysis)
    val explicitCandidates = draft.visibleAssignments.flatMap { assignment =>
      val occurrence = pluginAnalysis.tgiIndex.effectiveOccurrence(assignment.targetTgi)
      occurrence.map { resolved =>
        val entry = assignment.entry
        val fallback = EntryTableRow(
          entryLabel = assignment.targetTgi.display,
          description = None,
          icon = None,
          itemOrder = draft.orderHint(assignment.parentId, entry),
          installed = Some(true),
          menuLabel = assignment.parentId,
          parentId = assignment.parentId,
          targetTgi = assignment.targetTgi,
          itemKind = entry.itemKind,
          kindLabel = kindLabel(entry.itemKind),
          sourceLabel = sourceLabel(assignment.state),
          sourcePath = Some(resolved.file.relativePath),
          exemplarSourcePath = Some(resolved.file.relativePath),
          overwritten = false,
          blocked = false,
          sourceLoadOrder = Some(resolved.loadOrderKey),
          patchSourceOrder = None,
          nativeTieOrder = None,
          plopCost = None,
          worth = None,
          catalogLotSize = None,
          patchAssignment = Some(MenuEntryUiKeys.draftAssignmentToMenuAssignment(assignment)),
          vanillaEntry = None,
          draftAssignment = Some(assignment),
          menuEditable = true
        )
        EntryBatchMoveCandidate(
          parentId = assignment.parentId,
          entry = entry,
          label = assignment.targetTgi.display,
          sourcePath = Some(resolved.file.relativePath),
          exemplarSourcePath = Some(resolved.file.relativePath),
          menuEditable = true,
          row = Some(fallback)
        )
      }
    }

    val patchedTargets = draft.visibleAssignments.map(_.targetTgi).toSet
    val vanillaCandidates =
      activeVanillaEntries(pluginAnalysis, coreAnalysis)
        .withoutTargets(patchedTargets)
        .entries
        .map { entry =>
          val ref = MenuEntryUiKeys.entryRef(entry.itemKind, entry.targetTgi)
          val fallback = EntryTableRow(
            entryLabel = entry.targetTgi.display,
            description = None,
            icon = None,
            itemOrder = None,
            installed = Some(true),
            menuLabel = entry.parentId,
            parentId = entry.parentId,
            targetTgi = entry.targetTgi,
            itemKind = entry.itemKind,
            kindLabel = kindLabel(entry.itemKind),
            sourceLabel = entry.sourceLabel,
            sourcePath = Some(entry.sourceFile),
            exemplarSourcePath = Some(entry.sourceFile),
            overwritten = false,
            blocked = false,
            sourceLoadOrder = None,
            patchSourceOrder = None,
            nativeTieOrder = None,
            plopCost = None,
            worth = None,
            catalogLotSize = None,
            patchAssignment = None,
            vanillaEntry = Some(entry),
            menuEditable = true
          )
          EntryBatchMoveCandidate(
            parentId = entry.parentId,
            entry = ref,
            label = entry.targetTgi.display,
            sourcePath = Some(entry.sourceFile),
            exemplarSourcePath = Some(entry.sourceFile),
            menuEditable = true,
            row = Some(fallback)
          )
        }

    (explicitCandidates ++ vanillaCandidates).distinctBy(candidate => candidate.parentId -> candidate.entry)

  private def activeVanillaEntries(
      pluginAnalysis: PluginVanillaAnalysis,
      coreAnalysis: Option[CoreAnalysisCache]
  ): VanillaMenuEntryIndex =
    val coreEntries =
      coreAnalysis
        .map(_.vanillaEntries.reclassify(pluginAnalysis.tgiIndex, pluginAnalysis.lotBindingIndex))
        .getOrElse(VanillaMenuEntryIndex.Empty)
    val pluginEntries =
      pluginAnalysis.vanillaEntries.reclassify(pluginAnalysis.tgiIndex, pluginAnalysis.lotBindingIndex)
    VanillaMenuEntryIndex(
      entries = coreEntries.entries ++ pluginEntries.entries,
      overwrittenEntries = coreEntries.overwrittenEntries ++ pluginEntries.overwrittenEntries,
      blockedEntries = coreEntries.blockedEntries ++ pluginEntries.blockedEntries,
      diagnostics = coreEntries.diagnostics ++ pluginEntries.diagnostics
    )

  private def prefetchTargets(
      draft: MenuEditDraft,
      pluginAnalysis: PluginVanillaAnalysis,
      coreAnalysis: Option[CoreAnalysisCache]
  ): Unit =
    val targets =
      (draft.visibleAssignments.iterator.map(_.targetTgi) ++
        coreAnalysis.iterator.flatMap(_.vanillaEntries.allEntries.iterator.map(_.targetTgi)) ++
        pluginAnalysis.vanillaEntries.allEntries.iterator.map(_.targetTgi)).toSet
    pluginAnalysis.tgiIndex.prefetch(targets)

  private def sourceLabel(state: DraftAssignmentState): String =
    state match
      case DraftAssignmentState.Existing      => "submenu patch"
      case DraftAssignmentState.Added         => "draft add"
      case DraftAssignmentState.Moved         => "draft move"
      case DraftAssignmentState.CopiedSource  => "draft copy source"
      case DraftAssignmentState.CopiedTarget  => "draft copy target"
      case DraftAssignmentState.Removed       => "draft remove"

  private def kindLabel(kind: PatchedItemKind): String =
    kind.toString
end EntryBatchMoveSourceProjection

final class EntryBatchMoveSourceProjectionCache:
  private var state: Option[EntryBatchMoveSourceProjectionCache.State] = None

  def invalidate(): Unit =
    state = None

  def cached(input: EntryBatchMoveSourceProjectionCache.Input): Option[Vector[EntryBatchMoveCandidate]] =
    state.collect { case cached if cached.matches(input) => cached.candidates }

  def store(input: EntryBatchMoveSourceProjectionCache.Input, candidates: Vector[EntryBatchMoveCandidate]): Unit =
    state = Some(EntryBatchMoveSourceProjectionCache.State(input, candidates))

  def projections(input: EntryBatchMoveSourceProjectionCache.Input): Vector[EntryBatchMoveCandidate] =
    cached(input).getOrElse {
      val built = EntryBatchMoveSourceProjection.build(input.draft, input.pluginAnalysis, input.coreAnalysis)
      store(input, built)
      built
    }
end EntryBatchMoveSourceProjectionCache

object EntryBatchMoveSourceProjectionCache:
  final case class Input(
      draft: MenuEditDraft,
      pluginAnalysis: PluginVanillaAnalysis,
      coreAnalysis: Option[CoreAnalysisCache]
  )

  private final case class State(input: Input, candidates: Vector[EntryBatchMoveCandidate]):
    def matches(next: Input): Boolean =
      input.draft == next.draft &&
        (input.pluginAnalysis.asInstanceOf[AnyRef] eq next.pluginAnalysis.asInstanceOf[AnyRef]) &&
        sameCoreAnalysis(input.coreAnalysis, next.coreAnalysis)

    private def sameCoreAnalysis(first: Option[CoreAnalysisCache], second: Option[CoreAnalysisCache]): Boolean =
      (first, second) match
        case (Some(a), Some(b)) => a.asInstanceOf[AnyRef] eq b.asInstanceOf[AnyRef]
        case (None, None)       => true
        case _                  => false
end EntryBatchMoveSourceProjectionCache

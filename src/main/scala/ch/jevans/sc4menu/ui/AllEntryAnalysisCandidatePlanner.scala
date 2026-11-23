package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.EntryRowSearchIndex
import ch.jevans.sc4menu.menu.{DraftAssignmentState, MenuEditDraft}
import ch.jevans.sc4menu.model.TgiKey

final case class AllEntryAnalysisCandidateScope(targets: Set[TgiKey], reason: String):
  def isEmpty: Boolean =
    targets.isEmpty

object AllEntryAnalysisCandidatePlanner:
  private val BroadSearchCandidateMinimum = 2048
  private val BroadSearchCandidateRatio = 0.75

  final case class Input(
      scope: Option[String],
      searchText: String,
      sourcePackageFilter: Option[PatchSourceContentFilter],
      showManagedOnly: Boolean,
      draft: MenuEditDraft,
      rowSearchIndex: Option[EntryRowSearchIndex] = None,
      volatileTargets: Set[TgiKey] = Set.empty
  )

  def plan(input: Input): Option[AllEntryAnalysisCandidateScope] =
    if input.scope.nonEmpty then None
    else
      val assignments =
        (input.draft.visibleAssignmentsForScope(None) ++ input.draft.hiddenAssignmentsForScope(None))
          .distinctBy(assignment => assignment.parentId -> assignment.entry)
      val sourceScoped =
        input.sourcePackageFilter match
          case Some(filter) =>
            assignments.filter(_.sourcePatchFile.exists(filter.matchesPatchFile))
          case None =>
            assignments
      val managedScoped =
        if input.showManagedOnly then
          sourceScoped.filter(assignment =>
            assignment.state != DraftAssignmentState.Existing ||
              assignment.orderChanged
          )
        else sourceScoped
      val hasExactFilter = input.sourcePackageFilter.nonEmpty || input.showManagedOnly
      val query = SearchTextQuery.fromUserInput(input.searchText)
      val exactTargets =
        Option.when(hasExactFilter)(managedScoped.iterator.map(_.targetTgi).toSet)
      val searchTargets =
        Option.when(query.nonEmpty) {
          input.rowSearchIndex
            .filter(_.canNarrow(query))
            .map(_.searchCandidates(query).map(_.targetTgi) ++ input.volatileTargets)
        }.flatten
      val effectiveSearchTargets =
        searchTargets.filterNot(targets =>
          exactTargets.isEmpty &&
            broadSearchCandidate(
              targets,
              input.rowSearchIndex.map(_.factsByKey.keysIterator.map(_.targetTgi).toSet ++ input.volatileTargets).getOrElse(Set.empty)
            )
        )
      val targets =
        (exactTargets, effectiveSearchTargets) match
          case (None, None) =>
            None
          case (Some(exact), None) =>
            Some(exact)
          case (None, Some(search)) =>
            Some(search)
          case (Some(exact), Some(search)) =>
            Some(exact.intersect(search) ++ exact.intersect(input.volatileTargets))
      targets.map(values =>
        AllEntryAnalysisCandidateScope(
          values,
          reason(input, query.nonEmpty, query.nonEmpty && input.rowSearchIndex.exists(_.canNarrow(query)), values.size)
        )
      )

  private def reason(input: Input, queryActive: Boolean, indexedSearch: Boolean, targetCount: Int): String =
    val parts =
      Vector(
        Option.when(input.sourcePackageFilter.nonEmpty)("source filter"),
        Option.when(input.showManagedOnly)("managed filter"),
        Option.when(queryActive && indexedSearch)("search index")
      ).flatten
    val queryNote = if queryActive && !indexedSearch then "; search applies after candidate analysis" else ""
    s"${parts.mkString(" + ")} matched $targetCount targets$queryNote"

  private def broadSearchCandidate(targets: Set[TgiKey], universe: Set[TgiKey]): Boolean =
    universe.nonEmpty &&
      targets.size >= BroadSearchCandidateMinimum &&
      targets.size.toDouble / universe.size.toDouble >= BroadSearchCandidateRatio
end AllEntryAnalysisCandidatePlanner

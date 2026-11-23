package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.model.TgiKey

import scala.collection.mutable

final case class FloraGrouping[A](rows: Vector[A], hiddenRows: Int)

final case class FloraGroupedAssignment(
    assignment: MenuEntryAssignment,
    relatedTargets: Vector[TgiKey],
    hiddenRows: Int = 0
)

final case class FloraVanillaEntryState(
    entry: VanillaMenuEntry,
    overwritten: Boolean,
    blocked: Boolean
)

final case class FloraGroupedVanillaEntry(
    state: FloraVanillaEntryState,
    relatedTargets: Vector[TgiKey],
    hiddenRows: Int = 0
)

object FloraEntryGrouper:
  def patchAssignments(
      assignments: Vector[MenuEntryAssignment],
      floraCycles: FloraCycleIndex,
      expandRelated: Boolean
  ): FloraGrouping[FloraGroupedAssignment] =
    val collapsed = collapsePatchAssignments(assignments, floraCycles)
    if expandRelated then
      FloraGrouping(
        rows = assignments.map(assignment =>
          FloraGroupedAssignment(
            assignment,
            floraCycles.cycleFor(assignment.targetTgi).map(_.relatedTo(assignment.targetTgi)).getOrElse(Vector.empty)
          )
        ),
        hiddenRows = collapsed.hiddenRows
      )
    else collapsed

  def vanillaEntries(
      entries: Vector[FloraVanillaEntryState],
      floraCycles: FloraCycleIndex,
      expandRelated: Boolean
  ): FloraGrouping[FloraGroupedVanillaEntry] =
    val collapsed = collapseVanillaEntries(entries, floraCycles)
    if expandRelated then
      FloraGrouping(
        rows = entries.map(state =>
          FloraGroupedVanillaEntry(
            state,
            floraCycles.cycleFor(state.entry.targetTgi).map(_.relatedTo(state.entry.targetTgi)).getOrElse(Vector.empty)
          )
        ),
        hiddenRows = collapsed.hiddenRows
      )
    else collapsed

  private def collapsePatchAssignments(
      assignments: Vector[MenuEntryAssignment],
      floraCycles: FloraCycleIndex
  ): FloraGrouping[FloraGroupedAssignment] =
    if floraCycles.cyclesByPrimary.isEmpty then
      FloraGrouping(assignments.map(FloraGroupedAssignment(_, Vector.empty)), hiddenRows = 0)
    else
      val groups = mutable.LinkedHashMap.empty[PatchGroupKey, mutable.Builder[MenuEntryAssignment, Vector[MenuEntryAssignment]]]
      assignments.foreach { assignment =>
        patchKey(assignment, floraCycles).foreach { key =>
          groups.getOrElseUpdate(key, Vector.newBuilder[MenuEntryAssignment]) += assignment
        }
      }
      val grouped = groups.view.mapValues(_.result()).toMap
      val emitted = mutable.Set.empty[PatchGroupKey]
      val rows = Vector.newBuilder[FloraGroupedAssignment]
      var hiddenRows = 0

      assignments.foreach { assignment =>
        patchKey(assignment, floraCycles) match
          case Some(key) if !emitted.contains(key) =>
            val group = grouped.getOrElse(key, Vector(assignment))
            val cycle = floraCycles.cyclesByPrimary(key.primary)
            group.find(_.targetTgi == cycle.primary) match
              case Some(representative) =>
                val hidden = math.max(0, group.size - 1)
                rows += FloraGroupedAssignment(representative, cycle.relatedTo(representative.targetTgi), hidden)
                hiddenRows += hidden
              case None =>
                hiddenRows += group.size
            emitted += key
          case Some(_) =>
            ()
          case None =>
            rows += FloraGroupedAssignment(assignment, Vector.empty)
      }

      FloraGrouping(rows.result(), hiddenRows)

  private def collapseVanillaEntries(
      entries: Vector[FloraVanillaEntryState],
      floraCycles: FloraCycleIndex
  ): FloraGrouping[FloraGroupedVanillaEntry] =
    if floraCycles.cyclesByPrimary.isEmpty then
      FloraGrouping(entries.map(FloraGroupedVanillaEntry(_, Vector.empty)), hiddenRows = 0)
    else
      val groups = mutable.LinkedHashMap.empty[VanillaGroupKey, mutable.Builder[FloraVanillaEntryState, Vector[FloraVanillaEntryState]]]
      entries.foreach { state =>
        vanillaKey(state, floraCycles).foreach { key =>
          groups.getOrElseUpdate(key, Vector.newBuilder[FloraVanillaEntryState]) += state
        }
      }
      val grouped = groups.view.mapValues(_.result()).toMap
      val emitted = mutable.Set.empty[VanillaGroupKey]
      val rows = Vector.newBuilder[FloraGroupedVanillaEntry]
      var hiddenRows = 0

      entries.foreach { state =>
        vanillaKey(state, floraCycles) match
          case Some(key) if !emitted.contains(key) =>
            val group = grouped.getOrElse(key, Vector(state))
            val cycle = floraCycles.cyclesByPrimary(key.primary)
            val representative = group.find(_.entry.targetTgi == cycle.primary).getOrElse(group.head)
            val hidden = math.max(0, group.size - 1)
            rows += FloraGroupedVanillaEntry(representative, cycle.relatedTo(representative.entry.targetTgi), hidden)
            hiddenRows += hidden
            emitted += key
          case Some(_) =>
            ()
          case None =>
            rows += FloraGroupedVanillaEntry(state, Vector.empty)
      }

      FloraGrouping(rows.result(), hiddenRows)

  private def patchKey(assignment: MenuEntryAssignment, floraCycles: FloraCycleIndex): Option[PatchGroupKey] =
    Option.when(assignment.itemKind == PatchedItemKind.Flora) {
      floraCycles.primaryFor(assignment.targetTgi).map(primary =>
        PatchGroupKey(
          parentId = assignment.parentId,
          sourcePropertyId = assignment.sourcePropertyId,
          buttonClass = assignment.buttonClass,
          primary = primary
        )
      )
    }.flatten

  private def vanillaKey(state: FloraVanillaEntryState, floraCycles: FloraCycleIndex): Option[VanillaGroupKey] =
    Option.when(state.entry.itemKind == PatchedItemKind.Flora) {
      floraCycles.primaryFor(state.entry.targetTgi).map(primary =>
        VanillaGroupKey(
          parentId = state.entry.parentId,
          sourcePropertyId = state.entry.sourcePropertyId,
          overwritten = state.overwritten,
          blocked = state.blocked,
          primary = primary
        )
      )
    }.flatten

  private final case class PatchGroupKey(
      parentId: String,
      sourcePropertyId: Int,
      buttonClass: Option[Int],
      primary: TgiKey
  )

  private final case class VanillaGroupKey(
      parentId: String,
      sourcePropertyId: Int,
      overwritten: Boolean,
      blocked: Boolean,
      primary: TgiKey
  )

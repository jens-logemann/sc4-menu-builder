package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.ManagedOutputPathMatcher
import ch.jevans.sc4menu.menu.{
  FloraCycleIndex,
  MenuEntryAssignment,
  MenuEntryRef,
  MenuExportGeneratedTargetKey,
  MenuExportTargetKey,
  PatchTargetReference,
  PatchedItemKind
}

final class ManagedOutputUiState private (
    val outputMatcher: Option[ManagedOutputPathMatcher],
    managedEntryKeysSupplier: () => Set[MenuExportGeneratedTargetKey],
    val signature: Int
):
  private lazy val managedEntryKeys: Set[MenuExportGeneratedTargetKey] =
    managedEntryKeysSupplier()

  def managedEntryKeysForDiagnostics: Set[MenuExportGeneratedTargetKey] =
    managedEntryKeys

  def entryState(assignment: MenuEntryAssignment, floraCycles: FloraCycleIndex = FloraCycleIndex.Empty): Option[ManagedOutputResidueState] =
    MenuEntryUiKeys
      .realPatchFile(assignment)
      .flatMap(path =>
        outputMatcher.filter(_.matches(path)).map { _ =>
          if isManagedEntry(assignment, floraCycles) then ManagedOutputResidueState.ManagedSaved
          else ManagedOutputResidueState.StaleOutput
        }
      )

  private def isManagedEntry(assignment: MenuEntryAssignment, floraCycles: FloraCycleIndex): Boolean =
    managedEntryKeys.contains(MenuExportGeneratedTargetKey.forAssignment(assignment)) ||
      floraRepresentativeKey(assignment, floraCycles).exists(managedEntryKeys.contains)

  private def floraRepresentativeKey(
      assignment: MenuEntryAssignment,
      floraCycles: FloraCycleIndex
  ): Option[MenuExportGeneratedTargetKey] =
    Option.when(assignment.itemKind == PatchedItemKind.Flora) {
      floraCycles.primaryFor(assignment.targetTgi).map { primary =>
        val entry =
          MenuEntryRef(
            assignment.itemKind,
            PatchTargetReference(primary.gid, primary.iid),
            assignment.buttonClass
          )
        MenuExportGeneratedTargetKey.Relationship(MenuExportTargetKey.forEntry(entry, assignment.sourcePropertyId))
      }
    }.flatten

object ManagedOutputUiState:
  val Empty: ManagedOutputUiState =
    ManagedOutputUiState(None, Set.empty)

  def apply(
      outputMatcher: Option[ManagedOutputPathMatcher],
      managedEntryKeys: Set[MenuExportGeneratedTargetKey]
  ): ManagedOutputUiState =
    new ManagedOutputUiState(
      outputMatcher = outputMatcher,
      managedEntryKeysSupplier = () => managedEntryKeys,
      signature = signatureFor(outputMatcher, managedEntryKeys)
    )

  def deferred(
      outputMatcher: ManagedOutputPathMatcher,
      signature: Int
  )(
      managedEntryKeys: => Set[MenuExportGeneratedTargetKey]
  ): ManagedOutputUiState =
    new ManagedOutputUiState(
      outputMatcher = Some(outputMatcher),
      managedEntryKeysSupplier = () => managedEntryKeys,
      signature = signature
    )

  private def signatureFor(
      outputMatcher: Option[ManagedOutputPathMatcher],
      managedEntryKeys: Set[MenuExportGeneratedTargetKey]
  ): Int =
    31 * outputMatcher.hashCode() + managedEntryKeys.##

enum ManagedOutputResidueState:
  case ManagedSaved
  case StaleOutput

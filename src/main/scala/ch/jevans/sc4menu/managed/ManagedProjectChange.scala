package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.menu.{MenuButtonRef, MenuEntryRef}
import ch.jevans.sc4menu.resource.{DisplayResourceOwnerKind, DisplayResourceTarget}
import java.time.Instant

final case class ManagedMenuChange(
    id: String,
    operation: ManagedMenuOperation,
    enabled: Boolean = true,
    metadata: ManagedChangeMetadata = ManagedChangeMetadata.Legacy
)

final case class ManagedDraftOverlay(
    baselineChanges: Vector[ManagedMenuChange],
    baselineExportSets: Vector[ManagedExportSet],
    changes: Vector[ManagedMenuChange]
)

enum ManagedChangeKind:
  case Add
  case Copy
  case Move
  case Remove
  case Reorder
  case DerivedReorder
  case ResourceEdit
  case EntryAlias
  case ButtonCreate
  case ButtonMove
  case ButtonReorder
  case Orphan

object ManagedChangeKind:
  val Placement: Set[ManagedChangeKind] =
    Set(Add, Copy, Move, Remove)

  val All: Set[ManagedChangeKind] =
    values.toSet

enum ManagedChangeScope:
  case Entry(entry: MenuEntryRef)
  case Entries(entries: Set[MenuEntryRef])
  case MenuButton(button: MenuButtonRef)
  case Parent(parentId: String)
  case Menu(parentId: String, entries: Set[MenuEntryRef])
  case ResourceTarget(target: DisplayResourceTarget)
  case WholeGame

  def matchesEntry(candidate: MenuEntryRef): Boolean =
    this match
      case Entry(entry)     => ManagedMenuOperation.sameEntry(candidate, entry)
      case Entries(entries) => entries.exists(ManagedMenuOperation.sameEntry(candidate, _))
      case Menu(_, entries) => entries.exists(ManagedMenuOperation.sameEntry(candidate, _))
      case _                => false

  def matchesResourceTarget(candidate: DisplayResourceTarget): Boolean =
    this match
      case ResourceTarget(target) => target.sameIdentity(candidate)
      case MenuButton(button) =>
        candidate.ownerKind == DisplayResourceOwnerKind.MenuButton && candidate.targetTgi == button.entryTgi
      case Entry(entry)           => ManagedMenuOperation.resourceTargetMatchesEntry(candidate, entry)
      case Entries(entries)       => entries.exists(ManagedMenuOperation.resourceTargetMatchesEntry(candidate, _))
      case Menu(_, entries)       => entries.exists(ManagedMenuOperation.resourceTargetMatchesEntry(candidate, _))
      case _                      => false

final case class ManagedChangeRemoval(scope: ManagedChangeScope, kinds: Set[ManagedChangeKind]):
  require(kinds.nonEmpty, "Managed change removal must include at least one kind")

final case class ManagedChangeRemovalPreview(
    matchingChanges: Int,
    removedChanges: Int,
    updatedChanges: Int
):
  def affectedChanges: Int =
    removedChanges + updatedChanges

  def dependentChanges: Int =
    (affectedChanges - matchingChanges).max(0)

object ManagedChangeRemovalPreview:
  val Empty: ManagedChangeRemovalPreview =
    ManagedChangeRemovalPreview(matchingChanges = 0, removedChanges = 0, updatedChanges = 0)

final case class ManagedChangeRemovalResult(
    project: ManagedMenuProject,
    removedChanges: Vector[ManagedMenuChange],
    updatedChanges: Vector[ManagedMenuChange],
    directMatches: Int,
    previousProject: Option[ManagedMenuProject] = None
):
  def preview: ManagedChangeRemovalPreview =
    ManagedChangeRemovalPreview(
      matchingChanges = directMatches,
      removedChanges = removedChanges.size,
      updatedChanges = updatedChanges.size
    )

  def affectedChanges: Int =
    removedChanges.size + updatedChanges.size

final case class ManagedLocationReviewSaveResult(
    load: ManagedProjectLoad,
    previousProject: Option[ManagedMenuProject] = None
)

enum ManagedButtonRemovalDisposition:
  case RemoveContainedChanges
  case OrphanContainedEntries

final case class ManagedButtonRemovalResult(
    project: ManagedMenuProject,
    removedChanges: Vector[ManagedMenuChange],
    orphanedChanges: Vector[ManagedMenuChange],
    directMatches: Int,
    disposition: ManagedButtonRemovalDisposition,
    previousProject: Option[ManagedMenuProject] = None
):
  def affectedChanges: Int =
    removedChanges.size + orphanedChanges.size

  def preview: ManagedChangeRemovalPreview =
    ManagedChangeRemovalPreview(
      matchingChanges = directMatches,
      removedChanges = removedChanges.size,
      updatedChanges = orphanedChanges.size
    )

final case class ManagedChangeMetadata(
    createdAt: Instant,
    updatedAt: Instant,
    sessionId: String
):
  def isFromSession(currentSessionId: String): Boolean =
    sessionId == currentSessionId

object ManagedChangeMetadata:
  val LegacySessionId = "legacy"
  val LegacyTimestamp: Instant = Instant.EPOCH
  val Legacy: ManagedChangeMetadata =
    ManagedChangeMetadata(LegacyTimestamp, LegacyTimestamp, LegacySessionId)

  def created(sessionId: String, timestamp: Instant): ManagedChangeMetadata =
    ManagedChangeMetadata(timestamp, timestamp, sessionId)

final case class ManagedExportSet(
    id: String,
    label: String,
    outputFileName: String,
    changeIds: Vector[String],
    enabled: Boolean = true
)

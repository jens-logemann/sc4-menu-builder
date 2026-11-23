package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.{ManagedMenuProject, ManagedProjectLoad}
import ch.jevans.sc4menu.menu.{MenuAssignmentIndex, MenuEditDraft, MenuEditOperation}

import java.nio.file.Path

final class ExportPreviewRefreshCache:
  private val lock = new Object
  private var cachedPreviewDraft: Option[PreviewDraftCacheEntry] = None
  private var cachedUnmanagedBaseline: Option[UnmanagedBaselineCacheEntry] = None

  def previewDraft(
      snapshot: AnyRef,
      currentDraft: MenuEditDraft,
      managedLoad: Option[ManagedProjectLoad],
      replaceCurrentSession: Boolean
  )(compute: => (MenuEditDraft, Int)): (MenuEditDraft, Int) =
    lock.synchronized {
      cachedPreviewDraft.collect {
        case cached if cached.matches(snapshot, currentDraft.operations, managedLoad, replaceCurrentSession) =>
          cached.previewDraft -> cached.managedChangeCount
      }
    } match
      case Some(result) =>
        result
      case None =>
        val (previewDraft, managedChangeCount) = compute
        lock.synchronized {
          cachedPreviewDraft = Some(PreviewDraftCacheEntry(
            snapshot = snapshot,
            operations = currentDraft.operations,
            managedLoad = managedLoad,
            replaceCurrentSession = replaceCurrentSession,
            previewDraft = previewDraft,
            managedChangeCount = managedChangeCount
          ))
        }
        previewDraft -> managedChangeCount

  def unmanagedAssignmentIndex(
      snapshot: AnyRef,
      project: Option[ManagedMenuProject],
      outputFolder: Path,
      pluginsFolder: Path
  )(compute: => Option[MenuAssignmentIndex]): Option[MenuAssignmentIndex] =
    lock.synchronized {
      cachedUnmanagedBaseline.collect {
        case cached if cached.matches(snapshot, project, outputFolder, pluginsFolder) =>
          cached.index
      }
    } match
      case Some(index) =>
        index
      case None =>
        val index = compute
        lock.synchronized {
          cachedUnmanagedBaseline = Some(UnmanagedBaselineCacheEntry(snapshot, project, outputFolder, pluginsFolder, index))
        }
        index

  def clear(): Unit =
    lock.synchronized {
      cachedPreviewDraft = None
      cachedUnmanagedBaseline = None
    }

private final case class PreviewDraftCacheEntry(
    snapshot: AnyRef,
    operations: Vector[MenuEditOperation],
    managedLoad: Option[ManagedProjectLoad],
    replaceCurrentSession: Boolean,
    previewDraft: MenuEditDraft,
    managedChangeCount: Int
):
  def matches(
      nextSnapshot: AnyRef,
      nextOperations: Vector[MenuEditOperation],
      nextManagedLoad: Option[ManagedProjectLoad],
      nextReplaceCurrentSession: Boolean
  ): Boolean =
    sameSnapshot(nextSnapshot) &&
      operations == nextOperations &&
      managedLoad == nextManagedLoad &&
      replaceCurrentSession == nextReplaceCurrentSession

  private def sameSnapshot(nextSnapshot: AnyRef): Boolean =
    snapshot eq nextSnapshot

private final case class UnmanagedBaselineCacheEntry(
    snapshot: AnyRef,
    project: Option[ManagedMenuProject],
    outputFolder: Path,
    pluginsFolder: Path,
    index: Option[MenuAssignmentIndex]
):
  def matches(
      nextSnapshot: AnyRef,
      nextProject: Option[ManagedMenuProject],
      nextOutputFolder: Path,
      nextPluginsFolder: Path
  ): Boolean =
    sameSnapshot(nextSnapshot) &&
      project == nextProject &&
      outputFolder == nextOutputFolder &&
      pluginsFolder == nextPluginsFolder

  private def sameSnapshot(nextSnapshot: AnyRef): Boolean =
    snapshot eq nextSnapshot

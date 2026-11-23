package ch.jevans.sc4menu.managed

import java.nio.file.Path

/** Immutable inputs shared by project construction and persistence. Root is lexically normalized. */
private[managed] final case class ManagedProjectSaveContext(
    snapshot: ManagedProjectSessionState.Snapshot,
    outputRoot: Path
):
  def existingProject: Option[ManagedMenuProject] = snapshot.loaded.map(_.project)
  def projectId: String = existingProject.map(_.projectId).getOrElse(ManagedProjectStore.projectIdFor(outputRoot))
  def draftSessionId: String = snapshot.draftSessionId
  def path: Path = ManagedProjectStore.defaultPath(outputRoot)

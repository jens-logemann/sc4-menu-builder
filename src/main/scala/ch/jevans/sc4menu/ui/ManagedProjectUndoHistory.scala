package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.ManagedMenuProject

final case class ManagedProjectUndoHistory(
    undoStack: Vector[ManagedMenuProject] = Vector.empty,
    redoStack: Vector[ManagedMenuProject] = Vector.empty
):
  def canUndo: Boolean =
    undoStack.nonEmpty

  def canRedo: Boolean =
    redoStack.nonEmpty

  def record(previousProject: Option[ManagedMenuProject]): ManagedProjectUndoHistory =
    previousProject match
      case Some(project) => copy(undoStack = undoStack :+ project, redoStack = Vector.empty)
      case None          => this

  def undo(currentProject: Option[ManagedMenuProject]): Option[(ManagedMenuProject, ManagedProjectUndoHistory)] =
    undoStack.lastOption.map { previous =>
      val nextRedo = currentProject.map(project => redoStack :+ project).getOrElse(redoStack)
      previous -> copy(undoStack = undoStack.dropRight(1), redoStack = nextRedo)
    }

  def redo(currentProject: Option[ManagedMenuProject]): Option[(ManagedMenuProject, ManagedProjectUndoHistory)] =
    redoStack.lastOption.map { next =>
      val nextUndo = currentProject.map(project => undoStack :+ project).getOrElse(undoStack)
      next -> copy(undoStack = nextUndo, redoStack = redoStack.dropRight(1))
    }

object ManagedProjectUndoHistory:
  val Empty: ManagedProjectUndoHistory =
    ManagedProjectUndoHistory()

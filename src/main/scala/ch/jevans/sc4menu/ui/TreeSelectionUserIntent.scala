package ch.jevans.sc4menu.ui

import javax.swing.tree.TreePath

final class TreeSelectionUserIntent:
  private var pendingPath: Option[TreePath] = None
  private var pendingKeyboardSelection = false

  def markMousePress(path: Option[TreePath]): Unit =
    path.foreach { value =>
      pendingPath = Some(value)
      pendingKeyboardSelection = false
    }

  def markKeyboardNavigation(): Unit =
    pendingPath = None
    pendingKeyboardSelection = true

  def consumeSelectionEvent(): Boolean =
    val result = pendingPath.nonEmpty || pendingKeyboardSelection
    clear()
    result

  def consumeUnchangedMouseSelection(releasedPath: Option[TreePath], selectedPath: Option[TreePath]): Option[TreePath] =
    val result = pendingPath.filter(path => releasedPath.contains(path) && selectedPath.contains(path))
    if pendingPath.nonEmpty && result.isEmpty then clear()
    result

  private def clear(): Unit =
    pendingPath = None
    pendingKeyboardSelection = false
end TreeSelectionUserIntent

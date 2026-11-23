package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.workspace.MenuBuilderSnapshot

object EntryAnalysisApplyPolicy:
  def canApply(
      capturedSnapshot: MenuBuilderSnapshot,
      activeSnapshot: Option[MenuBuilderSnapshot],
      capturedParentId: Option[String],
      activeParentId: Option[String],
      sameSnapshot: (MenuBuilderSnapshot, MenuBuilderSnapshot) => Boolean
  ): Boolean =
    activeSnapshot.exists(active => sameSnapshot(active, capturedSnapshot)) &&
      activeParentId == capturedParentId

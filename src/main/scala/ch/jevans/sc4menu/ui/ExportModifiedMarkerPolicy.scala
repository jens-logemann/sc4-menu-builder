package ch.jevans.sc4menu.ui

private[ui] object ExportModifiedMarkerPolicy:
  def showModifiedMarker(
      draftDirty: Boolean,
      draftReplacesManagedSession: Boolean,
      exportPreviewHasPendingWork: Boolean,
      draftHasPendingExportWork: Boolean = false
  ): Boolean =
    exportPreviewHasPendingWork ||
      draftHasPendingExportWork ||
      (draftDirty && draftReplacesManagedSession)

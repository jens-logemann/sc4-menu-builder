package ch.jevans.sc4menu.ui

class ExportModifiedMarkerPolicySuite extends munit.FunSuite:
  test("shows marker when export preview has net pending work") {
    assert(
      ExportModifiedMarkerPolicy.showModifiedMarker(
        draftDirty = false,
        draftReplacesManagedSession = false,
        exportPreviewHasPendingWork = true
      )
    )
  }

  test("shows marker for restored pending managed draft before preview catches up") {
    assert(
      ExportModifiedMarkerPolicy.showModifiedMarker(
        draftDirty = true,
        draftReplacesManagedSession = false,
        exportPreviewHasPendingWork = false,
        draftHasPendingExportWork = true
      )
    )
  }

  test("shows marker for current-session draft work before preview catches up") {
    assert(
      ExportModifiedMarkerPolicy.showModifiedMarker(
        draftDirty = true,
        draftReplacesManagedSession = true,
        exportPreviewHasPendingWork = false
      )
    )
  }

  test("does not show marker for restored satisfied managed draft state") {
    assert(
      !ExportModifiedMarkerPolicy.showModifiedMarker(
        draftDirty = true,
        draftReplacesManagedSession = false,
        exportPreviewHasPendingWork = false
      )
    )
  }

  test("does not show marker for clean state") {
    assert(
      !ExportModifiedMarkerPolicy.showModifiedMarker(
        draftDirty = false,
        draftReplacesManagedSession = false,
        exportPreviewHasPendingWork = false
      )
    )
  }

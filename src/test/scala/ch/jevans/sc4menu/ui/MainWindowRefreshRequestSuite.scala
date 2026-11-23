package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.{ManagedChangeRemovalResult, ManagedMenuChange, ManagedMenuOperation, ManagedMenuProject}
import ch.jevans.sc4menu.menu.{GeneratedMenuButton, GeneratedMenuButtonSpec, MenuButtonRef, MenuEntryRef, PatchTargetReference, PatchedItemKind}
import ch.jevans.sc4menu.resource.{DisplayResourceBinding, DisplayResourceEdit, DisplayResourceOwnerKind, DisplayResourceTarget, DisplayTextField}
import ch.jevans.sc4menu.ui.{DraftAnalysisInvalidation, ExportPreviewRefreshScope, MainWindowMutationDelta, MainWindowRefreshRequest}

class MainWindowRefreshRequestSuite extends munit.FunSuite:
  for invalidation <- Vector(Some(DraftAnalysisInvalidation.Full),
      Some(DraftAnalysisInvalidation.Partial(Set(None, Some("menu")))), None) do
    test(s"empty draft delta retains $invalidation without broadening fallback refresh") {
      val actual = MainWindowRefreshRequest.draftChanged("done", MainWindowMutationDelta.Empty,
        treeFiltersActive = true, analysisInvalidation = invalidation)
      val expected = MainWindowRefreshRequest.draftChanged("done", refreshTree = false)
        .copy(analysisInvalidation = invalidation)
      assertEquals(actual, expected)
    }

  test("output health export refresh checks generated output without full plugin health") {
    assert(ExportPreviewRefreshScope.OutputHealth.refreshes)
    assert(ExportPreviewRefreshScope.OutputHealth.evaluatesOutputHealth)
    assert(!ExportPreviewRefreshScope.OutputHealth.requiresPluginHealth)
    assert(!ExportPreviewRefreshScope.OutputHealth.deepHealth)
  }

  test("managed removal refresh coalesces entries tree and export work") {
    val request = MainWindowRefreshRequest.managedChangesRemoved("Managed changes updated")

    assert(request.refreshEntries)
    assert(request.refreshTree)
    assert(request.invalidateTreeIcons)
    assert(request.refreshExportPreview)
    assert(request.refreshDeepHealth)
    assertEquals(request.exportRefreshScope, ExportPreviewRefreshScope.DeepHealth)
    assert(request.updateAnalyzeTargets)
    assert(request.refreshEntryDetails)
    assertEquals(request.stageMessages, Vector("Updating affected menus and entries...", "Updating export preview..."))
  }

  test("entry move managed removal uses partial analysis and skips tree when filters are inactive") {
    val entry = menuEntry()
    val result = removalResult(
      removed = Vector(
        ManagedMenuOperation.MoveAssignment("0xAAAA0001", "0xBBBB0002", entry)
      )
    )

    val request = MainWindowRefreshRequest.managedChangesRemoved("Managed change removed", result, treeFiltersActive = false)

    assert(request.refreshEntries)
    assert(!request.refreshTree)
    assert(!request.invalidateTreeIcons)
    assert(request.refreshExportPreview)
    assert(request.refreshDeepHealth)
    assert(request.updateAnalyzeTargets)
    assertEquals(
      request.analysisInvalidation,
      Some(DraftAnalysisInvalidation.Partial(Set(None, Some("0xAAAA0001"), Some("0xBBBB0002"))))
    )
    assertEquals(request.stageMessages, Vector("Updating affected entries...", "Updating export preview..."))
  }

  test("entry move managed removal refreshes tree only when tree filters need count updates") {
    val result = removalResult(
      removed = Vector(
        ManagedMenuOperation.MoveAssignment("0xAAAA0001", "0xBBBB0002", menuEntry())
      )
    )

    val request = MainWindowRefreshRequest.managedChangesRemoved("Managed change removed", result, treeFiltersActive = true)

    assert(request.refreshEntries)
    assert(request.refreshTree)
    assert(request.updateAnalyzeTargets)
    assertEquals(request.stageMessages, Vector("Updating affected menus and entries...", "Updating export preview..."))
  }

  test("entry resource managed removal skips placement analysis and tree work") {
    val target = DisplayResourceTarget(DisplayResourceOwnerKind.Entry, menuEntry().targetTgi, Some("Edited Entry"))
    val result = removalResult(
      removed = Vector(
        ManagedMenuOperation.EditDisplayResources(
          target,
          DisplayResourceBinding(target.targetTgi),
          Vector(DisplayResourceEdit.Text(DisplayTextField.Name, "Edited Entry"))
        )
      )
    )

    val request = MainWindowRefreshRequest.managedChangesRemoved("Managed change removed", result, treeFiltersActive = true)

    assert(request.refreshEntries)
    assert(!request.refreshTree)
    assert(!request.invalidateTreeIcons)
    assert(request.refreshExportPreview)
    assert(request.refreshDeepHealth)
    assert(!request.updateAnalyzeTargets)
    assert(request.refreshEntryDetails)
    assertEquals(request.analysisInvalidation, None)
    assertEquals(request.stageMessages, Vector("Updating affected entries...", "Updating export preview..."))
  }

  test("button icon resource managed removal refreshes tree without rebuilding entry rows") {
    val target = DisplayResourceTarget(DisplayResourceOwnerKind.MenuButton, generatedButton().entryTgi, Some("Edited Button"))
    val result = removalResult(
      removed = Vector(
        ManagedMenuOperation.EditDisplayResources(
          target,
          DisplayResourceBinding(target.targetTgi),
          Vector(DisplayResourceEdit.IconPng(Vector(1, 2, 3)))
        )
      )
    )

    val request = MainWindowRefreshRequest.managedChangesRemoved("Managed change removed", result, treeFiltersActive = false)

    assert(!request.refreshEntries)
    assert(request.refreshTree)
    assert(request.invalidateTreeIcons)
    assert(request.refreshExportPreview)
    assert(request.refreshDeepHealth)
    assert(!request.updateAnalyzeTargets)
    assert(request.refreshSelectedTreeDetails)
    assertEquals(request.stageMessages, Vector("Updating affected menus...", "Updating export preview..."))
  }

  test("generated-button-only removal skips entry rows and target analysis") {
    val button = generatedButton()
    val result = removalResult(
      removed = Vector(
        ManagedMenuOperation.CreateButton(button),
        ManagedMenuOperation.EditDisplayResources(
          DisplayResourceTarget(DisplayResourceOwnerKind.MenuButton, button.entryTgi, Some("Generated Button")),
          DisplayResourceBinding(button.entryTgi),
          Vector(DisplayResourceEdit.Text(DisplayTextField.Name, "Edited Button"))
        )
      )
    )

    val request = MainWindowRefreshRequest.managedChangesRemoved("Managed changes updated", result)

    assert(!request.refreshEntries)
    assert(request.refreshTree)
    assert(request.invalidateTreeIcons)
    assert(request.refreshExportPreview)
    assert(request.refreshDeepHealth)
    assert(!request.updateAnalyzeTargets)
    assert(!request.refreshEntryDetails)
    assert(!request.refreshSelectedTreeDetails)
    assert(!request.renderEntriesOnTreeSelection)
    assertEquals(request.stageMessages, Vector("Updating affected menus...", "Updating export preview..."))
  }

  test("generated-button removal with contained entry changes keeps broad refresh") {
    val button = generatedButton()
    val entry = menuEntry()
    val result = removalResult(
      removed = Vector(
        ManagedMenuOperation.CreateButton(button),
        ManagedMenuOperation.MoveAssignment("0x11111111", button.buttonIdHex, entry)
      )
    )

    val request = MainWindowRefreshRequest.managedChangesRemoved("Managed changes updated", result)

    assert(request.refreshEntries)
    assert(request.refreshTree)
    assert(request.updateAnalyzeTargets)
    assert(request.refreshEntryDetails)
    assertEquals(request.stageMessages, Vector("Updating affected menus and entries...", "Updating export preview..."))
  }

  test("generated-button removal with orphaned contained changes keeps broad refresh") {
    val button = generatedButton()
    val entry = menuEntry()
    val result = removalResult(
      removed = Vector(
        ManagedMenuOperation.CreateButton(button),
        ManagedMenuOperation.MoveAssignment("0x11111111", button.buttonIdHex, entry)
      ),
      updated = Vector(ManagedMenuOperation.OrphanAssignment(button.buttonIdHex, entry, MenuButtonRef(button.entryTgi)))
    )

    val request = MainWindowRefreshRequest.managedChangesRemoved("Managed changes updated", result)

    assert(request.refreshEntries)
    assert(request.refreshTree)
    assert(request.updateAnalyzeTargets)
    assert(request.refreshEntryDetails)
  }

  test("entry-only draft refresh can skip tree work while keeping entries and export") {
    val request = MainWindowRefreshRequest.draftChanged("Moved entry", refreshTree = false)

    assert(request.refreshEntries)
    assert(!request.refreshTree)
    assert(request.refreshExportPreview)
    assert(!request.refreshDeepHealth)
    assertEquals(request.exportRefreshScope, ExportPreviewRefreshScope.PreviewOnly)
    assert(request.updateAnalyzeTargets)
    assertEquals(request.stageMessages, Vector("Updating affected entries...", "Updating export preview..."))
  }

  test("draft entry move refresh uses delta scope and partial invalidation") {
    val entry = menuEntry()
    val invalidation = DraftAnalysisInvalidation.Partial(Set(None, Some("0xAAAA0001"), Some("0xBBBB0002")))
    val request = MainWindowRefreshRequest.draftChanged(
      "Moved entry",
      MainWindowMutationDelta(parentIds = Set("0xAAAA0001", "0xBBBB0002"), entries = Set(entry), entryPlacementOrOrderAffected = true),
      treeFiltersActive = false,
      analysisInvalidation = Some(invalidation)
    )

    assert(request.refreshEntries)
    assert(!request.refreshTree)
    assert(request.refreshExportPreview)
    assert(!request.refreshDeepHealth)
    assert(request.updateAnalyzeTargets)
    assertEquals(request.analysisInvalidation, Some(invalidation))
    assert(!request.renderEntriesOnTreeSelection)
    assertEquals(request.stageMessages, Vector("Updating affected entries...", "Updating export preview..."))
  }

  test("draft entry move refreshes tree when filters depend on updated counts") {
    val request = MainWindowRefreshRequest.draftChanged(
      "Moved entry",
      MainWindowMutationDelta(parentIds = Set("0xAAAA0001", "0xBBBB0002"), entries = Set(menuEntry()), entryPlacementOrOrderAffected = true),
      treeFiltersActive = true,
      analysisInvalidation = Some(DraftAnalysisInvalidation.Partial(Set(None, Some("0xAAAA0001"), Some("0xBBBB0002"))))
    )

    assert(request.refreshEntries)
    assert(request.refreshTree)
    assert(request.updateAnalyzeTargets)
    assertEquals(request.stageMessages, Vector("Updating affected menus and entries...", "Updating export preview..."))
  }

  test("draft button move refreshes tree without entry rows or target analysis") {
    val button = MenuButtonRef(generatedButton().entryTgi)
    val request = MainWindowRefreshRequest.draftChanged(
      "Moved menu button",
      MainWindowMutationDelta(parentIds = Set("0xAAAA0001", "0xBBBB0002"), buttons = Set(button), buttonTopologyAffected = true),
      treeFiltersActive = true,
      analysisInvalidation = None
    )

    assert(!request.refreshEntries)
    assert(request.refreshTree)
    assert(request.refreshExportPreview)
    assert(!request.refreshDeepHealth)
    assert(!request.updateAnalyzeTargets)
    assert(request.refreshSelectedTreeDetails)
    assert(!request.renderEntriesOnTreeSelection)
    assertEquals(request.stageMessages, Vector("Updating affected menus...", "Updating export preview..."))
  }

  test("button display refresh is one UI stage plus background export") {
    val request = MainWindowRefreshRequest.menuButtonDisplayChanged("Menu button display edit saved")

    assert(request.refreshEntries)
    assert(request.refreshTree)
    assert(request.invalidateTreeIcons)
    assert(!request.refreshDeepHealth)
    assertEquals(request.exportRefreshScope, ExportPreviewRefreshScope.PreviewOnly)
    assert(request.refreshSelectedTreeDetails)
    assert(!request.renderEntriesOnTreeSelection)
    assertEquals(request.stageMessages, Vector("Updating edited menu button...", "Updating export preview..."))
  }

  test("button name edits refresh entry menu labels and tree details") {
    val request = MainWindowRefreshRequest.menuButtonDisplayChanged(
      "Menu button display edit saved",
      Vector(DisplayResourceEdit.Text(DisplayTextField.Name, "New Name"))
    )

    assert(request.refreshEntries)
    assert(request.refreshTree)
    assert(!request.invalidateTreeIcons)
    assert(request.refreshSelectedTreeDetails)
    assert(!request.renderEntriesOnTreeSelection)
    assert(request.refreshExportPreview)
    assert(!request.refreshDeepHealth)
    assertEquals(request.exportRefreshScope, ExportPreviewRefreshScope.PreviewOnly)
  }

  test("button icon edits refresh tree icons without rebuilding entry rows") {
    val request = MainWindowRefreshRequest.menuButtonDisplayChanged(
      "Menu button display edit saved",
      Vector(DisplayResourceEdit.IconPng(Vector[Byte](1, 2, 3)))
    )

    assert(!request.refreshEntries)
    assert(request.refreshTree)
    assert(request.invalidateTreeIcons)
    assert(request.refreshSelectedTreeDetails)
    assert(!request.renderEntriesOnTreeSelection)
    assert(request.refreshExportPreview)
    assert(!request.refreshDeepHealth)
  }

  test("button description edits refresh tree state without rebuilding entry rows") {
    val request = MainWindowRefreshRequest.menuButtonDisplayChanged(
      "Menu button display edit saved",
      Vector(DisplayResourceEdit.Text(DisplayTextField.Description, "New description"))
    )

    assert(!request.refreshEntries)
    assert(request.refreshTree)
    assert(!request.invalidateTreeIcons)
    assert(request.refreshSelectedTreeDetails)
    assert(request.hasUiStage)
    assert(request.refreshExportPreview)
    assert(!request.refreshDeepHealth)
    assertEquals(request.stageMessages, Vector("Updating edited menu button...", "Updating export preview..."))
  }

  test("entry display refresh skips tree work while keeping entry details and preview-only health") {
    val request = MainWindowRefreshRequest.entryDisplayChanged("Entry display edit saved")

    assert(request.refreshEntries)
    assert(!request.refreshTree)
    assert(!request.invalidateTreeIcons)
    assert(request.refreshExportPreview)
    assert(!request.refreshDeepHealth)
    assertEquals(request.exportRefreshScope, ExportPreviewRefreshScope.PreviewOnly)
    assert(request.refreshEntryDetails)
    assertEquals(request.stageMessages, Vector("Updating edited entry display...", "Updating export preview..."))
  }

  test("generated button refresh selects the created button by default without direct entry refresh") {
    val request = MainWindowRefreshRequest.generatedMenuButtonCreated("0x12345678", "SimGoober CS$")

    assert(!request.refreshEntries)
    assert(request.refreshTree)
    assert(request.renderEntriesOnTreeSelection)
    assert(!request.refreshDeepHealth)
    assertEquals(request.exportRefreshScope, ExportPreviewRefreshScope.PreviewOnly)
    assertEquals(request.selectTreeParentId, Some("0x12345678"))
    assertEquals(request.doneMessage, "Created submenu button SimGoober CS$")
    assertEquals(request.stageMessages, Vector("Adding submenu button to tree...", "Updating export preview..."))
  }

  test("generated button creation can select the parent menu after refresh") {
    val request =
      MainWindowRefreshRequest.generatedMenuButtonCreated(
        "0x12345678",
        "SimGoober CS$",
        selectTreeParentId = Some("0x01020304"),
        expandTreeParentId = Some("0x01020304")
      )

    assert(!request.refreshEntries)
    assert(request.refreshTree)
    assert(request.renderEntriesOnTreeSelection)
    assertEquals(request.selectTreeParentId, Some("0x01020304"))
    assertEquals(request.expandTreeParentId, Some("0x01020304"))
    assertEquals(request.doneMessage, "Created submenu button SimGoober CS$")
  }

  test("generated button creation can avoid forcing tree selection") {
    val request =
      MainWindowRefreshRequest.generatedMenuButtonCreated(
        "0x12345678",
        "SimGoober CS$",
        selectTreeParentId = None
      )

    assert(request.refreshTree)
    assertEquals(request.selectTreeParentId, None)
  }

  test("generated button creation can expand the creation parent without selecting it") {
    val request =
      MainWindowRefreshRequest.generatedMenuButtonCreated(
        "0x12345678",
        "SimGoober CS$",
        selectTreeParentId = Some("0xCURRENT"),
        expandTreeParentId = Some("0xPARENT")
      )

    assert(request.refreshTree)
    assertEquals(request.selectTreeParentId, Some("0xCURRENT"))
    assertEquals(request.expandTreeParentId, Some("0xPARENT"))
  }

  private def removalResult(
      removed: Vector[ManagedMenuOperation],
      updated: Vector[ManagedMenuOperation] = Vector.empty
  ): ManagedChangeRemovalResult =
    ManagedChangeRemovalResult(
      project = ManagedMenuProject.empty("refresh-request-test"),
      removedChanges = changes("removed", removed),
      updatedChanges = changes("updated", updated),
      directMatches = removed.size
    )

  private def changes(prefix: String, operations: Vector[ManagedMenuOperation]): Vector[ManagedMenuChange] =
    operations.zipWithIndex.map { case (operation, index) =>
      ManagedMenuChange(s"$prefix-$index", operation)
    }

  private def generatedButton(id: Int = 0x12345678): GeneratedMenuButton =
    GeneratedMenuButton(
      id,
      GeneratedMenuButtonSpec(
        name = "Generated Button",
        description = "Generated from a unit test",
        parentId = 0x01020304,
        itemOrder = 12,
        iconPng = Vector(1, 2, 3),
        seed = Some("generated-button")
      )
    )

  private def menuEntry(): MenuEntryRef =
    MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222), Some(8))
end MainWindowRefreshRequestSuite

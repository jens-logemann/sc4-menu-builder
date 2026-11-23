package ch.jevans.sc4menu.config

import ch.jevans.sc4menu.config.{
  AppConfig,
  AppConfigStore,
  DiagnosticsFilterPreferences,
  EntryScopeContextPreferences,
  EntryScopePreferences,
  EntryFilterPreferences,
  ExportFilterPreferences,
  IconBuilderPreferences,
  TreeFilterPreferences,
  UiPreferences,
  UiSearchPreferences,
  UiSelectionPreferences,
  UiWindowBounds,
  UiWindowPreferences
}

import java.nio.file.{Files, Path}
import java.io.IOException
import scala.jdk.CollectionConverters.*

class AppConfigStoreSuite extends munit.FunSuite:
  test("serialization failure preserves existing settings bytes and removes the temporary file") {
    val root = Files.createTempDirectory("sc4-menu-settings")
    val settings = root.resolve("settings.properties")
    val original = "pluginsFolder=/previous\n".getBytes(java.nio.charset.StandardCharsets.UTF_8)
    try
      Files.write(settings, original)

      val result =
        AppConfigStore.saveWithStore(AppConfig.Default, settings) { (_, output) =>
          output.write("partial settings".getBytes(java.nio.charset.StandardCharsets.UTF_8))
          throw IOException("injected settings serialization failure")
        }

      assert(result.left.exists(_.contains("injected settings serialization failure")))
      assertEquals(Files.readAllBytes(settings).toVector, original.toVector)
      val files =
        val stream = Files.list(root)
        try stream.toArray.map(_.asInstanceOf[Path].getFileName.toString).toVector
        finally stream.close()
      assertEquals(files, Vector(settings.getFileName.toString))
    finally
      Files.deleteIfExists(settings)
      Files.deleteIfExists(root)
  }

  test("returns defaults and marks first launch when settings file is absent") {
    val root = Files.createTempDirectory("sc4-menu-settings")
    try
      val loaded = AppConfigStore.load(root.resolve("missing.properties"))

      assertEquals(loaded.existed, false)
      assertEquals(loaded.config.pluginsFolder, AppConfig.Default.pluginsFolder)
      assertEquals(loaded.config.treeFilters.hideNodesWithoutEntries, false)
      assertEquals(loaded.config.treeFilters.hideNodesWithoutInstalledEntries, false)
      assertEquals(loaded.config.treeFilters.showManagedOnly, false)
      assertEquals(loaded.config.treeFilters.showCanonicalOnly, true)
      assertEquals(loaded.config.treeFilters.showMenusWithInstalledEntries, true)
      assertEquals(loaded.config.entryFilters, EntryFilterPreferences.Default)
      assertEquals(
        loaded.config.ui.entryScopes.thisMenu.filters,
        EntryFilterPreferences.defaultForEntryScope(filterBySelectedMenu = true)
      )
      assertEquals(
        loaded.config.ui.entryScopes.allEntries.filters,
        EntryFilterPreferences.defaultForEntryScope(filterBySelectedMenu = false)
      )
    finally
      Files.deleteIfExists(root)
  }

  test("settings without stored tree filters use the current tree defaults") {
    val root = Files.createTempDirectory("sc4-menu-settings")
    val settings = root.resolve("settings.properties")
    try
      Files.writeString(settings, "entries.filterBySelectedMenu=false\n")

      val loaded = AppConfigStore.load(settings)

      assertEquals(loaded.config.treeFilters, TreeFilterPreferences.Default)
    finally
      Files.deleteIfExists(settings)
      Files.deleteIfExists(root)
  }

  test("partial stored tree filters preserve explicit preferences instead of inheriting new canonical defaults") {
    val root = Files.createTempDirectory("sc4-menu-settings")
    val settings = root.resolve("settings.properties")
    try
      Files.writeString(settings, "tree.hideNodesWithoutEntries=true\n")

      val loaded = AppConfigStore.load(settings)

      assertEquals(loaded.config.treeFilters.hideNodesWithoutEntries, true)
      assertEquals(loaded.config.treeFilters.hideNodesWithoutInstalledEntries, false)
      assertEquals(loaded.config.treeFilters.showManagedOnly, false)
      assertEquals(loaded.config.treeFilters.showCanonicalOnly, false)
      assertEquals(loaded.config.treeFilters.showMenusWithInstalledEntries, false)
    finally
      Files.deleteIfExists(settings)
      Files.deleteIfExists(root)
  }

  test("source-content entry filters reveal hidden assignment states without narrowing") {
    assertEquals(
      EntryFilterPreferences.PatchSourceContents,
      EntryFilterPreferences(
        filterBySelectedMenu = false,
        showRelatedFlora = true,
        showOverridden = true,
        showBlocked = true,
        showNotInstalled = true,
        showManagedOnly = false,
        showNeedsLocationReviewOnly = false
      )
    )
  }

  test("location-review entry filters can stay scoped to the selected menu") {
    val root = Files.createTempDirectory("sc4-menu-settings")
    val settings = root.resolve("settings.properties")
    try
      val config =
        AppConfig.Default.copy(
          entryFilters = EntryFilterPreferences.Default.copy(
            filterBySelectedMenu = true,
            showNeedsLocationReviewOnly = true
          )
        )

      assertEquals(AppConfigStore.save(config, settings), Right(()))
      val loaded = AppConfigStore.load(settings)

      assertEquals(loaded.config.entryFilters.filterBySelectedMenu, true)
      assertEquals(loaded.config.entryFilters.showNeedsLocationReviewOnly, true)
    finally
      Files.deleteIfExists(settings)
      Files.deleteIfExists(root)
  }

  test("top-level entry search and filters seed the active entry scope") {
    val root = Files.createTempDirectory("sc4-menu-settings")
    val settings = root.resolve("settings.properties")
    try
      Files.writeString(
        settings,
        Seq(
          "entries.filterBySelectedMenu=false",
          "entries.showManagedOnly=true",
          "ui.search.entries=all buildings"
        ).mkString(System.lineSeparator())
      )

      val loaded = AppConfigStore.load(settings)

      assertEquals(loaded.config.entryFilters.filterBySelectedMenu, false)
      assertEquals(loaded.config.ui.entryScopes.allEntries.searchText, "all buildings")
      assertEquals(loaded.config.ui.entryScopes.allEntries.filters.filterBySelectedMenu, false)
      assertEquals(loaded.config.ui.entryScopes.allEntries.filters.showManagedOnly, true)
      assertEquals(loaded.config.ui.entryScopes.thisMenu.searchText, "")
      assertEquals(loaded.config.ui.entryScopes.thisMenu.filters, EntryFilterPreferences.Default.copy(filterBySelectedMenu = true))
    finally
      Files.deleteIfExists(settings)
      Files.deleteIfExists(root)
  }

  test("round-trips configured paths") {
    val root = Files.createTempDirectory("sc4-menu-settings")
    val settings = root.resolve("settings.properties")
    try
      val config = AppConfig.Default.copy(
        pluginsFolder = Path.of("/tmp/plugins"),
        gameDataFolder = Some(Path.of("/tmp/game")),
        localeDatFile = Some(Path.of("/tmp/game/English/SimCityLocale.dat")),
        outputFolder = Path.of("/tmp/output"),
        canonicalTreeSourceFolder = Some(Path.of("/tmp/canonical-tree")),
        buttonOverlaySourceFolder = Some(Path.of("/tmp/button-overlays")),
        uiLanguageTag = "de",
        treeFilters = TreeFilterPreferences(
          hideNodesWithoutEntries = false,
          hideNodesWithoutInstalledEntries = true,
          showManagedOnly = true,
          showCanonicalOnly = true,
          showMenusWithInstalledEntries = true
        ),
        entryFilters = EntryFilterPreferences(
          filterBySelectedMenu = false,
          showRelatedFlora = true,
          showOverridden = true,
          showBlocked = false,
          showNotInstalled = true,
          showManagedOnly = true,
          showNeedsLocationReviewOnly = true
        ),
        iconBuilder = IconBuilderPreferences(menuButtonOverlayLabel = Some("Menu 01 Overlay")),
        ui = UiPreferences(
          treeDetailsDividerLocation = Some(384),
          mainDividerLocation = Some(420),
          entryDetailsDividerLocation = Some(421),
          exportDetailsDividerLocation = Some(422),
          patchSourceDetailsDividerLocation = Some(423),
          targetReferenceDetailsDividerLocation = Some(424),
          window = UiWindowPreferences(
            bounds = Some(UiWindowBounds(x = 12, y = 34, width = 1400, height = 900)),
            maximized = true
          ),
          selectedMainTab = Some("Export"),
          selectedDiagnosticsTab = Some("Target References"),
          searches = UiSearchPreferences(
            tree = "flora",
            entries = "willow",
            exportPreview = "pending",
            patchSources = "submenu",
            targetReferences = "not installed"
          ),
          entryScopes = EntryScopePreferences(
            thisMenu = EntryScopeContextPreferences(
              searchText = "seasonal",
              filters = EntryFilterPreferences.Default.copy(
                filterBySelectedMenu = true,
                showRelatedFlora = true
              )
            ),
            allEntries = EntryScopeContextPreferences(
              searchText = "all parks",
              filters = EntryFilterPreferences.Default.copy(
                filterBySelectedMenu = false,
                showOverridden = true,
                showNotInstalled = true
              )
            )
          ),
          expandedTreeParentIds = Some(Set("0x7D5438B3", "0xAE352D86")),
          exportFilters = ExportFilterPreferences(
            showAdditions = false,
            showRemovals = true,
            showOrderChanges = false,
            showResourceEdits = true,
            showIssues = false,
            showSatisfied = true
          ),
          diagnosticsFilters = DiagnosticsFilterPreferences(
            hidePatchRowsWithoutEffectiveAssignments = false,
            hideInstalledTargetReferences = true,
            hideNotInstalledTargetReferences = true,
            hideOverwrittenTargetReferences = true
          ),
          selections = UiSelectionPreferences(
            selectedTreeParentId = Some("0xAE352D86"),
            selectedEntryParentId = Some("0xAE352D86"),
            selectedEntryTarget = Some("0x6534284A-0xE83E0437-0x19620270"),
            selectedExportTarget = Some("resource:0x6534284A-0xE83E0437-0x19620270"),
            selectedPatchSourceFile = Some("899-submenus/example.dat"),
            selectedTargetReferenceTgi = Some("0x6534284A-0xE83E0437-0x19620270")
          ),
          dismissedHelpTopics = Set("entries", "welcome")
        )
      )

      assertEquals(AppConfigStore.save(config, settings), Right(()))
      val loaded = AppConfigStore.load(settings)

      assertEquals(loaded.existed, true)
      assertEquals(loaded.config.pluginsFolder, Path.of("/tmp/plugins"))
      assertEquals(loaded.config.gameDataFolder, Some(Path.of("/tmp/game")))
      assertEquals(loaded.config.localeDatFile, Some(Path.of("/tmp/game/English/SimCityLocale.dat")))
      assertEquals(loaded.config.outputFolder, Path.of("/tmp/output"))
      assertEquals(loaded.config.canonicalTreeSourceFolder, Some(Path.of("/tmp/canonical-tree")))
      assertEquals(loaded.config.buttonOverlaySourceFolder, Some(Path.of("/tmp/button-overlays")))
      assertEquals(loaded.config.uiLanguageTag, "de")
      assertEquals(loaded.config.treeFilters.hideNodesWithoutEntries, false)
      assertEquals(loaded.config.treeFilters.hideNodesWithoutInstalledEntries, true)
      assertEquals(loaded.config.treeFilters.showManagedOnly, true)
      assertEquals(loaded.config.treeFilters.showCanonicalOnly, true)
      assertEquals(loaded.config.treeFilters.showMenusWithInstalledEntries, true)
      assertEquals(loaded.config.entryFilters.filterBySelectedMenu, false)
      assertEquals(loaded.config.entryFilters.showRelatedFlora, true)
      assertEquals(loaded.config.entryFilters.showOverridden, true)
      assertEquals(loaded.config.entryFilters.showBlocked, false)
      assertEquals(loaded.config.entryFilters.showNotInstalled, true)
      assertEquals(loaded.config.entryFilters.showManagedOnly, true)
      assertEquals(loaded.config.entryFilters.showNeedsLocationReviewOnly, true)
      assertEquals(loaded.config.iconBuilder.menuButtonOverlayLabel, Some("Menu 01 Overlay"))
      assertEquals(loaded.config.ui.treeDetailsDividerLocation, Some(384))
      assertEquals(loaded.config.ui.mainDividerLocation, Some(420))
      assertEquals(loaded.config.ui.entryDetailsDividerLocation, Some(421))
      assertEquals(loaded.config.ui.exportDetailsDividerLocation, Some(422))
      assertEquals(loaded.config.ui.patchSourceDetailsDividerLocation, Some(423))
      assertEquals(loaded.config.ui.targetReferenceDetailsDividerLocation, Some(424))
      assertEquals(loaded.config.ui.window.bounds, Some(UiWindowBounds(x = 12, y = 34, width = 1400, height = 900)))
      assertEquals(loaded.config.ui.window.maximized, true)
      assertEquals(loaded.config.ui.selectedMainTab, Some("Export"))
      assertEquals(loaded.config.ui.selectedDiagnosticsTab, Some("Target References"))
      assertEquals(loaded.config.ui.searches.tree, "flora")
      assertEquals(loaded.config.ui.searches.entries, "willow")
      assertEquals(loaded.config.ui.searches.exportPreview, "pending")
      assertEquals(loaded.config.ui.searches.patchSources, "submenu")
      assertEquals(loaded.config.ui.searches.targetReferences, "not installed")
      assertEquals(loaded.config.ui.entryScopes.thisMenu.searchText, "seasonal")
      assertEquals(loaded.config.ui.entryScopes.thisMenu.filters.filterBySelectedMenu, true)
      assertEquals(loaded.config.ui.entryScopes.thisMenu.filters.showRelatedFlora, true)
      assertEquals(loaded.config.ui.entryScopes.allEntries.searchText, "all parks")
      assertEquals(loaded.config.ui.entryScopes.allEntries.filters.filterBySelectedMenu, false)
      assertEquals(loaded.config.ui.entryScopes.allEntries.filters.showOverridden, true)
      assertEquals(loaded.config.ui.entryScopes.allEntries.filters.showNotInstalled, true)
      assertEquals(loaded.config.ui.expandedTreeParentIds, Some(Set("0x7D5438B3", "0xAE352D86")))
      assertEquals(loaded.config.ui.exportFilters.showAdditions, false)
      assertEquals(loaded.config.ui.exportFilters.showRemovals, true)
      assertEquals(loaded.config.ui.exportFilters.showOrderChanges, false)
      assertEquals(loaded.config.ui.exportFilters.showResourceEdits, true)
      assertEquals(loaded.config.ui.exportFilters.showIssues, false)
      assertEquals(loaded.config.ui.exportFilters.showSatisfied, true)
      assertEquals(loaded.config.ui.diagnosticsFilters.hidePatchRowsWithoutEffectiveAssignments, false)
      assertEquals(loaded.config.ui.diagnosticsFilters.hideInstalledTargetReferences, true)
      assertEquals(loaded.config.ui.diagnosticsFilters.hideNotInstalledTargetReferences, true)
      assertEquals(loaded.config.ui.diagnosticsFilters.hideOverwrittenTargetReferences, true)
      assertEquals(loaded.config.ui.selections.selectedTreeParentId, Some("0xAE352D86"))
      assertEquals(loaded.config.ui.selections.selectedEntryParentId, Some("0xAE352D86"))
      assertEquals(loaded.config.ui.selections.selectedEntryTarget, Some("0x6534284A-0xE83E0437-0x19620270"))
      assertEquals(loaded.config.ui.selections.selectedExportTarget, Some("resource:0x6534284A-0xE83E0437-0x19620270"))
      assertEquals(loaded.config.ui.selections.selectedPatchSourceFile, Some("899-submenus/example.dat"))
      assertEquals(loaded.config.ui.selections.selectedTargetReferenceTgi, Some("0x6534284A-0xE83E0437-0x19620270"))
      assertEquals(loaded.config.ui.dismissedHelpTopics, Set("entries", "welcome"))
    finally
      Files.deleteIfExists(settings)
      Files.deleteIfExists(root)
  }

  test("round-trips an intentionally empty tree expansion state") {
    val root = Files.createTempDirectory("sc4-menu-settings")
    val settings = root.resolve("settings.properties")
    try
      val config = AppConfig.Default.copy(ui = AppConfig.Default.ui.copy(expandedTreeParentIds = Some(Set.empty)))

      assertEquals(AppConfigStore.save(config, settings), Right(()))
      val saved = Files.readString(settings)
      assert(saved.contains("ui.tree.expandedParentIds="))

      val loaded = AppConfigStore.load(settings)

      assertEquals(loaded.config.ui.expandedTreeParentIds, Some(Set.empty))
    finally
      Files.deleteIfExists(settings)
      Files.deleteIfExists(root)
  }

  test("round-trips explicit no menu-button overlay preference") {
    val root = Files.createTempDirectory("sc4-menu-settings")
    val settings = root.resolve("settings.properties")
    try
      val config = AppConfig.Default.copy(
        iconBuilder = IconBuilderPreferences(menuButtonOverlayLabel = None)
      )

      assertEquals(AppConfigStore.save(config, settings), Right(()))
      val loaded = AppConfigStore.load(settings)

      assertEquals(loaded.config.iconBuilder.menuButtonOverlayLabel, None)
    finally
      Files.deleteIfExists(settings)
      Files.deleteIfExists(root)
  }

  test("ignores invalid UI divider locations") {
    val root = Files.createTempDirectory("sc4-menu-settings")
    val settings = root.resolve("settings.properties")
    try
      Files.writeString(settings, "ui.treeDetailsDividerLocation=-1\n")

      val loaded = AppConfigStore.load(settings)

      assertEquals(loaded.config.ui.treeDetailsDividerLocation, None)
    finally
      Files.deleteIfExists(settings)
      Files.deleteIfExists(root)
  }

  test("derives button overlay source from canonical tree source when unset") {
    val root = Files.createTempDirectory("sc4-menu-settings")
    val settings = root.resolve("settings.properties")
    try
      val collection = Files.createDirectories(root.resolve("Scoty_SubMenus_Collection_3"))
      val canonical = Files.createDirectories(collection.resolve("scoty_Submenus_Gen"))
      val mask = Files.createDirectories(collection.resolve("Scoty_Submenus_Mask"))
      Files.writeString(settings, s"canonicalTreeSourceFolder=$canonical\n")

      val loaded = AppConfigStore.load(settings)

      assertEquals(loaded.config.canonicalTreeSourceFolder, Some(canonical))
      assertEquals(loaded.config.buttonOverlaySourceFolder, Some(mask))
      assertEquals(AppConfigStore.save(loaded.config, settings), Right(()))
      assert(Files.readString(settings).contains("buttonOverlaySourceFolder"))
    finally
      Files.deleteIfExists(settings)
      Files.deleteIfExists(root.resolve("Scoty_SubMenus_Collection_3").resolve("Scoty_Submenus_Mask"))
      Files.deleteIfExists(root.resolve("Scoty_SubMenus_Collection_3").resolve("scoty_Submenus_Gen"))
      Files.deleteIfExists(root.resolve("Scoty_SubMenus_Collection_3"))
      Files.deleteIfExists(root)
  }

  test("normalizes unsupported language tags to English") {
    val root = Files.createTempDirectory("sc4-menu-settings")
    val settings = root.resolve("settings.properties")
    try
      Files.writeString(settings, "ui.languageTag=xx-Unknown\n")

      val loaded = AppConfigStore.load(settings)

      assertEquals(loaded.config.uiLanguageTag, "en")
    finally
      Files.deleteIfExists(settings)
      Files.deleteIfExists(root)
  }

  test("uses UI language to derive missing Locale DAT path from game data folder") {
    val root = Files.createTempDirectory("sc4-menu-settings")
    val settings = root.resolve("settings.properties")
    try
      val gameData = Files.createDirectories(root.resolve("Game"))
      val germanLocale = Files.createDirectories(gameData.resolve("German")).resolve("SimCityLocale.dat")
      Files.writeString(germanLocale, "locale")
      Files.createDirectories(gameData.resolve("English"))
      Files.writeString(gameData.resolve("English").resolve("SimCityLocale.dat"), "locale")
      Files.writeString(
        settings,
        s"""gameDataFolder=$gameData
           |ui.languageTag=de-CH
           |""".stripMargin
      )

      val loaded = AppConfigStore.load(settings)

      assertEquals(loaded.config.uiLanguageTag, "de")
      assertEquals(loaded.config.localeDatFile, Some(germanLocale))
    finally
      deleteTree(root)
  }

  private def deleteTree(root: Path): Unit =
    if Files.exists(root) then
      val stream = Files.walk(root)
      try stream.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists)
      finally stream.close()
end AppConfigStoreSuite

package ch.jevans.sc4menu.i18n

import ch.jevans.sc4menu.i18n.{I18n, UiLanguage}
import ch.jevans.sc4menu.managed.ManagedProjectHealthState
import ch.jevans.sc4menu.ui.HelpTopics

import java.nio.file.{Files, Path}
import java.util.{Locale, Properties}
import scala.jdk.CollectionConverters.*

class I18nSuite extends munit.FunSuite:
  test("loads every supported language with translated core chrome labels") {
    val englishSettings = I18n.textFor(Locale.ENGLISH, "settings.title")

    UiLanguage.Supported.foreach { language =>
      val settingsTitle = I18n.textFor(language.locale, "settings.title")
      assert(settingsTitle.nonEmpty)
      if language.tag != UiLanguage.DefaultTag then
        assertNotEquals(settingsTitle, englishSettings, clue(language.tag))
    }
  }

  test("keeps all language bundles in sync with the English base keys") {
    val base = properties("Messages.properties")
    val baseKeys = base.stringPropertyNames().asScala.toSet
    assert(baseKeys.nonEmpty)

    UiLanguage.Supported.filterNot(_.tag == UiLanguage.DefaultTag).foreach { language =>
      val localized = properties(s"Messages_${language.tag.replace('-', '_')}.properties")
      assertEquals(localized.stringPropertyNames().asScala.toSet, baseKeys, clue(language.tag))
    }
  }

  test("keeps localized bundle key order aligned with the English base bundle") {
    val baseOrder = propertyKeyOrder("Messages.properties")
    assert(baseOrder.nonEmpty)

    UiLanguage.Supported.filterNot(_.tag == UiLanguage.DefaultTag).foreach { language =>
      val localizedOrder = propertyKeyOrder(s"Messages_${language.tag.replace('-', '_')}.properties")
      assertEquals(localizedOrder, baseOrder, clue(language.tag))
    }
  }

  test("does not duplicate keys inside a bundle file") {
    val bundleNames =
      "Messages.properties" +: UiLanguage.Supported
        .filterNot(_.tag == UiLanguage.DefaultTag)
        .map(language => s"Messages_${language.tag.replace('-', '_')}.properties")

    bundleNames.foreach { bundleName =>
      val path = s"/ch/jevans/sc4menu/i18n/$bundleName"
      val stream = Option(getClass.getResourceAsStream(path)).getOrElse(fail(s"Missing bundle resource $path"))
      try
        val lines = scala.io.Source.fromInputStream(stream, "UTF-8").getLines().toVector
        val keys =
          lines
            .map(_.trim)
            .filter(line => line.nonEmpty && !line.startsWith("#") && !line.startsWith("!"))
            .flatMap(line => line.split("=", 2).headOption)
        val duplicates = keys.groupBy(identity).view.mapValues(_.size).filter(_._2 > 1).keys.toVector.sorted
        assertEquals(duplicates, Vector.empty, clue(bundleName))
      finally stream.close()
    }
  }

  test("defines every literal main-source I18n key in the base bundle") {
    val baseKeys = properties("Messages.properties").stringPropertyNames().asScala.toSet
    val sourceRoot = Path.of("src/main/scala")
    val keyPattern = "(?s)\\bI18n\\.(?:text|textFor)\\s*\\([^)]*?\"([A-Za-z0-9][A-Za-z0-9_.-]*)\"".r
    val missing =
      Files
        .walk(sourceRoot)
        .iterator()
        .asScala
        .filter(path => Files.isRegularFile(path) && path.toString.endsWith(".scala"))
        .flatMap { path =>
          val text = Files.readString(path)
          keyPattern.findAllMatchIn(text).map(_.group(1)).filterNot(baseKeys).map(key => s"$key in $path")
        }
        .toVector
        .sorted

    assertEquals(missing, Vector.empty)
  }

  test("keeps direct logger calls free of localized UI lookups") {
    val sourceRoot = Path.of("src/main/scala")
    val loggerI18nPattern =
      """logger\.(?:info|warning|severe|fine|finer|finest|log)\s*\([^\n]*I18n\.(?:text|textFor)""".r
    val matches =
      Files
        .walk(sourceRoot)
        .iterator()
        .asScala
        .filter(path => Files.isRegularFile(path) && path.toString.endsWith(".scala"))
        .flatMap { path =>
          val text = Files.readString(path)
          loggerI18nPattern.findAllMatchIn(text).map(found => s"${path}:${found.start}: ${found.matched}")
        }
        .toVector
        .sorted

    assertEquals(matches, Vector.empty)
  }

  test("keeps known localized UI message variables out of logs") {
    val sourceRoot = Path.of("src/main/scala")
    val sourceText =
      Files
        .walk(sourceRoot)
        .iterator()
        .asScala
        .filter(path => Files.isRegularFile(path) && path.toString.endsWith(".scala"))
        .map(Files.readString)
        .mkString(System.lineSeparator())
    val forbiddenSnippets = Vector(
      "logger.info(message.replace",
      "logger.info(summary)",
      "logger.log(Level.SEVERE, text",
      "logger.log(Level.SEVERE, message, root)",
      "logger.log(Level.WARNING, s\"$dialogTitle failed",
      """logger.log(Level.WARNING, s"$failurePrefix during '${stage.message}'"""
    )

    forbiddenSnippets.foreach { snippet =>
      assert(!sourceText.contains(snippet), clue(snippet))
    }
  }

  test("formats messages through MessageFormat only when arguments are supplied") {
    assertEquals(I18n.textFor(Locale.ENGLISH, "about.title", "SC4 Menu Builder"), "About SC4 Menu Builder")
    assert(I18n.textFor(Locale.ENGLISH, "about.summary").contains("SimCity 4"))
  }

  test("describes not-installed target references as ignored by SC4") {
    val guidance = I18n.textFor(Locale.ENGLISH, "diagnostics.target.details.guidance")
    val tabTooltip = I18n.textFor(Locale.ENGLISH, "diagnostics.tab.targetReferences.tooltip")
    val columnTooltip = I18n.textFor(Locale.ENGLISH, "diagnostics.target.column.status.tooltip")
    val filtersTooltip = I18n.textFor(Locale.ENGLISH, "diagnostics.target.filters.tooltip.text")
    val help = I18n.textFor(Locale.ENGLISH, "help.topic.diagnostics.body")

    assert(guidance.contains("ignored by SC4"))
    assert(guidance.contains("not installed"))
    assert(tabTooltip.contains("not installed"))
    assert(columnTooltip.contains("not installed"))
    assert(filtersTooltip.contains("not installed"))
    assert(help.contains("not installed"))
    assert(!guidance.contains("valid in SC4"))
    Vector(guidance, tabTooltip, columnTooltip, filtersTooltip, help).foreach { text =>
      assert(!text.toLowerCase(Locale.ROOT).contains("missing"), clue(text))
    }
  }

  test("keeps onboarding workflow notes and Scoty setup link available") {
    val welcome = I18n.textFor(Locale.ENGLISH, "help.topic.welcome.body")
    assert(welcome.contains("Core workflow"))
    assert(welcome.contains("auto-saved"))
    assert(welcome.contains("DBPF"))

    val englishSetup = I18n.textFor(Locale.ENGLISH, "help.topic.setup.body")
    assert(englishSetup.contains("local caches"))
    assert(englishSetup.contains("Later starts"))

    val englishEntries = I18n.textFor(Locale.ENGLISH, "help.topic.entries.body")
    assert(englishEntries.contains("review marker"))
    assert(englishEntries.contains("Needs Review"))
    assert(englishEntries.contains("This Menu / All Entries"))
    assert(!englishEntries.contains("selected-menu filter"))

    val englishDiagnostics = I18n.textFor(Locale.ENGLISH, "help.topic.diagnostics.body")
    assert(englishDiagnostics.contains("All Entries analysis scope"))
    assert(englishDiagnostics.contains("vanilla or implicit entries"))

    val englishLimits = I18n.textFor(Locale.ENGLISH, "help.topic.limits.body")
    assert(englishLimits.contains("Submenus DLL"))
    assert(englishLimits.contains("portable Java application"))
    assert(englishLimits.contains("Non-English translations"))
    assert(englishLimits.contains("thorough human review"))
    assert(englishLimits.contains("Direct multi-menu copies"))
    assert(englishLimits.contains("Flora, network-related items"))
    assert(englishLimits.contains("blocks unsafe output"))
    assert(englishLimits.contains("generated alias"))
    assert(englishLimits.contains("preserving both its size and timestamp"))
    assert(englishLimits.contains("Maintenance &gt; Rebuild Caches"))
    assert(englishLimits.contains("Named export sets"))
    assert(englishLimits.contains("SC4 ignores"))
    assert(!englishLimits.contains("Not-installed references can be valid"))

    val canonicalTooltip = I18n.textFor(Locale.ENGLISH, "settings.path.canonicalTree.tooltip.text")
    val overlayTooltip = I18n.textFor(Locale.ENGLISH, "settings.path.buttonOverlay.tooltip.text")
    assert(canonicalTooltip.contains("Scoty Submenus & Icons Collection"))
    assert(overlayTooltip.contains("Scoty Submenus & Icons Collection"))
    assert(!canonicalTooltip.contains("Scotty"))
    assert(!overlayTooltip.contains("Scotty"))

    UiLanguage.Supported.foreach { language =>
      val setup = I18n.textFor(language.locale, "help.topic.setup.body")
      assert(
        setup.contains("https://community.simtropolis.com/files/file/36825-scoty-submenus-icons-collection/"),
        clue(language.tag)
      )
    }
  }

  test("keeps every help topic localized in every supported bundle") {
    val base = properties("Messages.properties")
    val helpKeys =
      base
        .stringPropertyNames()
        .asScala
        .toVector
        .filter(_.startsWith("help.topic."))
        .sorted
    assertEquals(helpKeys.size, HelpTopics.All.size * 2)

    UiLanguage.Supported.filterNot(_.tag == UiLanguage.DefaultTag).foreach { language =>
      helpKeys.foreach { key =>
        val localized = I18n.textFor(language.locale, key)
        assert(localized.trim.nonEmpty, clue(s"${language.tag}: $key"))
        assert(!localized.startsWith("!"), clue(s"${language.tag}: $key"))
        assertNotEquals(localized, I18n.textFor(Locale.ENGLISH, key), clue(s"${language.tag}: $key"))
      }
    }
  }

  test("keeps Known Limits structure and cache recovery guidance aligned across languages") {
    val englishLimits = I18n.textFor(Locale.ENGLISH, "help.topic.limits.body")
    val expectedBulletCount = englishLimits.sliding("<li>".length).count(_ == "<li>")
    assertEquals(expectedBulletCount, 8)

    UiLanguage.Supported.foreach { language =>
      val limits = I18n.textFor(language.locale, "help.topic.limits.body")
      val bullets = limits.split("</li>").toVector.filter(_.contains("<li>"))
      assertEquals(bullets.size, expectedBulletCount, clue(language.tag))
      assertEquals(
        bullets.count(bullet => bullet.contains("DBPF") && bullet.contains("&gt;")),
        1,
        clue(language.tag)
      )
    }
  }

  test("formats dynamic UI status labels with all placeholders") {
    assertEquals(I18n.textFor(Locale.ENGLISH, "tree.filter.managedChangesOnly", 7), "Show Managed Changes (7)")
    val clipboardSingle =
      I18n.textFor(Locale.ENGLISH, "entryEdit.status.clipboard", "Copied", I18n.textFor(Locale.ENGLISH, "entryEdit.count.entry", 1))
    assertEquals(clipboardSingle, "Copied 1 entry to the clipboard")
    val ignoredSingle =
      I18n.textFor(Locale.ENGLISH, "entryEdit.status.ignoredRows", I18n.textFor(Locale.ENGLISH, "entryEdit.count.readOnlyEntry", 1))
    assertEquals(ignoredSingle, "Ignored 1 read-only entry.")
    val ignoredMany =
      I18n.textFor(Locale.ENGLISH, "entryEdit.status.ignoredRows", I18n.textFor(Locale.ENGLISH, "entryEdit.count.readOnlyEntries", 3))
    assertEquals(ignoredMany, "Ignored 3 read-only entries.")
    UiLanguage.Supported.foreach { language =>
      val entryCount = I18n.textFor(language.locale, "entryEdit.count.entry", 1)
      val readOnlyCount = I18n.textFor(language.locale, "entryEdit.count.readOnlyEntries", 2)
      val clipboard = I18n.textFor(language.locale, "entryEdit.status.clipboard", "Copied", entryCount)
      val ignored = I18n.textFor(language.locale, "entryEdit.status.ignoredRows", readOnlyCount)
      assert(!entryCount.contains("!entryEdit.count.entry!"), clue(language.tag))
      assert(!readOnlyCount.contains("!entryEdit.count.readOnlyEntries!"), clue(language.tag))
      assert(!clipboard.contains("!"), clue(s"${language.tag}: $clipboard"))
      assert(!ignored.contains("!"), clue(s"${language.tag}: $ignored"))
    }
    assertEquals(
      I18n.textFor(Locale.ENGLISH, "entries.status.analysisCounts", "Target Reference Status", 3, 2, 1, 42),
      "Target Reference Status; installed 3, not installed 2, cleanup candidates 1; 42 ms"
    )
    val managedChangeConfirmation =
      I18n.textFor(Locale.ENGLISH, "managedChange.confirm.message", 2, "SimFox Trees", "Moves", 1, "")
    assert(!managedChangeConfirmation.contains("!managedChange.confirm.message!"))
    assert(managedChangeConfirmation.contains("Original SimCity 4 files are not modified."))
    val exportWriteResult =
      I18n.textFor(Locale.ENGLISH, "exportWrite.result.wrote", "/tmp/sc4-menu-builder-patches.dat", 2, 3, 4, 5, 6, 7, "")
    assert(!exportWriteResult.contains("!exportWrite.result.wrote!"))
    assert(exportWriteResult.contains("DBPF patch package"))
    assert(exportWriteResult.contains("Menu assignments: 4"))
    assert(exportWriteResult.contains("Buttons: 6"))
    assert(exportWriteResult.contains("Display resources: 5"))
    assert(exportWriteResult.contains("Aliases: 7"))
    assert(
      exportWriteResult.indexOf("Menu assignments") < exportWriteResult.indexOf("Buttons"),
      clue(exportWriteResult)
    )
    val exportWriteTooltipItems = I18n.textFor(Locale.ENGLISH, "exportWrite.result.tooltip.items")
    assert(exportWriteTooltipItems.contains("Menu assignments"))
    assert(exportWriteTooltipItems.contains("Cohorts"))
    val changedPlugins =
      I18n.textFor(
        Locale.ENGLISH,
        "cachedPlugins.validation.changed",
        " " + I18n.textFor(Locale.ENGLISH, "cachedPlugins.validation.cacheUpdatedSuffix").trim
      )
    assertEquals(
      changedPlugins,
      "Plugins folder changed; press Refresh to merge updated plugins. Updated cache for the next startup."
    )
    val outputFolderFact = I18n.textFor(Locale.ENGLISH, "health.details.suggestedDefaultOutputFolder", "/tmp/zz_sc4-menu-builder")
    assert(outputFolderFact.contains("/tmp/zz_sc4-menu-builder"))
    assert(!outputFolderFact.contains("{0}"))
    val externalOverrideSummary = I18n.textFor(Locale.ENGLISH, "health.details.finding.externalOverrideSummary", 2, 1)
    assert(!externalOverrideSummary.contains("{0}"))
    assert(!externalOverrideSummary.contains("{1}"))
  }

  test("keeps representative English control labels in title style") {
    val expected = Map(
      "diagnostics.overview.section.menuButtonsResources" -> "Menu Buttons and Resources",
      "diagnostics.patchSources.filter.hideWithoutEffectiveAssignments" -> "Hide Patch Sources without Menu-Entry Effects",
      "diagnostics.target.filter.hideNotInstalled" -> "Hide Not Installed ({0})",
      "entries.filter.needsLocationReview" -> "Needs Location Review ({0})",
      "entries.filter.showRelatedFlora" -> "Show Related Flora ({0})",
      "entries.filter.showNotInstalled" -> "Show Not Installed Targets ({0})",
      "entries.scope.patchSource" -> "Patch Source: {0}",
      "export.filter.showDisplayResourceEdits" -> "Show Display Resource Edits ({0})",
      "filter.patchSource.clear" -> "Clear Patch Source Filter",
      "generatedButton.details.title" -> "Submenu Button Details",
      "iconBuilder.field.cropBottom" -> "Crop Bottom",
      "iconSource.filter.entriesInMenu" -> "Entries in This Menu",
      "iconSourcePicker.title" -> "Choose an Existing Icon",
      "settings.path.canonicalTree.tooltip.title" -> "Canonical Tree Source",
      "tree.filter.showCanonicalTree" -> "Show Canonical Tree",
      "tree.filter.showMenusWithInstalledEntries" -> "Show Menus with Installed Entries"
    )

    expected.foreach { (key, value) =>
      assertEquals(I18n.textFor(Locale.ENGLISH, key), value, clue(key))
    }
  }

  test("keeps status and value fragments in sentence case") {
    val expected = Map(
      "common.generatedOnWrite" -> "Generated when written",
      "common.loading" -> "loading",
      "common.noFiltersAvailable" -> "No filters available",
      "common.noUsefulFilters" -> "No useful filters",
      "common.notAssigned" -> "not assigned",
      "common.notLoaded" -> "not loaded",
      "common.notUsedYet" -> "not used yet",
      "export.location.notInstalled" -> "Not installed"
    )

    expected.foreach { (key, value) =>
      assertEquals(I18n.textFor(Locale.ENGLISH, key), value, clue(key))
    }
  }

  test("localizes cache status summaries without embedding English log text") {
    val english =
      I18n.textFor(Locale.ENGLISH, "maintenance.cacheStatus.summary", 12, 3.5, 1, 2, 3, 4, 5, 6)
    assert(english.startsWith("Local cache: 12 cache files, 3.5 MiB;"), clue(english))

    val german =
      I18n.textFor(Locale.GERMAN, "maintenance.cacheStatus.summary", 12, 3.5, 1, 2, 3, 4, 5, 6)
    assert(!german.contains("Local cache"), clue(german))
    assert(german.contains("Lokaler Cache"), clue(german))

    val chinese =
      I18n.textFor(Locale.SIMPLIFIED_CHINESE, "maintenance.cacheStatus.summary", 12, 3.5, 1, 2, 3, 4, 5, 6)
    assert(!chinese.contains("Local cache"), clue(chinese))
    assert(!chinese.contains("{7}"), clue(chinese))

    UiLanguage.Supported.foreach { language =>
      val localized =
        I18n.textFor(language.locale, "maintenance.cacheStatus.summary", 12, 3.5, 1, 2, 3, 4, 5, 6)
      assert(!localized.startsWith("!"), clue(language.tag))
      (0 to 7).foreach(index => assert(!localized.contains(s"{$index}"), clue(s"${language.tag}: $localized")))
      if language.tag != UiLanguage.DefaultTag then assert(!localized.contains("Local cache"), clue(s"${language.tag}: $localized"))
    }
  }

  test("translates representative popup and filter labels in every localized bundle") {
    val keys = Vector(
      "diagnostics.context.showContentsInEntries",
      "diagnostics.target.filter.hideNotInstalled",
      "entries.scope.thisMenu",
      "entryEdit.action.cutMenuButton",
      "entryEdit.action.editDisplayResources",
      "entryEdit.action.pasteEntriesHere",
      "entryEdit.action.pasteMenuButtonHere",
      "export.context.showEntryInEntries",
      "export.filter.showOrderChanges",
      "iconSource.filter.entriesInMenu",
      "managedHealth.state.outputStale",
      "managedChange.kind.move",
      "about.section.sourceTransparency",
      "startup.status.refreshingLocaleResources",
      "tree.filter.showCanonicalTree"
    )

    UiLanguage.Supported.filterNot(_.tag == UiLanguage.DefaultTag).foreach { language =>
      keys.foreach { key =>
        assertNotEquals(
          I18n.textFor(language.locale, key),
          I18n.textFor(Locale.ENGLISH, key),
          clue(s"${language.tag}: $key")
        )
      }
    }
  }

  test("limits exact English fallbacks to technical terms and formatting-only labels") {
    val base = properties("Messages.properties")
    val allowedExactFallbacks = Set(
      "about.runtime.cache",
      "about.runtime.java",
      "about.version",
      "catalog.kind.flora",
      "common.editable",
      "common.filters",
      "common.filters.count",
      "common.ok",
      "details.bullet.countByLabel",
      "details.fact.itemOrder.label",
      "details.fact.menu",
      "details.fact.menu.label",
      "details.fact.menus.label",
      "details.fact.name",
      "details.fact.patchCohortTgi",
      "details.fact.patchCohortTgi.label",
      "details.fact.patchCohorts",
      "details.fact.patchCohorts.label",
      "details.fact.status",
      "details.fact.status.label",
      "details.section.patch",
      "details.section.sources",
      "diagnostics.findings.diagnosticLine",
      "diagnostics.findings.sourceFileLine",
      "diagnostics.overview.patchCohorts",
      "diagnostics.overview.plugins",
      "diagnostics.overview.section.configuration",
      "diagnostics.patchSources.column.cohorts",
      "diagnostics.patchSources.column.file",
      "diagnostics.target.column.status",
      "diagnostics.target.tooltip.patchCohort.title",
      "display.field.description",
      "display.field.name",
      "displayEditor.tab.details",
      "entries.status.partialElapsed",
      "entryEdit.batchMove.scope.sameDat",
      "export.metric.stateValue",
      "export.metric.value",
      "export.order.detail",
      "export.order.inMenu",
      "iconBuilder.field.overlay",
      "iconBuilder.overlay.title",
      "managedChange.removalLabel",
      "managedChange.removalLabel.withDependent",
      "nativeFileChooser.fileType.images",
      "nativeFileChooser.fileType.pngImages",
      "prewarm.progress",
      "settings.discovery.found.localeDat",
      "settings.discovery.found.plugins",
      "settings.path.localeDat.label",
      "settings.path.localeDat.tooltip.title",
      "settings.path.plugins.label",
      "targetAnalysis.progress.phaseEllipsis",
      "tooltip.description"
    )

    UiLanguage.Supported.filterNot(_.tag == UiLanguage.DefaultTag).foreach { language =>
      val localized = properties(s"Messages_${language.tag.replace('-', '_')}.properties")
      val exactFallbacks =
        base.stringPropertyNames().asScala.toSet.filter(key => localized.getProperty(key) == base.getProperty(key))
      val unexpectedFallbacks = exactFallbacks.diff(allowedExactFallbacks)
      assertEquals(unexpectedFallbacks, Set.empty[String], clue(language.tag))
    }
  }

  test("keeps German popup and context menu copy localized") {
    assertEquals(I18n.textFor(Locale.GERMAN, "entryEdit.action.copy.title"), "Einträge kopieren")
    assertEquals(I18n.textFor(Locale.GERMAN, "entryEdit.action.pasteEntriesHere"), "Einträge hier einfügen")
    assertEquals(I18n.textFor(Locale.GERMAN, "export.context.showButtonInTree"), "Button im Baum anzeigen")
    assertEquals(I18n.textFor(Locale.GERMAN, "diagnostics.context.openSourceFolder"), "Quellordner öffnen")
    assertEquals(I18n.textFor(Locale.GERMAN, "managedChange.remove.option", "Verschiebungen"), "Verschiebungen entfernen")
    assertEquals(
      I18n.textFor(Locale.GERMAN, "entries.scope.disabled.patchSource"),
      "Ein Patch-Quellen-Inhaltsfilter steuert diese Ansicht."
    )
  }

  test("maps regional UI language tags to supported base languages") {
    assertEquals(UiLanguage.forTag("de-CH").tag, "de")
    assertEquals(UiLanguage.forTag("pt-BR").tag, "pt")
    assertEquals(UiLanguage.forTag("zh-TW").tag, "zh-Hant")
    assertEquals(UiLanguage.forTag("zh-CN").tag, "zh-Hans")
  }

  test("maps SimCity locale folder names to supported language tags") {
    assertEquals(UiLanguage.forGameLocaleFolder("English").map(_.tag), Some("en"))
    assertEquals(UiLanguage.forGameLocaleFolder("German").map(_.tag), Some("de"))
    assertEquals(UiLanguage.forGameLocaleFolder("Traditional Chinese").map(_.tag), Some("zh-Hant"))
  }

  test("maps SimCityLocale DAT files back to UI languages") {
    assertEquals(
      UiLanguage.forLocaleDatFile(java.nio.file.Path.of("/game/German/SimCityLocale.dat")).map(_.tag),
      Some("de")
    )
    assertEquals(
      UiLanguage.forLocaleDatFile(java.nio.file.Path.of("/game/Traditional Chinese/SimCityLocale.dat")).map(_.tag),
      Some("zh-Hant")
    )
    assertEquals(UiLanguage.forLocaleDatFile(java.nio.file.Path.of("/game/German/Other.dat")), None)
  }

  test("localizes managed health state labels through the active resource bundle") {
    val previous = I18n.languageTag
    try
      I18n.setLanguageTag("de")
      assertEquals(ManagedProjectHealthState.OutputStale.label, "Ausgabe veraltet")
    finally I18n.setLanguageTag(previous)
  }

  private def properties(resourceName: String): Properties =
    val path = s"/ch/jevans/sc4menu/i18n/$resourceName"
    val stream = Option(getClass.getResourceAsStream(path)).getOrElse(fail(s"Missing bundle resource $path"))
    try
      val props = Properties()
      props.load(stream)
      props
    finally stream.close()

  private def propertyKeyOrder(resourceName: String): Vector[String] =
    val path = s"/ch/jevans/sc4menu/i18n/$resourceName"
    val stream = Option(getClass.getResourceAsStream(path)).getOrElse(fail(s"Missing bundle resource $path"))
    try
      scala.io.Source
        .fromInputStream(stream, "UTF-8")
        .getLines()
        .toVector
        .map(_.trim)
        .filter(line => line.nonEmpty && !line.startsWith("#") && !line.startsWith("!"))
        .flatMap(line => line.split("=", 2).headOption)
    finally stream.close()
end I18nSuite

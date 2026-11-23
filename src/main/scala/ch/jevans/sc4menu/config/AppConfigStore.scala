package ch.jevans.sc4menu.config

import ch.jevans.sc4menu.i18n.UiLanguage
import ch.jevans.sc4menu.util.PathSaveOrdering

import java.io.{InputStream, OutputStream}
import java.nio.file.{Files, Path, StandardCopyOption}
import java.util.Properties
import scala.util.control.NonFatal

final case class StoredAppConfig(config: AppConfig, existed: Boolean, diagnostics: Vector[String])

object AppConfigStore:
  private val saveOrdering = PathSaveOrdering()
  def DefaultPath: Path = AppPaths.settingsFile

  def load(path: Path = DefaultPath): StoredAppConfig =
    if !Files.exists(path) then StoredAppConfig(AppConfig.Default, existed = false, Vector.empty)
    else
      val props = Properties()
      var input: InputStream = null
      try
        input = Files.newInputStream(path)
        props.load(input)
        StoredAppConfig(fromProperties(props), existed = true, Vector.empty)
      catch
        case NonFatal(error) =>
          StoredAppConfig(
            AppConfig.Default,
            existed = true,
            Vector(s"Could not read settings file $path: ${message(error)}")
          )
      finally
        if input != null then input.close()

  def save(config: AppConfig, path: Path = DefaultPath): Either[String, Unit] =
    saveWithStore(config, path) { (props, output) =>
      props.store(output, "SC4 Menu Builder settings")
    }

  private[sc4menu] def saveGuarded(config: AppConfig, path: Path = DefaultPath)(
      commitIfCurrent: (() => Unit) => Boolean): Either[String, Unit] =
    saveWithStore(config, path, commitIfCurrent)((props, output) => props.store(output, "SC4 Menu Builder settings"))

  private[sc4menu] def saveWithStore(
      config: AppConfig,
      path: Path,
      commitIfCurrent: (() => Unit) => Boolean = action => { action(); true }
  )(store: (Properties, OutputStream) => Unit): Either[String, Unit] =
    val absolutePath = path.toAbsolutePath.normalize()
    val reservation = saveOrdering.reserve(absolutePath)
    var temp: Path = null
    try
      val parent = absolutePath.getParent
      Option(parent).foreach(Files.createDirectories(_))
      temp = Files.createTempFile(parent, s".${absolutePath.getFileName}.", ".tmp")
      var output: OutputStream = null
      try
        output = Files.newOutputStream(temp)
        store(toProperties(config), output)
      finally if output != null then output.close()
      if reservation.commitIfCurrent(() => commitIfCurrent(() => moveIntoPlace(temp, absolutePath))) then
        temp = null
        Right(())
      else Left(s"Settings save was superseded or its request is no longer current: $path")
    catch
      case NonFatal(error) => Left(s"Could not save settings file $path: ${message(error)}")
    finally
      try
        if temp != null then
          try Files.deleteIfExists(temp)
          catch case NonFatal(_) => ()
      finally reservation.close()

  private def moveIntoPlace(temp: Path, output: Path): Unit =
    try Files.move(temp, output, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE)
    catch case _: java.nio.file.AtomicMoveNotSupportedException =>
      Files.move(temp, output, StandardCopyOption.REPLACE_EXISTING)

  private def fromProperties(props: Properties): AppConfig =
    val plugins = pathProperty(props, "pluginsFolder").getOrElse(AppConfig.Default.pluginsFolder)
    val gameData = pathProperty(props, "gameDataFolder")
    val languageTag = languageTagProperty(props, "ui.languageTag").getOrElse(AppConfig.Default.uiLanguageTag)
    val locale = pathProperty(props, "localeDatFile").orElse(gameData.map(path => AppConfig.defaultLocaleDatFile(path, languageTag)))
    val output = pathProperty(props, "outputFolder").getOrElse(AppConfig.suggestedOutputFolder(plugins))
    val canonicalTreeSource =
      pathProperty(props, "canonicalTreeSourceFolder")
        .orElse(AppConfig.Default.canonicalTreeSourceFolder)
    val buttonOverlaySource =
      pathProperty(props, "buttonOverlaySourceFolder")
        .orElse(canonicalTreeSource.flatMap(SettingsPathDiscovery.buttonOverlaySourceFor))
    val entryFilters = entryFilterPreferences(props)
    AppConfig.Default.copy(
      pluginsFolder = plugins,
      gameDataFolder = gameData,
      localeDatFile = locale,
      outputFolder = output,
      canonicalTreeSourceFolder = canonicalTreeSource,
      buttonOverlaySourceFolder = buttonOverlaySource,
      uiLanguageTag = languageTag,
      treeFilters = treeFilterPreferences(props),
      entryFilters = entryFilters,
      iconBuilder = iconBuilderPreferences(props),
      ui = uiPreferences(props, entryFilters)
    )

  private def toProperties(config: AppConfig): Properties =
    val props = Properties()
    props.setProperty("pluginsFolder", config.pluginsFolder.toString)
    config.gameDataFolder.foreach(path => props.setProperty("gameDataFolder", path.toString))
    config.localeDatFile.foreach(path => props.setProperty("localeDatFile", path.toString))
    props.setProperty("outputFolder", config.outputFolder.toString)
    config.canonicalTreeSourceFolder.foreach(path => props.setProperty("canonicalTreeSourceFolder", path.toString))
    config.buttonOverlaySourceFolder.foreach(path => props.setProperty("buttonOverlaySourceFolder", path.toString))
    props.setProperty("ui.languageTag", UiLanguage.forTag(config.uiLanguageTag).tag)
    props.setProperty("tree.hideNodesWithoutEntries", config.treeFilters.hideNodesWithoutEntries.toString)
    props.setProperty("tree.hideNodesWithoutInstalledEntries", config.treeFilters.hideNodesWithoutInstalledEntries.toString)
    props.setProperty("tree.showManagedOnly", config.treeFilters.showManagedOnly.toString)
    props.setProperty("tree.showCanonicalOnly", config.treeFilters.showCanonicalOnly.toString)
    props.setProperty("tree.showMenusWithInstalledEntries", config.treeFilters.showMenusWithInstalledEntries.toString)
    props.setProperty("entries.filterBySelectedMenu", config.entryFilters.filterBySelectedMenu.toString)
    props.setProperty("entries.showRelatedFlora", config.entryFilters.showRelatedFlora.toString)
    props.setProperty("entries.showOverridden", config.entryFilters.showOverridden.toString)
    props.setProperty("entries.showBlocked", config.entryFilters.showBlocked.toString)
    props.setProperty("entries.showNotInstalled", config.entryFilters.showNotInstalled.toString)
    props.setProperty("entries.showManagedOnly", config.entryFilters.showManagedOnly.toString)
    props.setProperty("entries.showNeedsLocationReviewOnly", config.entryFilters.showNeedsLocationReviewOnly.toString)
    props.setProperty(
      "iconBuilder.menuButtonOverlayLabel",
      config.iconBuilder.menuButtonOverlayLabel.getOrElse(AppConfigStore.NoMenuButtonOverlayValue)
    )
    config.ui.treeDetailsDividerLocation.foreach(location =>
      props.setProperty("ui.treeDetailsDividerLocation", location.toString)
    )
    config.ui.mainDividerLocation.foreach(location => props.setProperty("ui.mainDividerLocation", location.toString))
    config.ui.entryDetailsDividerLocation.foreach(location => props.setProperty("ui.entryDetailsDividerLocation", location.toString))
    config.ui.exportDetailsDividerLocation.foreach(location => props.setProperty("ui.exportDetailsDividerLocation", location.toString))
    config.ui.patchSourceDetailsDividerLocation.foreach(location =>
      props.setProperty("ui.patchSourceDetailsDividerLocation", location.toString)
    )
    config.ui.targetReferenceDetailsDividerLocation.foreach(location =>
      props.setProperty("ui.targetReferenceDetailsDividerLocation", location.toString)
    )
    config.ui.window.bounds.foreach { bounds =>
      props.setProperty("ui.window.x", bounds.x.toString)
      props.setProperty("ui.window.y", bounds.y.toString)
      props.setProperty("ui.window.width", bounds.width.toString)
      props.setProperty("ui.window.height", bounds.height.toString)
    }
    props.setProperty("ui.window.maximized", config.ui.window.maximized.toString)
    setOptionalProperty(props, "ui.selectedMainTab", config.ui.selectedMainTab)
    setOptionalProperty(props, "ui.selectedDiagnosticsTab", config.ui.selectedDiagnosticsTab)
    setNonEmptyProperty(props, "ui.search.tree", config.ui.searches.tree)
    setNonEmptyProperty(props, "ui.search.entries", config.ui.searches.entries)
    setNonEmptyProperty(props, "ui.search.export", config.ui.searches.exportPreview)
    setNonEmptyProperty(props, "ui.search.patchSources", config.ui.searches.patchSources)
    setNonEmptyProperty(props, "ui.search.targetReferences", config.ui.searches.targetReferences)
    setEntryScopeContextProperties(props, "ui.entries.scope.thisMenu", config.ui.entryScopes.thisMenu)
    setEntryScopeContextProperties(props, "ui.entries.scope.allEntries", config.ui.entryScopes.allEntries)
    setOptionalStringSetProperty(props, "ui.tree.expandedParentIds", config.ui.expandedTreeParentIds)
    props.setProperty("ui.export.showAdditions", config.ui.exportFilters.showAdditions.toString)
    props.setProperty("ui.export.showRemovals", config.ui.exportFilters.showRemovals.toString)
    props.setProperty("ui.export.showOrderChanges", config.ui.exportFilters.showOrderChanges.toString)
    props.setProperty("ui.export.showResourceEdits", config.ui.exportFilters.showResourceEdits.toString)
    props.setProperty("ui.export.showIssues", config.ui.exportFilters.showIssues.toString)
    props.setProperty("ui.export.showSatisfied", config.ui.exportFilters.showSatisfied.toString)
    props.setProperty(
      "ui.diagnostics.hidePatchRowsWithoutEffectiveAssignments",
      config.ui.diagnosticsFilters.hidePatchRowsWithoutEffectiveAssignments.toString
    )
    props.setProperty("ui.diagnostics.hideInstalledTargetReferences", config.ui.diagnosticsFilters.hideInstalledTargetReferences.toString)
    props.setProperty("ui.diagnostics.hideNotInstalledTargetReferences", config.ui.diagnosticsFilters.hideNotInstalledTargetReferences.toString)
    props.setProperty("ui.diagnostics.hideOverwrittenTargetReferences", config.ui.diagnosticsFilters.hideOverwrittenTargetReferences.toString)
    setOptionalProperty(props, "ui.selection.treeParentId", config.ui.selections.selectedTreeParentId)
    setOptionalProperty(props, "ui.selection.entryParentId", config.ui.selections.selectedEntryParentId)
    setOptionalProperty(props, "ui.selection.entryTarget", config.ui.selections.selectedEntryTarget)
    setOptionalProperty(props, "ui.selection.exportTarget", config.ui.selections.selectedExportTarget)
    setOptionalProperty(props, "ui.selection.patchSourceFile", config.ui.selections.selectedPatchSourceFile)
    setOptionalProperty(props, "ui.selection.targetReferenceTgi", config.ui.selections.selectedTargetReferenceTgi)
    setStringSetProperty(props, "ui.help.dismissedTopics", config.ui.dismissedHelpTopics)
    props

  private def pathProperty(props: Properties, key: String): Option[Path] =
    Option(props.getProperty(key)).map(_.trim).filter(_.nonEmpty).map(Path.of(_))

  private def treeFilterPreferences(props: Properties): TreeFilterPreferences =
    val hasStoredTreeFilters = AppConfigStore.TreeFilterKeys.exists(props.containsKey)
    def fallback(defaultValue: Boolean): Boolean =
      if hasStoredTreeFilters then false else defaultValue
    TreeFilterPreferences(
      hideNodesWithoutEntries = booleanProperty(props, "tree.hideNodesWithoutEntries")
        .getOrElse(fallback(TreeFilterPreferences.Default.hideNodesWithoutEntries)),
      hideNodesWithoutInstalledEntries = booleanProperty(props, "tree.hideNodesWithoutInstalledEntries")
        .getOrElse(fallback(TreeFilterPreferences.Default.hideNodesWithoutInstalledEntries)),
      showManagedOnly = booleanProperty(props, "tree.showManagedOnly")
        .getOrElse(TreeFilterPreferences.Default.showManagedOnly),
      showCanonicalOnly = booleanProperty(props, "tree.showCanonicalOnly")
        .getOrElse(fallback(TreeFilterPreferences.Default.showCanonicalOnly)),
      showMenusWithInstalledEntries = booleanProperty(props, "tree.showMenusWithInstalledEntries")
        .getOrElse(fallback(TreeFilterPreferences.Default.showMenusWithInstalledEntries))
    )

  private def entryFilterPreferences(props: Properties): EntryFilterPreferences =
    EntryFilterPreferences(
      filterBySelectedMenu = booleanProperty(props, "entries.filterBySelectedMenu")
        .getOrElse(EntryFilterPreferences.Default.filterBySelectedMenu),
      showRelatedFlora = booleanProperty(props, "entries.showRelatedFlora")
        .getOrElse(EntryFilterPreferences.Default.showRelatedFlora),
      showOverridden = booleanProperty(props, "entries.showOverridden")
        .getOrElse(EntryFilterPreferences.Default.showOverridden),
      showBlocked = booleanProperty(props, "entries.showBlocked")
        .getOrElse(EntryFilterPreferences.Default.showBlocked),
      showNotInstalled = booleanProperty(props, "entries.showNotInstalled")
        .getOrElse(EntryFilterPreferences.Default.showNotInstalled),
      showManagedOnly = booleanProperty(props, "entries.showManagedOnly")
        .getOrElse(EntryFilterPreferences.Default.showManagedOnly),
      showNeedsLocationReviewOnly = booleanProperty(props, "entries.showNeedsLocationReviewOnly")
        .getOrElse(EntryFilterPreferences.Default.showNeedsLocationReviewOnly)
    )

  private def iconBuilderPreferences(props: Properties): IconBuilderPreferences =
    val label =
      Option(props.getProperty("iconBuilder.menuButtonOverlayLabel"))
        .map(_.trim)
        .filter(_.nonEmpty)
        .map {
          case AppConfigStore.NoMenuButtonOverlayValue => None
          case value                                   => Some(value)
        }
        .getOrElse(IconBuilderPreferences.Default.menuButtonOverlayLabel)
    IconBuilderPreferences(menuButtonOverlayLabel = label)

  private def uiPreferences(props: Properties, legacyEntryFilters: EntryFilterPreferences): UiPreferences =
    val legacyEntrySearch = stringProperty(props, "ui.search.entries")
    UiPreferences(
      treeDetailsDividerLocation =
        positiveIntProperty(props, "ui.treeDetailsDividerLocation"),
      mainDividerLocation = positiveIntProperty(props, "ui.mainDividerLocation"),
      entryDetailsDividerLocation = positiveIntProperty(props, "ui.entryDetailsDividerLocation"),
      exportDetailsDividerLocation = positiveIntProperty(props, "ui.exportDetailsDividerLocation"),
      patchSourceDetailsDividerLocation = positiveIntProperty(props, "ui.patchSourceDetailsDividerLocation"),
      targetReferenceDetailsDividerLocation = positiveIntProperty(props, "ui.targetReferenceDetailsDividerLocation"),
      window = uiWindowPreferences(props),
      selectedMainTab = optionalStringProperty(props, "ui.selectedMainTab"),
      selectedDiagnosticsTab = optionalStringProperty(props, "ui.selectedDiagnosticsTab"),
      searches = UiSearchPreferences(
        tree = stringProperty(props, "ui.search.tree"),
        entries = legacyEntrySearch,
        exportPreview = stringProperty(props, "ui.search.export"),
        patchSources = stringProperty(props, "ui.search.patchSources"),
        targetReferences = stringProperty(props, "ui.search.targetReferences")
      ),
      entryScopes = entryScopePreferences(props, legacyEntryFilters, legacyEntrySearch),
      expandedTreeParentIds = optionalStringSetProperty(props, "ui.tree.expandedParentIds"),
      exportFilters = ExportFilterPreferences(
        showAdditions = booleanProperty(props, "ui.export.showAdditions")
          .getOrElse(ExportFilterPreferences().showAdditions),
        showRemovals = booleanProperty(props, "ui.export.showRemovals")
          .getOrElse(ExportFilterPreferences().showRemovals),
        showOrderChanges = booleanProperty(props, "ui.export.showOrderChanges")
          .getOrElse(ExportFilterPreferences().showOrderChanges),
        showResourceEdits = booleanProperty(props, "ui.export.showResourceEdits")
          .getOrElse(ExportFilterPreferences().showResourceEdits),
        showIssues = booleanProperty(props, "ui.export.showIssues")
          .getOrElse(ExportFilterPreferences().showIssues),
        showSatisfied = booleanProperty(props, "ui.export.showSatisfied")
          .getOrElse(ExportFilterPreferences().showSatisfied)
      ),
      diagnosticsFilters = DiagnosticsFilterPreferences(
        hidePatchRowsWithoutEffectiveAssignments =
          booleanProperty(props, "ui.diagnostics.hidePatchRowsWithoutEffectiveAssignments")
            .getOrElse(DiagnosticsFilterPreferences().hidePatchRowsWithoutEffectiveAssignments),
        hideInstalledTargetReferences = booleanProperty(props, "ui.diagnostics.hideInstalledTargetReferences")
          .getOrElse(DiagnosticsFilterPreferences().hideInstalledTargetReferences),
        hideNotInstalledTargetReferences = booleanProperty(props, "ui.diagnostics.hideNotInstalledTargetReferences")
          .getOrElse(DiagnosticsFilterPreferences().hideNotInstalledTargetReferences),
        hideOverwrittenTargetReferences = booleanProperty(props, "ui.diagnostics.hideOverwrittenTargetReferences")
          .getOrElse(DiagnosticsFilterPreferences().hideOverwrittenTargetReferences)
      ),
      selections = UiSelectionPreferences(
        selectedTreeParentId = optionalStringProperty(props, "ui.selection.treeParentId"),
        selectedEntryParentId = optionalStringProperty(props, "ui.selection.entryParentId"),
        selectedEntryTarget = optionalStringProperty(props, "ui.selection.entryTarget"),
        selectedExportTarget = optionalStringProperty(props, "ui.selection.exportTarget"),
        selectedPatchSourceFile = optionalStringProperty(props, "ui.selection.patchSourceFile"),
        selectedTargetReferenceTgi = optionalStringProperty(props, "ui.selection.targetReferenceTgi")
      ),
      dismissedHelpTopics = stringSetProperty(props, "ui.help.dismissedTopics")
    )

  private def entryScopePreferences(
      props: Properties,
      legacyEntryFilters: EntryFilterPreferences,
      legacyEntrySearch: String
  ): EntryScopePreferences =
    val scopedKeysPresent =
      Vector("ui.entries.scope.thisMenu", "ui.entries.scope.allEntries").exists(prefix =>
        props.containsKey(s"$prefix.search") ||
          EntryFilterPropertySuffixes.exists(suffix => props.containsKey(s"$prefix.$suffix"))
      )
    if scopedKeysPresent then
      EntryScopePreferences(
        thisMenu = entryScopeContextPreferences(
          props,
          "ui.entries.scope.thisMenu",
          EntryScopeContextPreferences.ThisMenuDefault,
          filterBySelectedMenu = true
        ),
        allEntries = entryScopeContextPreferences(
          props,
          "ui.entries.scope.allEntries",
          EntryScopeContextPreferences.AllEntriesDefault,
          filterBySelectedMenu = false
        )
      )
    else
      val thisMenu =
        if legacyEntryFilters.filterBySelectedMenu then
          EntryScopeContextPreferences(legacyEntrySearch, legacyEntryFilters.copy(filterBySelectedMenu = true))
        else EntryScopeContextPreferences.ThisMenuDefault
      val allEntries =
        if !legacyEntryFilters.filterBySelectedMenu then
          EntryScopeContextPreferences(legacyEntrySearch, legacyEntryFilters.copy(filterBySelectedMenu = false))
        else EntryScopeContextPreferences.AllEntriesDefault
      EntryScopePreferences(thisMenu = thisMenu, allEntries = allEntries)

  private def entryScopeContextPreferences(
      props: Properties,
      prefix: String,
      defaultValue: EntryScopeContextPreferences,
      filterBySelectedMenu: Boolean
  ): EntryScopeContextPreferences =
    EntryScopeContextPreferences(
      searchText = stringProperty(props, s"$prefix.search"),
      filters = entryScopeFilterPreferences(props, prefix, defaultValue.filters)
        .copy(filterBySelectedMenu = filterBySelectedMenu)
    )

  private def entryScopeFilterPreferences(
      props: Properties,
      prefix: String,
      defaultValue: EntryFilterPreferences
  ): EntryFilterPreferences =
    EntryFilterPreferences(
      filterBySelectedMenu = booleanProperty(props, s"$prefix.filterBySelectedMenu")
        .getOrElse(defaultValue.filterBySelectedMenu),
      showRelatedFlora = booleanProperty(props, s"$prefix.showRelatedFlora")
        .getOrElse(defaultValue.showRelatedFlora),
      showOverridden = booleanProperty(props, s"$prefix.showOverridden")
        .getOrElse(defaultValue.showOverridden),
      showBlocked = booleanProperty(props, s"$prefix.showBlocked")
        .getOrElse(defaultValue.showBlocked),
      showNotInstalled = booleanProperty(props, s"$prefix.showNotInstalled")
        .getOrElse(defaultValue.showNotInstalled),
      showManagedOnly = booleanProperty(props, s"$prefix.showManagedOnly")
        .getOrElse(defaultValue.showManagedOnly),
      showNeedsLocationReviewOnly = booleanProperty(props, s"$prefix.showNeedsLocationReviewOnly")
        .getOrElse(defaultValue.showNeedsLocationReviewOnly)
    )

  private def uiWindowPreferences(props: Properties): UiWindowPreferences =
    val bounds =
      for
        x <- intProperty(props, "ui.window.x")
        y <- intProperty(props, "ui.window.y")
        width <- positiveIntProperty(props, "ui.window.width")
        height <- positiveIntProperty(props, "ui.window.height")
      yield UiWindowBounds(x, y, width, height)
    UiWindowPreferences(
      bounds = bounds,
      maximized = booleanProperty(props, "ui.window.maximized").getOrElse(UiWindowPreferences().maximized)
    )

  private def booleanProperty(props: Properties, key: String): Option[Boolean] =
    Option(props.getProperty(key))
      .map(_.trim)
      .filter(_.nonEmpty)
      .flatMap {
        case "true"  => Some(true)
        case "false" => Some(false)
        case _       => None
      }

  private def intProperty(props: Properties, key: String): Option[Int] =
    Option(props.getProperty(key))
      .map(_.trim)
      .filter(_.nonEmpty)
      .flatMap(_.toIntOption)

  private def positiveIntProperty(props: Properties, key: String): Option[Int] =
    intProperty(props, key).filter(_ > 0)

  private def optionalStringProperty(props: Properties, key: String): Option[String] =
    Option(props.getProperty(key)).map(_.trim).filter(_.nonEmpty)

  private def stringProperty(props: Properties, key: String): String =
    Option(props.getProperty(key)).getOrElse("")

  private def languageTagProperty(props: Properties, key: String): Option[String] =
    optionalStringProperty(props, key).map(UiLanguage.forTag).map(_.tag)

  private def setOptionalProperty(props: Properties, key: String, value: Option[String]): Unit =
    value.map(_.trim).filter(_.nonEmpty).foreach(props.setProperty(key, _))

  private def setNonEmptyProperty(props: Properties, key: String, value: String): Unit =
    if value.nonEmpty then props.setProperty(key, value)

  private def setEntryScopeContextProperties(
      props: Properties,
      prefix: String,
      context: EntryScopeContextPreferences
  ): Unit =
    setNonEmptyProperty(props, s"$prefix.search", context.searchText)
    props.setProperty(s"$prefix.filterBySelectedMenu", context.filters.filterBySelectedMenu.toString)
    props.setProperty(s"$prefix.showRelatedFlora", context.filters.showRelatedFlora.toString)
    props.setProperty(s"$prefix.showOverridden", context.filters.showOverridden.toString)
    props.setProperty(s"$prefix.showBlocked", context.filters.showBlocked.toString)
    props.setProperty(s"$prefix.showNotInstalled", context.filters.showNotInstalled.toString)
    props.setProperty(s"$prefix.showManagedOnly", context.filters.showManagedOnly.toString)
    props.setProperty(s"$prefix.showNeedsLocationReviewOnly", context.filters.showNeedsLocationReviewOnly.toString)

  private def stringSetProperty(props: Properties, key: String): Set[String] =
    Option(props.getProperty(key))
      .map(_.split(",").iterator.map(_.trim).filter(_.nonEmpty).toSet)
      .getOrElse(Set.empty)

  private def optionalStringSetProperty(props: Properties, key: String): Option[Set[String]] =
    Option.when(props.containsKey(key))(stringSetProperty(props, key))

  private def setStringSetProperty(props: Properties, key: String, values: Set[String]): Unit =
    val normalized = values.iterator.map(_.trim).filter(_.nonEmpty).toVector.sorted
    if normalized.nonEmpty then props.setProperty(key, normalized.mkString(","))

  private def setOptionalStringSetProperty(props: Properties, key: String, values: Option[Set[String]]): Unit =
    values.foreach { set =>
      val normalized = set.iterator.map(_.trim).filter(_.nonEmpty).toVector.sorted
      props.setProperty(key, normalized.mkString(","))
    }

  private def message(error: Throwable): String =
    Option(error.getMessage).filter(_.nonEmpty).getOrElse(error.getClass.getSimpleName)

  private val TreeFilterKeys: Set[String] =
    Set(
      "tree.hideNodesWithoutEntries",
      "tree.hideNodesWithoutInstalledEntries",
      "tree.showManagedOnly",
      "tree.showCanonicalOnly",
      "tree.showMenusWithInstalledEntries"
    )

  private val EntryFilterPropertySuffixes: Set[String] =
    Set(
      "filterBySelectedMenu",
      "showRelatedFlora",
      "showOverridden",
      "showBlocked",
      "showNotInstalled",
      "showManagedOnly",
      "showNeedsLocationReviewOnly"
    )

  private val NoMenuButtonOverlayValue = "<none>"

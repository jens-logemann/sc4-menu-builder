package ch.jevans.sc4menu.config

import java.nio.file.{Files, Path}
import java.nio.file.attribute.BasicFileAttributes
import java.util.function.BiPredicate
import ch.jevans.sc4menu.i18n.UiLanguage
import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal

final case class AppConfig(
    pluginsFolder: Path,
    gameDataFolder: Option[Path],
    localeDatFile: Option[Path],
    outputFolder: Path,
    canonicalTreeSourceFolder: Option[Path],
    buttonOverlaySourceFolder: Option[Path],
    uiLanguageTag: String,
    includeDisabledFiles: Boolean,
    disabledSwitchMode: DisabledSwitchMode,
    treeFilters: TreeFilterPreferences,
    entryFilters: EntryFilterPreferences,
    iconBuilder: IconBuilderPreferences,
    ui: UiPreferences
):
  def withPluginsFolder(path: Path): AppConfig = copy(
    pluginsFolder = path,
    outputFolder = AppConfig.suggestedOutputFolder(path)
  )

  def buttonOverlayLookupFolder: Option[Path] =
    buttonOverlaySourceFolder.orElse(canonicalTreeSourceFolder)

  def uiLanguage: UiLanguage =
    UiLanguage.forTag(uiLanguageTag)

enum DisabledSwitchMode:
  case SoftUntilSave
  case HardOnSaveWithConfirmation

final case class TreeFilterPreferences(
    hideNodesWithoutEntries: Boolean,
    hideNodesWithoutInstalledEntries: Boolean,
    showManagedOnly: Boolean = false,
    showCanonicalOnly: Boolean = false,
    showMenusWithInstalledEntries: Boolean = false
)

final case class EntryFilterPreferences(
    filterBySelectedMenu: Boolean,
    showRelatedFlora: Boolean,
    showOverridden: Boolean,
    showBlocked: Boolean,
    showNotInstalled: Boolean = false,
    showManagedOnly: Boolean,
    showNeedsLocationReviewOnly: Boolean = false
)

final case class IconBuilderPreferences(
    menuButtonOverlayLabel: Option[String]
)

final case class UiWindowBounds(
    x: Int,
    y: Int,
    width: Int,
    height: Int
)

final case class UiWindowPreferences(
    bounds: Option[UiWindowBounds] = None,
    maximized: Boolean = false
)

final case class ExportFilterPreferences(
    showAdditions: Boolean = true,
    showRemovals: Boolean = true,
    showOrderChanges: Boolean = true,
    showResourceEdits: Boolean = true,
    showIssues: Boolean = true,
    showSatisfied: Boolean = false
)

final case class DiagnosticsFilterPreferences(
    hidePatchRowsWithoutEffectiveAssignments: Boolean = true,
    hideInstalledTargetReferences: Boolean = false,
    hideNotInstalledTargetReferences: Boolean = false,
    hideOverwrittenTargetReferences: Boolean = false
)

final case class UiSearchPreferences(
    tree: String = "",
    entries: String = "",
    exportPreview: String = "",
    patchSources: String = "",
    targetReferences: String = ""
)

final case class EntryScopeContextPreferences(
    searchText: String = "",
    filters: EntryFilterPreferences
)

final case class EntryScopePreferences(
    thisMenu: EntryScopeContextPreferences = EntryScopeContextPreferences.ThisMenuDefault,
    allEntries: EntryScopeContextPreferences = EntryScopeContextPreferences.AllEntriesDefault
)

final case class UiSelectionPreferences(
    selectedTreeParentId: Option[String] = None,
    selectedEntryParentId: Option[String] = None,
    selectedEntryTarget: Option[String] = None,
    selectedExportTarget: Option[String] = None,
    selectedPatchSourceFile: Option[String] = None,
    selectedTargetReferenceTgi: Option[String] = None
)

final case class UiPreferences(
    treeDetailsDividerLocation: Option[Int] = None,
    mainDividerLocation: Option[Int] = None,
    entryDetailsDividerLocation: Option[Int] = None,
    exportDetailsDividerLocation: Option[Int] = None,
    patchSourceDetailsDividerLocation: Option[Int] = None,
    targetReferenceDetailsDividerLocation: Option[Int] = None,
    window: UiWindowPreferences = UiWindowPreferences(),
    selectedMainTab: Option[String] = None,
    selectedDiagnosticsTab: Option[String] = None,
    searches: UiSearchPreferences = UiSearchPreferences(),
    entryScopes: EntryScopePreferences = EntryScopePreferences(),
    expandedTreeParentIds: Option[Set[String]] = None,
    exportFilters: ExportFilterPreferences = ExportFilterPreferences(),
    diagnosticsFilters: DiagnosticsFilterPreferences = DiagnosticsFilterPreferences(),
    selections: UiSelectionPreferences = UiSelectionPreferences(),
    dismissedHelpTopics: Set[String] = Set.empty
)

object TreeFilterPreferences:
  val Default: TreeFilterPreferences =
    TreeFilterPreferences(
      hideNodesWithoutEntries = false,
      hideNodesWithoutInstalledEntries = false,
      showManagedOnly = false,
      showCanonicalOnly = true,
      showMenusWithInstalledEntries = true
    )

  val Reveal: TreeFilterPreferences =
    TreeFilterPreferences(
      hideNodesWithoutEntries = false,
      hideNodesWithoutInstalledEntries = false,
      showManagedOnly = false,
      showCanonicalOnly = false,
      showMenusWithInstalledEntries = false
    )

object EntryFilterPreferences:
  val Default: EntryFilterPreferences =
    EntryFilterPreferences(
      filterBySelectedMenu = true,
      showRelatedFlora = false,
      showOverridden = false,
      showBlocked = false,
      showNotInstalled = false,
      showManagedOnly = false,
      showNeedsLocationReviewOnly = false
    )

  def defaultForEntryScope(filterBySelectedMenu: Boolean): EntryFilterPreferences =
    Default.copy(
      filterBySelectedMenu = filterBySelectedMenu,
      showNeedsLocationReviewOnly = !filterBySelectedMenu
    )

  def Clear(filterBySelectedMenu: Boolean): EntryFilterPreferences =
    EntryFilterPreferences(
      filterBySelectedMenu = filterBySelectedMenu,
      showRelatedFlora = true,
      showOverridden = true,
      showBlocked = true,
      showNotInstalled = true,
      showManagedOnly = false,
      showNeedsLocationReviewOnly = false
    )

  val PatchSourceContents: EntryFilterPreferences =
    EntryFilterPreferences(
      filterBySelectedMenu = false,
      showRelatedFlora = true,
      showOverridden = true,
      showBlocked = true,
      showNotInstalled = true,
      showManagedOnly = false,
      showNeedsLocationReviewOnly = false
    )

  val EntryReveal: EntryFilterPreferences =
    PatchSourceContents

object EntryScopeContextPreferences:
  val ThisMenuDefault: EntryScopeContextPreferences =
    EntryScopeContextPreferences(
      searchText = "",
      filters = EntryFilterPreferences.defaultForEntryScope(filterBySelectedMenu = true)
    )

  val AllEntriesDefault: EntryScopeContextPreferences =
    EntryScopeContextPreferences(
      searchText = "",
      filters = EntryFilterPreferences.defaultForEntryScope(filterBySelectedMenu = false)
    )

object IconBuilderPreferences:
  val DefaultMenuButtonOverlayLabel = "Tab 01 Overlay"

  val Default: IconBuilderPreferences =
    IconBuilderPreferences(menuButtonOverlayLabel = Some(DefaultMenuButtonOverlayLabel))

object UiPreferences:
  val Default: UiPreferences =
    UiPreferences()

  def defaultPreservingHelpTopics(current: UiPreferences): UiPreferences =
    Default.copy(dismissedHelpTopics = current.dismissedHelpTopics)

  def resetHelpTopics(current: UiPreferences): UiPreferences =
    current.copy(dismissedHelpTopics = Set.empty)

object AppConfig:
  private lazy val DiscoveredDefaults: DiscoveredSettingsPaths =
    SettingsPathDiscovery.discoverDefaults()

  private val DefaultUiLanguage: UiLanguage =
    UiLanguage.systemDefault

  val OutputFolderName = "zz_sc4-menu-builder"

  val DefaultPluginsFolder: Path =
    DiscoveredDefaults.pluginsFolder
      .getOrElse(Path.of(System.getProperty("user.home", "."), "Documents", "SimCity 4", "Plugins"))

  val DefaultGameDataFolder: Path =
    DiscoveredDefaults.gameDataFolder
      .getOrElse(Path.of(System.getProperty("user.home", "."), "Games", "SimCity 4 Deluxe Edition"))

  val DefaultLocaleDatFile: Path =
    DiscoveredDefaults.localeDatFile
      .orElse(DiscoveredDefaults.gameDataFolder.map(path => defaultLocaleDatFile(path, DefaultUiLanguage.tag)))
      .getOrElse(defaultLocaleDatFile(DefaultGameDataFolder))

  val DefaultCanonicalTreeSourceFolder: Path =
    DiscoveredDefaults.canonicalTreeSourceFolder
      .getOrElse(Path.of(System.getProperty("user.home", "."), "Documents", "SimCity 4 Modding", "scoty_Submenus_Gen"))

  def defaultOutputFolder(pluginsFolder: Path): Path =
    pluginsFolder.resolve(OutputFolderName)

  def legacyDefaultOutputFolder(pluginsFolder: Path): Path =
    pluginsFolder.resolve("899-submenus").resolve(OutputFolderName)

  def suggestedOutputFolder(pluginsFolder: Path): Path =
    existingOutputFolder(pluginsFolder).getOrElse(defaultOutputFolder(pluginsFolder))

  def isDefaultOutputFolder(outputFolder: Path, pluginsFolder: Path): Boolean =
    val output = outputFolder.toAbsolutePath.normalize()
    output == defaultOutputFolder(pluginsFolder).toAbsolutePath.normalize() ||
      output == legacyDefaultOutputFolder(pluginsFolder).toAbsolutePath.normalize() ||
      existingOutputFolder(pluginsFolder).exists(path => output == path.toAbsolutePath.normalize())

  def existingOutputFolder(pluginsFolder: Path): Option[Path] =
    val direct = defaultOutputFolder(pluginsFolder)
    val legacy = legacyDefaultOutputFolder(pluginsFolder)
    Vector(direct, legacy)
      .find(path => Files.isDirectory(path))
      .orElse(findOutputFolder(pluginsFolder))

  def ensureOutputFolder(path: Path): Either[String, Unit] =
    try
      Files.createDirectories(path)
      Right(())
    catch
      case NonFatal(error) =>
        val message = Option(error.getMessage).filter(_.nonEmpty).getOrElse(error.getClass.getSimpleName)
        Left(s"Could not create output folder $path: $message")

  def defaultLocaleDatFile(gameDataFolder: Path): Path =
    defaultLocaleDatFile(gameDataFolder, UiLanguage.DefaultTag)

  def defaultLocaleDatFile(gameDataFolder: Path, languageTag: String): Path =
    UiLanguage.forTag(languageTag).preferredLocaleDatFile(gameDataFolder)

  def isStandardLocaleDatFile(path: Path, gameDataFolder: Path): Boolean =
    val normalized = path.toAbsolutePath.normalize()
    UiLanguage.Supported.exists(_.localeDatCandidates(gameDataFolder).exists(candidate => candidate.toAbsolutePath.normalize() == normalized))

  def alignedStandardLocaleDatWithUiLanguage(config: AppConfig): AppConfig =
    localeDatForUiLanguageIfStandardMismatch(config)
      .map(locale => config.copy(localeDatFile = Some(locale)))
      .getOrElse(config)

  def localeDatForUiLanguageIfStandardMismatch(config: AppConfig): Option[Path] =
    for
      gameDataFolder <- config.gameDataFolder
      currentLocale <- config.localeDatFile
      if isStandardLocaleDatFile(currentLocale, gameDataFolder)
      currentLanguage <- UiLanguage.forLocaleDatFile(currentLocale)
      targetLanguage = config.uiLanguage
      if currentLanguage.tag != targetLanguage.tag
      targetLocale = targetLanguage.preferredLocaleDatFile(gameDataFolder)
      if Files.isRegularFile(targetLocale)
    yield targetLocale

  val Default: AppConfig = AppConfig(
    pluginsFolder = DefaultPluginsFolder,
    gameDataFolder = Option(DefaultGameDataFolder).filter(java.nio.file.Files.isDirectory(_)),
    localeDatFile = Option(DefaultLocaleDatFile).filter(java.nio.file.Files.isRegularFile(_)),
    outputFolder = suggestedOutputFolder(DefaultPluginsFolder),
    canonicalTreeSourceFolder = Option(DefaultCanonicalTreeSourceFolder).filter(java.nio.file.Files.isDirectory(_)),
    buttonOverlaySourceFolder = DiscoveredDefaults.buttonOverlaySourceFolder,
    uiLanguageTag = DefaultUiLanguage.tag,
    includeDisabledFiles = true,
    disabledSwitchMode = DisabledSwitchMode.SoftUntilSave,
    treeFilters = TreeFilterPreferences.Default,
    entryFilters = EntryFilterPreferences.Default,
    iconBuilder = IconBuilderPreferences.Default,
    ui = UiPreferences.Default
  )

  private def findOutputFolder(pluginsFolder: Path): Option[Path] =
    if !Files.isDirectory(pluginsFolder) then None
    else
      try
        val matcher = new BiPredicate[Path, BasicFileAttributes]:
          override def test(path: Path, attrs: BasicFileAttributes): Boolean =
            attrs.isDirectory && Option(path.getFileName).exists(_.toString.equalsIgnoreCase(OutputFolderName))
        val stream = Files.find(pluginsFolder, 4, matcher)
        try stream.iterator().asScala.toVector.sortBy(_.toString).headOption
        finally stream.close()
      catch case NonFatal(_) => None

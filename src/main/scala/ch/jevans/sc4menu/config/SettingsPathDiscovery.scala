package ch.jevans.sc4menu.config

import java.nio.file.{Files, Path}
import java.nio.file.attribute.BasicFileAttributes
import java.util.Locale
import java.util.function.BiPredicate
import ch.jevans.sc4menu.i18n.UiLanguage
import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal

final case class DiscoveredSettingsPaths(
    pluginsFolder: Option[Path] = None,
    gameDataFolder: Option[Path] = None,
    localeDatFile: Option[Path] = None,
    canonicalTreeSourceFolder: Option[Path] = None,
    buttonOverlaySourceFolder: Option[Path] = None,
    diagnostics: Vector[String] = Vector.empty
):
  def withOutputDefaults(current: AppConfig): AppConfig =
    val plugins = pluginsFolder.getOrElse(current.pluginsFolder)
    val language = current.uiLanguage
    current.copy(
      pluginsFolder = plugins,
      gameDataFolder = gameDataFolder.orElse(current.gameDataFolder),
      localeDatFile = localeDatFile.orElse(gameDataFolder.map(path => AppConfig.defaultLocaleDatFile(path, language.tag))).orElse(current.localeDatFile),
      outputFolder =
        if AppConfig.isDefaultOutputFolder(current.outputFolder, current.pluginsFolder) then AppConfig.suggestedOutputFolder(plugins)
        else current.outputFolder,
      canonicalTreeSourceFolder = canonicalTreeSourceFolder.orElse(current.canonicalTreeSourceFolder),
      buttonOverlaySourceFolder = buttonOverlaySourceFolder.orElse(current.buttonOverlaySourceFolder),
      uiLanguageTag = language.tag
    )

object SettingsPathDiscovery:
  private val MaxSearchDepth = 9

  def discoverDefaults(): DiscoveredSettingsPaths =
    discoverKnownCandidates(defaultRoots())

  def discoverFromRoot(root: Path): DiscoveredSettingsPaths =
    val known = discoverKnownCandidates(Vector(root))
    if completeEnough(known) then known
    else merge(known, scanRoot(root))

  def defaultRoots(): Vector[Path] =
    val roots = Vector.newBuilder[Path]
    Option(System.getProperty("user.home")).filter(_.nonEmpty).foreach(value => roots += Path.of(value))
    val volumes = Path.of("/Volumes")
    if Files.isDirectory(volumes) then
      listDirectory(volumes).foreach(roots += _)
    FileSystemRoots.foreach(roots += _)
    roots.result().distinctBy(normalizedString).filter(Files.exists(_))

  def discoverKnownCandidates(roots: Vector[Path]): DiscoveredSettingsPaths =
    val candidates = roots.flatMap(knownCandidatesForRoot)
    val gameData = candidates.collectFirst { case Candidate.GameData(path) if isGameDataFolder(path) => path }
    val preferredLocale = gameData.flatMap(preferredLocaleDatFor)
    val locale =
      preferredLocale
        .orElse(candidates.collectFirst { case Candidate.LocaleDat(path) if Files.isRegularFile(path) => path })
        .orElse(gameData.flatMap(fallbackLocaleDatFor))
    val discovered = DiscoveredSettingsPaths(
      pluginsFolder = candidates.collectFirst { case Candidate.Plugins(path) if isPluginsFolder(path) => path },
      gameDataFolder = gameData,
      localeDatFile = locale,
      canonicalTreeSourceFolder = candidates.iterator.collect { case Candidate.CanonicalTree(path) => canonicalTreeSourceFor(path) }.flatten.nextOption(),
      buttonOverlaySourceFolder = candidates.iterator.collect { case Candidate.Overlay(path) => buttonOverlaySourceFor(path) }.flatten.nextOption()
    )
    discovered.copy(
      buttonOverlaySourceFolder = discovered.buttonOverlaySourceFolder.orElse(
        discovered.canonicalTreeSourceFolder.flatMap(buttonOverlaySourceFromCanonical)
      )
    )

  private def scanRoot(root: Path): DiscoveredSettingsPaths =
    if !Files.isDirectory(root) then
      DiscoveredSettingsPaths(diagnostics = Vector(s"Search root is not a folder: $root"))
    else
      val found = FoundBuilder()
      var visited = 0
      try
        val matcher = new BiPredicate[Path, BasicFileAttributes]:
          override def test(path: Path, attrs: BasicFileAttributes): Boolean =
            attrs.isDirectory || attrs.isRegularFile
        val stream = Files.find(
          root,
          MaxSearchDepth,
          matcher
        )
        try
          val iterator = stream.iterator()
          while iterator.hasNext && !found.complete do
            val path = iterator.next()
            visited += 1
            found.visit(path)
        finally stream.close()
        found.result(visited)
      catch
        case NonFatal(error) =>
          val partial = found.result(visited)
          partial.copy(
            diagnostics = partial.diagnostics :+ s"Search stopped at $root: ${message(error)}"
          )

  private def knownCandidatesForRoot(root: Path): Vector[Candidate] =
    val candidates = Vector.newBuilder[Candidate]
    val rootName = root.fileNameString.toLowerCase(Locale.ROOT)

    candidates += Candidate.Plugins(root.resolve("Documents").resolve("SimCity 4").resolve("Plugins"))
    candidates += Candidate.GameData(root.resolve("GOG Galaxy").resolve("Games").resolve("SimCity 4 Deluxe Edition"))
    candidates += Candidate.GameData(root.resolve("Steam").resolve("steamapps").resolve("common").resolve("SimCity 4 Deluxe"))
    candidates += Candidate.GameData(root.resolve("Steam").resolve("steamapps").resolve("common").resolve("SimCity 4 Deluxe Edition"))

    Vector("Program Files (x86)", "Program Files").foreach { programFiles =>
      candidates += Candidate.GameData(root.resolve(programFiles).resolve("GOG Galaxy").resolve("Games").resolve("SimCity 4 Deluxe Edition"))
      candidates += Candidate.GameData(root.resolve(programFiles).resolve("Steam").resolve("steamapps").resolve("common").resolve("SimCity 4 Deluxe"))
      candidates += Candidate.GameData(root.resolve(programFiles).resolve("Steam").resolve("steamapps").resolve("common").resolve("SimCity 4 Deluxe Edition"))
    }

    val users = root.resolve("Users")
    if Files.isDirectory(users) then
      listDirectory(users).foreach { user =>
        candidates += Candidate.Plugins(user.resolve("Documents").resolve("SimCity 4").resolve("Plugins"))
      }

    if rootName.contains("scoty") || rootName.contains("scotty") || rootName.contains("submenus") then
      candidates += Candidate.CanonicalTree(root)
      candidates += Candidate.CanonicalTree(root.resolve("scoty_Submenus_Gen"))
      candidates += Candidate.Overlay(root)
      candidates += Candidate.Overlay(root.resolve("Scoty_Submenus_Mask"))

    Vector(
      root.resolve("Scoty_SubMenus_Collection_3"),
      root.resolve("899-submenus").resolve("Scoty_SubMenus_Collection_3"),
      root.resolve("Mods").resolve("899-submenus").resolve("Scoty_SubMenus_Collection_3")
    ).foreach { collection =>
      candidates += Candidate.CanonicalTree(collection)
      candidates += Candidate.Overlay(collection)
    }

    val commonCanonicalCollection =
      root.resolve("SimCity 4 Modding")
        .resolve("Mods")
        .resolve("899-submenus")
        .resolve("Scoty_SubMenus_Collection_3")
    candidates += Candidate.CanonicalTree(commonCanonicalCollection.resolve("scoty_Submenus_Gen"))
    candidates += Candidate.Overlay(commonCanonicalCollection)

    candidates.result()

  private def isPluginsFolder(path: Path): Boolean =
    Files.isDirectory(path) && path.fileNameEquals("Plugins")

  private def isGameDataFolder(path: Path): Boolean =
    Files.isDirectory(path) &&
      (1 to 5).forall(index => Files.isRegularFile(path.resolve(s"SimCity_$index.dat")))

  private def preferredLocaleDatFor(gameDataFolder: Path): Option[Path] =
    localeDatFor(gameDataFolder, UiLanguage.systemDefault)
      .orElse(localeDatFor(gameDataFolder, UiLanguage.default))

  private def fallbackLocaleDatFor(gameDataFolder: Path): Option[Path] =
    preferredLocaleDatFor(gameDataFolder)
      .orElse(UiLanguage.discoverFromGameDataFolder(gameDataFolder).flatMap(language => localeDatFor(gameDataFolder, language)).headOption)

  private def localeDatFor(gameDataFolder: Path, language: UiLanguage): Option[Path] =
    Some(language.preferredLocaleDatFile(gameDataFolder)).filter(Files.isRegularFile(_))

  private def isCanonicalTreeSource(path: Path): Boolean =
    canonicalTreeSourceFor(path).contains(path)

  def canonicalTreeSourceFor(path: Path): Option[Path] =
    if isCanonicalTreeSourceFolder(path) then Some(path)
    else
      val child = path.resolve("scoty_Submenus_Gen")
      Option.when(isCanonicalTreeSourceFolder(child))(child)

  def buttonOverlaySourceFor(path: Path): Option[Path] =
    maskSourceFolder(path).orElse(canonicalTreeSourceFor(path).flatMap(buttonOverlaySourceFromCanonical))

  private def maskSourceFolder(path: Path): Option[Path] =
    if !Files.isDirectory(path) then None
    else if path.fileNameString.equalsIgnoreCase("Scoty_Submenus_Mask") then Some(path)
    else
      val maskDir = path.resolve("Scoty_Submenus_Mask")
      Option.when(Files.isDirectory(maskDir))(maskDir)

  private def completeEnough(paths: DiscoveredSettingsPaths): Boolean =
    paths.pluginsFolder.nonEmpty &&
      paths.gameDataFolder.nonEmpty &&
      paths.localeDatFile.nonEmpty &&
      paths.canonicalTreeSourceFolder.nonEmpty &&
      paths.buttonOverlaySourceFolder.nonEmpty

  private def merge(first: DiscoveredSettingsPaths, second: DiscoveredSettingsPaths): DiscoveredSettingsPaths =
    DiscoveredSettingsPaths(
      pluginsFolder = first.pluginsFolder.orElse(second.pluginsFolder),
      gameDataFolder = first.gameDataFolder.orElse(second.gameDataFolder),
      localeDatFile = first.localeDatFile.orElse(second.localeDatFile),
      canonicalTreeSourceFolder = first.canonicalTreeSourceFolder.orElse(second.canonicalTreeSourceFolder),
      buttonOverlaySourceFolder = first.buttonOverlaySourceFolder.orElse(second.buttonOverlaySourceFolder),
      diagnostics = first.diagnostics ++ second.diagnostics
    )

  private def listDirectory(path: Path): Vector[Path] =
    try
      val stream = Files.list(path)
      try stream.iterator().asScala.toVector
      finally stream.close()
    catch case NonFatal(_) => Vector.empty

  private def message(error: Throwable): String =
    Option(error.getMessage).filter(_.nonEmpty).getOrElse(error.getClass.getSimpleName)

  private val FileSystemRoots: Vector[Path] =
    java.nio.file.FileSystems.getDefault.getRootDirectories.asScala.toVector

  private def normalizedString(path: Path): String =
    path.toAbsolutePath.normalize().toString

  private enum Candidate:
    case Plugins(path: Path)
    case GameData(path: Path)
    case LocaleDat(path: Path)
    case CanonicalTree(path: Path)
    case Overlay(path: Path)

  private final class FoundBuilder:
    private var plugins: Option[Path] = None
    private var gameData: Option[Path] = None
    private var locale: Option[Path] = None
    private var canonical: Option[Path] = None
    private var overlay: Option[Path] = None

    def complete: Boolean =
      plugins.nonEmpty && gameData.nonEmpty && locale.nonEmpty && canonical.nonEmpty && overlay.nonEmpty

    def visit(path: Path): Unit =
      if plugins.isEmpty && isPluginsFolder(path) then plugins = Some(path)
      if gameData.isEmpty && isGameDataFolder(path) then
        gameData = Some(path)
      if locale.isEmpty && Files.isRegularFile(path) && path.fileNameString.equalsIgnoreCase(UiLanguage.LocaleDatFileName) then
        locale = Some(path)
      if canonical.isEmpty then canonical = canonicalTreeSourceFor(path)
      if overlay.isEmpty then overlay = buttonOverlaySourceFor(path)

    def result(visited: Int): DiscoveredSettingsPaths =
      DiscoveredSettingsPaths(
        pluginsFolder = plugins,
        gameDataFolder = gameData,
        localeDatFile = gameData.flatMap(preferredLocaleDatFor).orElse(locale).orElse(gameData.flatMap(fallbackLocaleDatFor)),
        canonicalTreeSourceFolder = canonical,
        buttonOverlaySourceFolder = overlay.orElse(canonical.flatMap(buttonOverlaySourceFromCanonical)),
        diagnostics = Vector(s"Checked $visited filesystem entries.")
      )

  private def buttonOverlaySourceFromCanonical(canonical: Path): Option[Path] =
    Option(canonical.getParent).flatMap(maskSourceFolder)

  private def isCanonicalTreeSourceFolder(path: Path): Boolean =
    Files.isDirectory(path) && path.fileNameString.equalsIgnoreCase("scoty_Submenus_Gen")

  extension (path: Path)
    private def fileNameString: String =
      Option(path.getFileName).map(_.toString).getOrElse(path.toString)

    private def fileNameEquals(value: String): Boolean =
      fileNameString.equalsIgnoreCase(value)
end SettingsPathDiscovery

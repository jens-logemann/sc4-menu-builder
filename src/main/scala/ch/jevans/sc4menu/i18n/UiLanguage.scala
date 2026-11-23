package ch.jevans.sc4menu.i18n

import java.nio.file.{Files, Path}
import java.util.Locale
import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal

final case class UiLanguage(
    tag: String,
    englishName: String,
    nativeName: String,
    gameLocaleFolders: Vector[String]
):
  lazy val locale: Locale = Locale.forLanguageTag(tag)

  def label: String =
    if nativeName == englishName then englishName else s"$nativeName - $englishName"

  def localeDatCandidates(gameDataFolder: Path): Vector[Path] =
    gameLocaleFolders.map(folder => gameDataFolder.resolve(folder).resolve(UiLanguage.LocaleDatFileName))

  def preferredLocaleDatFile(gameDataFolder: Path): Path =
    localeDatCandidates(gameDataFolder).find(path => Files.isRegularFile(path)).getOrElse(localeDatCandidates(gameDataFolder).head)

  override def toString: String =
    label

object UiLanguage:
  val DefaultTag = "en"
  val LocaleDatFileName = "SimCityLocale.dat"

  val Supported: Vector[UiLanguage] = Vector(
    UiLanguage("en", "English", "English", Vector("English")),
    UiLanguage("de", "German", "Deutsch", Vector("German", "Deutsch")),
    UiLanguage("fr", "French", "Francais", Vector("French", "Francais")),
    UiLanguage("it", "Italian", "Italiano", Vector("Italian")),
    UiLanguage("es", "Spanish", "Espanol", Vector("Spanish", "Espanol")),
    UiLanguage("nl", "Dutch", "Nederlands", Vector("Dutch")),
    UiLanguage("sv", "Swedish", "Svenska", Vector("Swedish")),
    UiLanguage("da", "Danish", "Dansk", Vector("Danish")),
    UiLanguage("fi", "Finnish", "Suomi", Vector("Finnish")),
    UiLanguage("nb", "Norwegian", "Norsk", Vector("Norwegian")),
    UiLanguage("pl", "Polish", "Polski", Vector("Polish")),
    UiLanguage("pt", "Portuguese", "Portugues", Vector("Portuguese")),
    UiLanguage("ja", "Japanese", "Japanese", Vector("Japanese")),
    UiLanguage("ko", "Korean", "Korean", Vector("Korean")),
    UiLanguage("th", "Thai", "Thai", Vector("Thai")),
    UiLanguage("zh-Hans", "Chinese (Simplified)", "Chinese (Simplified)", Vector("Chinese", "Simplified Chinese", "Chinese (Simplified)", "ChineseSimplified")),
    UiLanguage("zh-Hant", "Chinese (Traditional)", "Chinese (Traditional)", Vector("Traditional Chinese", "Chinese (Traditional)", "ChineseTraditional"))
  )

  private val ByTag: Map[String, UiLanguage] =
    Supported.map(language => normalizeTag(language.tag) -> language).toMap

  private val ByGameFolder: Map[String, UiLanguage] =
    Supported
      .flatMap(language => language.gameLocaleFolders.map(folder => normalizeFolder(folder) -> language))
      .toMap

  def default: UiLanguage =
    forTag(DefaultTag)

  def systemDefault: UiLanguage =
    forTag(Locale.getDefault.toLanguageTag)

  def forTag(tag: String): UiLanguage =
    val normalized = normalizeTag(tag)
    ByTag.getOrElse(normalized, languageFallback(normalized).getOrElse(default))

  def isSupportedTag(tag: String): Boolean =
    val normalized = normalizeTag(tag)
    ByTag.contains(normalized) || languageFallback(normalized).nonEmpty

  def forGameLocaleFolder(folderName: String): Option[UiLanguage] =
    ByGameFolder.get(normalizeFolder(folderName))

  def forLocaleDatFile(localeDatFile: Path): Option[UiLanguage] =
    Option(localeDatFile.getFileName)
      .filter(_.toString.equalsIgnoreCase(LocaleDatFileName))
      .flatMap(_ => Option(localeDatFile.getParent))
      .flatMap(parent => Option(parent.getFileName))
      .flatMap(folder => forGameLocaleFolder(folder.toString))

  def discoverFromGameDataFolder(gameDataFolder: Path): Vector[UiLanguage] =
    if !Files.isDirectory(gameDataFolder) then Vector.empty
    else
      try
        val stream = Files.list(gameDataFolder)
        try
          stream.iterator().asScala.toVector
            .filter(path => Files.isRegularFile(path.resolve(LocaleDatFileName)))
            .flatMap(path => Option(path.getFileName).flatMap(name => forGameLocaleFolder(name.toString)))
            .distinct
            .sortBy(language => Supported.indexWhere(_.tag == language.tag))
        finally stream.close()
      catch case NonFatal(_) => Vector.empty

  private def normalizeTag(tag: String): String =
    Locale.forLanguageTag(tag.trim.replace('_', '-')).toLanguageTag

  private def languageFallback(normalizedTag: String): Option[UiLanguage] =
    val locale = Locale.forLanguageTag(normalizedTag)
    locale.getLanguage match
      case "" =>
        None
      case "zh" =>
        val script = locale.getScript
        val country = locale.getCountry
        if script.equalsIgnoreCase("Hant") || Set("TW", "HK", "MO").contains(country) then ByTag.get("zh-Hant")
        else ByTag.get("zh-Hans")
      case language =>
        Supported.find(_.locale.getLanguage == language)

  private def normalizeFolder(folder: String): String =
    folder.toLowerCase(Locale.ROOT).replaceAll("[^a-z0-9]+", "")
end UiLanguage

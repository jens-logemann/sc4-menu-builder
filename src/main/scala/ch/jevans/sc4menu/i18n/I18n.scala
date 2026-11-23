package ch.jevans.sc4menu.i18n

import java.text.MessageFormat
import java.util.{Locale, ResourceBundle}
import java.util.concurrent.atomic.AtomicReference
import scala.util.control.NonFatal

object I18n:
  val BundleBaseName = "ch.jevans.sc4menu.i18n.Messages"

  private val currentLanguage = AtomicReference[UiLanguage](UiLanguage.default)

  def language: UiLanguage =
    currentLanguage.get()

  def languageTag: String =
    language.tag

  def setLanguageTag(tag: String): UiLanguage =
    val resolved = UiLanguage.forTag(tag)
    currentLanguage.set(resolved)
    resolved

  def text(key: String, args: Any*): String =
    textFor(language.locale, key, args*)

  def textFor(locale: Locale, key: String, args: Any*): String =
    val raw =
      try ResourceBundle.getBundle(BundleBaseName, locale).getString(key)
      catch
        case _: java.util.MissingResourceException => s"!$key!"
    if args.isEmpty then raw
    else
      try MessageFormat(raw, locale).format(args.map(_.asInstanceOf[AnyRef]).toArray)
      catch case NonFatal(_) => raw

  def english(key: String, args: Any*): String =
    textFor(Locale.ENGLISH, key, args*)
end I18n

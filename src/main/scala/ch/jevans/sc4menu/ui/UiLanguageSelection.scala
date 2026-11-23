package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.{I18n, UiLanguage}

import java.awt.Component
import javax.swing.{DefaultListCellRenderer, JComboBox, JList}

object UiLanguageSelection:
  def combo(selectedTag: String): JComboBox[UiLanguage] =
    val combo = JComboBox(UiLanguage.Supported.toArray)
    combo.setRenderer(LanguageRenderer)
    combo.setSelectedItem(UiLanguage.forTag(selectedTag))
    UiDialogSupport.setAccessible(
      combo,
      I18n.text("settings.language.label"),
      I18n.text("settings.language.tooltip")
    )
    combo.setToolTipText(HtmlTooltips.simple(I18n.text("settings.language.label"), I18n.text("settings.language.tooltip")))
    combo

  def selectedTag(combo: JComboBox[UiLanguage]): String =
    selectedLanguage(combo).tag

  def selectedLanguage(combo: JComboBox[UiLanguage]): UiLanguage =
    combo.getSelectedItem match
      case language: UiLanguage => language
      case _                    => UiLanguage.default

  private object LanguageRenderer extends DefaultListCellRenderer:
    override def getListCellRendererComponent(
        list: JList[?],
        value: Any,
        index: Int,
        isSelected: Boolean,
        cellHasFocus: Boolean
    ): Component =
      val component = super.getListCellRendererComponent(list, value, index, isSelected, cellHasFocus)
      value match
        case language: UiLanguage => setText(language.label)
        case _                    =>
      component
end UiLanguageSelection

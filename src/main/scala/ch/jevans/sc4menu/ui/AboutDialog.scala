package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.AppInfo
import ch.jevans.sc4menu.config.AppPaths
import ch.jevans.sc4menu.i18n.I18n

import java.awt.{BorderLayout, Dialog, Dimension, Window}
import javax.swing.{BorderFactory, JButton, JDialog, JEditorPane, JPanel, UIManager}
import javax.swing.text.html.HTMLEditorKit

object AboutDialog:
  private val HeaderIconResourceSize = 128
  private val HeaderIconDisplaySize = 56

  def show(owner: Window): Unit =
    val dialog = JDialog(owner, I18n.text("about.title", AppInfo.name), Dialog.ModalityType.APPLICATION_MODAL)
    dialog.setDefaultCloseOperation(javax.swing.WindowConstants.DISPOSE_ON_CLOSE)

    val details = JEditorPane()
    val kit = HTMLEditorKit()
    details.setEditorKit(kit)
    details.setDocument(kit.createDefaultDocument())
    details.putClientProperty(JEditorPane.HONOR_DISPLAY_PROPERTIES, true)
    details.setEditable(false)
    details.setOpaque(true)
    details.setBackground(UIManager.getColor("TextArea.background"))
    details.setForeground(UIManager.getColor("TextArea.foreground"))
    details.setBorder(BorderFactory.createEmptyBorder())
    details.setText(html())
    details.setCaretPosition(0)
    ExternalLinkSupport.install(details, dialog)

    val close = JButton(I18n.text("common.close"))
    close.addActionListener(_ => dialog.dispose())
    UiDialogSupport.setAccessible(close, I18n.text("common.close"), I18n.text("about.close.tooltip"))
    dialog.getRootPane.setDefaultButton(close)
    UiDialogSupport.bindEscape(dialog)(dialog.dispose())

    val buttons = JPanel(java.awt.FlowLayout(java.awt.FlowLayout.RIGHT, 8, 0))
    buttons.setOpaque(false)
    buttons.add(close)

    val content = JPanel(BorderLayout(0, 12))
    content.setBorder(BorderFactory.createEmptyBorder(16, 18, 16, 18))
    content.setOpaque(true)
    content.setBackground(UIManager.getColor("Panel.background"))
    content.add(AutoHideScrollPane(details), BorderLayout.CENTER)
    content.add(buttons, BorderLayout.SOUTH)

    dialog.add(content, BorderLayout.CENTER)
    dialog.setMinimumSize(Dimension(620, 520))
    dialog.setPreferredSize(Dimension(700, 620))
    dialog.pack()
    dialog.setLocationRelativeTo(owner)
    dialog.setVisible(true)

  private[ui] def html(): String =
    val dependencyRows = AppInfo.directDependencies.map(linkedItemRow).mkString
    val referenceRows = AppInfo.sc4References.map(linkedItemRow).mkString
    val header = headerHtml()
    s"""<html><head><style type="text/css">
       |body { font-family: sans-serif; font-size: 12pt; color: ${color("TextArea.foreground", "#eeeaf3")}; margin: 0; }
       |.header { margin: 0 0 12px 0; }
       |.headerIcon { width: ${HeaderIconDisplaySize}px; padding-right: 14px; vertical-align: middle; }
       |.headerText { vertical-align: middle; }
       |.app { font-size: 18pt; font-weight: bold; color: ${color("Component.accentColor", "#b78cff")}; margin-bottom: 2px; }
       |.version { color: ${color("Label.disabledForeground", "#aaa3b3")}; font-size: 11pt; }
       |.summary { margin: 0 0 12px 0; color: ${color("TextArea.foreground", "#eeeaf3")}; }
       |.section { color: ${color("Component.accentColor", "#b78cff")}; font-weight: bold; margin-top: 14px; margin-bottom: 6px; }
       |.label { color: ${color("Label.foreground", "#e3dde8")}; font-weight: bold; white-space: nowrap; }
       |.muted { color: ${color("Label.disabledForeground", "#aaa3b3")}; }
       |.note { color: ${color("Label.disabledForeground", "#aaa3b3")}; font-size: 10pt; }
       |a { color: ${color("Component.linkColor", "#82b7ff")}; text-decoration: none; }
       |table { margin: 0 0 4px 0; }
       |td { vertical-align: top; padding-top: 3px; padding-bottom: 3px; }
       |</style></head><body>
       |$header
       |<p class="summary">${escape(I18n.text("about.summary"))}</p>
       |<div class="section">${escape(I18n.text("about.section.sourceTransparency"))}</div>
       |<p class="summary">${escape(I18n.text("about.sourceTransparency.text"))}</p>
       |<div class="section">${escape(I18n.text("about.section.runtime"))}</div>
       |<table cellpadding="0" cellspacing="0">
       |${factRow(I18n.text("about.runtime.java"), s"${AppInfo.javaRuntimeVersion} (${AppInfo.javaVmName})")}
       |${factRow(I18n.text("about.runtime.os"), AppInfo.osDescription)}
       |${factRow(I18n.text("about.runtime.appFolder"), AppPaths.baseDirectory.toString)}
       |${factRow(I18n.text("about.runtime.settings"), AppPaths.settingsFile.toString)}
       |${factRow(I18n.text("about.runtime.cache"), AppPaths.cacheDirectory.toString)}
       |${factRow(I18n.text("about.runtime.logFile"), AppPaths.logFile.toString)}
       |</table>
       |<div class="section">${escape(I18n.text("about.section.tools"))}</div>
       |<table cellpadding="0" cellspacing="0">$dependencyRows</table>
       |<div class="section">${escape(I18n.text("about.section.references"))}</div>
       |<table cellpadding="0" cellspacing="0">$referenceRows</table>
       |<div class="section">${escape(I18n.text("about.section.safety"))}</div>
       |<p class="summary">${escape(I18n.text("about.safety.text"))}</p>
       |<p class="note">${escape(I18n.text("about.trademark"))}</p>
       |</body></html>""".stripMargin

  private[ui] def headerHtml(): String =
    val appLine = s"""<div class="app">${escape(AppInfo.name)}</div>"""
    val versionLine = s"""<div class="version">${escape(I18n.text("about.version", AppInfo.version))}</div>"""
    AppIcon.resourceUrl(HeaderIconResourceSize) match
      case Some(url) =>
        s"""<table class="header" cellpadding="0" cellspacing="0"><tr>
           |<td class="headerIcon"><img src="${escape(url.toExternalForm)}" width="$HeaderIconDisplaySize" height="$HeaderIconDisplaySize" alt="${escape(AppInfo.name)}"></td>
           |<td class="headerText">$appLine$versionLine</td>
           |</tr></table>""".stripMargin
      case None =>
        s"""$appLine$versionLine"""

  private def linkedItemRow(item: AppInfo.LinkedItem): String =
    val version = item.version.map(value => s""" <span class="muted">${escape(value)}</span>""").getOrElse("")
    s"""<tr><td class="label"><a href="${escape(item.url)}">${escape(item.name)}</a>$version</td><td>&nbsp;&nbsp;</td><td>${escape(item.note)}</td></tr>"""

  private def factRow(label: String, value: String): String =
    s"""<tr><td class="label">${escape(label)}</td><td>&nbsp;&nbsp;</td><td>${escape(value)}</td></tr>"""

  private def color(key: String, fallback: String): String =
    Option(UIManager.getColor(key))
      .map(value => f"#${value.getRed}%02x${value.getGreen}%02x${value.getBlue}%02x")
      .getOrElse(fallback)

  private def escape(value: String): String =
    RichDetailsHtml.escape(value)
end AboutDialog

package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.ConfigPathIssue
import ch.jevans.sc4menu.i18n.I18n

import java.awt.{Color, Dimension}
import javax.swing.{BorderFactory, JComponent, JEditorPane, JScrollPane, UIManager}
import javax.swing.text.html.HTMLEditorKit

object SettingsPathIssuePanel:
  private val PreferredWidth = 820
  private val MaxIntroHeight = 210
  private val MaxMessageHeight = 260

  def firstLaunchIntro(): JComponent =
    htmlComponent(firstLaunchHtml(), maxHeight = 90)

  private[ui] def firstLaunchHtml(): String =
    s"""
       |<html>
       |<body>
       |<div class="title">${escape(I18n.text("setup.firstLaunch.title"))}</div>
       |<p>${escape(I18n.text("setup.firstLaunch.text"))}</p>
       |</body>
       |</html>
       |""".stripMargin

  def missingPathsIntro(issues: Vector[ConfigPathIssue]): JComponent =
    htmlComponent(missingPathsHtml(issues), maxHeight = MaxIntroHeight)

  def missingPathsMessage(issues: Vector[ConfigPathIssue]): JComponent =
    htmlComponent(missingPathsHtml(issues), maxHeight = MaxMessageHeight)

  private[ui] def missingPathsHtml(issues: Vector[ConfigPathIssue]): String =
    val items =
      issues
        .map { issue =>
          s"""<li><b>${escape(issue.label)}</b><br><span class="path">${wrapPath(issue.path.toString)}</span><br><span class="hint">${escape(issue.expected)}</span></li>"""
        }
        .mkString
    s"""
       |<html>
       |<body>
       |<div class="title">${escape(I18n.text("setup.missingPaths.title"))}</div>
       |<p>${escape(I18n.text("setup.missingPaths.text"))}</p>
       |<ul>$items</ul>
       |</body>
       |</html>
       |""".stripMargin

  private def htmlComponent(html: String, maxHeight: Int): JComponent =
    val pane = styledEditorPane(html)
    pane.putClientProperty(JEditorPane.HONOR_DISPLAY_PROPERTIES, true)
    pane.setEditable(false)
    pane.setFocusable(false)
    pane.setOpaque(false)
    pane.setBorder(BorderFactory.createEmptyBorder())
    pane.setSize(Dimension(PreferredWidth, Short.MaxValue.toInt))
    val preferred = pane.getPreferredSize
    val height = math.min(math.max(preferred.height, 54), maxHeight)
    pane.setPreferredSize(Dimension(PreferredWidth, height))
    if preferred.height <= maxHeight then pane
    else
      val scroll = JScrollPane(pane)
      scroll.setBorder(BorderFactory.createEmptyBorder())
      scroll.setViewportBorder(BorderFactory.createEmptyBorder())
      scroll.setOpaque(false)
      scroll.getViewport.setOpaque(false)
      scroll.getVerticalScrollBar.setUnitIncrement(16)
      scroll.setPreferredSize(Dimension(PreferredWidth, maxHeight))
      scroll

  private def styledEditorPane(html: String): JEditorPane =
    val kit = HTMLEditorKit()
    val pane = JEditorPane()
    pane.setEditorKit(kit)
    applyStyles(kit)
    pane.setDocument(kit.createDefaultDocument())
    pane.setText(html)
    pane.setCaretPosition(0)
    pane

  private def applyStyles(kit: HTMLEditorKit): Unit =
    val text = color("Label.foreground", Color(0xDDDDDD))
    val muted = color("Label.disabledForeground", Color(0x9A96A3))
    val accent = color("Component.accentColor", Color(0xB78CFF))
    val codeBackground = color("TextField.background", Color(0x211D2A))
    val styles = kit.getStyleSheet
    styles.addRule(s"body { font-family: sans-serif; font-size: 13pt; color: $text; margin: 0; }")
    styles.addRule(s".title { font-size: 15pt; font-weight: bold; color: $accent; margin-bottom: 6px; }")
    styles.addRule("p { margin: 0 0 10px 0; }")
    styles.addRule("ul { margin: 6px 0 0 18px; padding: 0; }")
    styles.addRule("li { margin: 0 0 10px 0; }")
    styles.addRule(s".path { font-family: monospace; background-color: $codeBackground; }")
    styles.addRule(s".hint { color: $muted; }")

  private def color(key: String, fallback: Color): String =
    val value = Option(UIManager.getColor(key)).getOrElse(fallback)
    f"#${value.getRed}%02x${value.getGreen}%02x${value.getBlue}%02x"

  private def wrapPath(path: String): String =
    escape(path).replace("/", "/&#8203;")

  private def escape(value: String): String =
    value
      .replace("&", "&amp;")
      .replace("<", "&lt;")
      .replace(">", "&gt;")
      .replace("\"", "&quot;")
      .replace("'", "&#39;")

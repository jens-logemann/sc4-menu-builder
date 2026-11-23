package ch.jevans.sc4menu.ui

import java.awt.Color
import javax.swing.UIManager

object HelpHtml:
  def render(topic: HelpTopic): String =
    s"""<html><head><style type="text/css">
       |body { font-family: sans-serif; font-size: 12pt; color: ${color("TextArea.foreground", Color(0xEEEAF3))}; margin: 14px 16px; }
       |.title { font-size: 17pt; font-weight: bold; color: ${color("Component.accentColor", Color(0xB78CFF))}; margin-bottom: 10px; }
       |h2 { font-size: 13pt; font-weight: bold; color: ${color("Label.foreground", Color(0xE3DDE8))}; margin-top: 14px; margin-bottom: 5px; }
       |p { margin-top: 0; margin-bottom: 9px; }
       |ul { margin-top: 4px; margin-bottom: 10px; margin-left: 18px; padding-left: 10px; }
       |li { margin-bottom: 5px; }
       |.note { color: ${color("Label.disabledForeground", Color(0xA7A0AD))}; }
       |.term { color: ${color("Component.linkColor", Color(0x82B7FF))}; font-weight: bold; }
       |a { color: ${color("Component.linkColor", Color(0x82B7FF))}; text-decoration: none; }
       |</style></head><body><div class="title">${RichDetailsHtml.escape(topic.title)}</div>${topic.body}</body></html>""".stripMargin

  private def color(key: String, fallback: Color): String =
    val value = Option(UIManager.getColor(key)).getOrElse(fallback)
    f"#${value.getRed}%02x${value.getGreen}%02x${value.getBlue}%02x"

package ch.jevans.sc4menu.ui

import java.awt.{Color, Cursor, Point}
import java.net.URI
import java.nio.file.Path
import javax.swing.{BorderFactory, JEditorPane, SwingUtilities, UIManager, JViewport}
import javax.swing.event.HyperlinkEvent
import javax.swing.text.html.HTMLEditorKit
import scala.util.control.NonFatal

final case class RichDetailsDocument(blocks: Vector[RichDetailsBlock]):
  def plainText: String =
    blocks
      .map {
        case RichDetailsBlock.Title(text)                 => text
        case RichDetailsBlock.Heading(text)               => text
        case RichDetailsBlock.Paragraph(text)             => text
        case RichDetailsBlock.Fact(label, value, _)       => s"$label: $value"
        case RichDetailsBlock.Bullet(value, _, level)     => s"${"  " * level}- $value"
        case RichDetailsBlock.Blank                       => ""
      }
      .mkString(System.lineSeparator())

private enum RichDetailsBlock:
  case Title(text: String)
  case Heading(text: String)
  case Paragraph(text: String)
  case Fact(label: String, value: String, revealPath: Option[Path])
  case Bullet(value: String, revealPath: Option[Path], level: Int)
  case Blank

object RichDetailsDocument:
  def empty: RichDetailsDocument =
    fromText("")

  def fromText(text: String, resolveFileTarget: String => Option[Path] = _ => None): RichDetailsDocument =
    val normalized = text.replace("\r\n", "\n").replace('\r', '\n')
    val lines = normalized.split("\n", -1).toVector
    RichDetailsDocument(lines.zipWithIndex.map { case (line, index) =>
      blockForLine(line, index, resolveFileTarget)
    })

  private def blockForLine(
      line: String,
      index: Int,
      resolveFileTarget: String => Option[Path]
  ): RichDetailsBlock =
    val trimmed = line.trim
    if trimmed.isEmpty then RichDetailsBlock.Blank
    else if index == 0 then RichDetailsBlock.Title(trimmed)
    else if trimmed.startsWith("- ") then
      val value = trimmed.drop(2).trim
      RichDetailsBlock.Bullet(value, fileTarget(value, resolveFileTarget), bulletLevel(line))
    else
      splitFact(trimmed) match
        case Some((label, value)) =>
          RichDetailsBlock.Fact(label, value, fileTarget(value, resolveFileTarget))
        case None =>
          RichDetailsBlock.Heading(trimmed)

  private def splitFact(line: String): Option[(String, String)] =
    val separator = line.indexOf(": ")
    Option.when(separator > 0) {
      line.take(separator).trim -> line.drop(separator + 2).trim
    }

  private def fileTarget(value: String, resolveFileTarget: String => Option[Path]): Option[Path] =
    Option.when(looksLikeFilePath(value))(resolveFileTarget(value)).flatten

  private def bulletLevel(line: String): Int =
    val width =
      line.takeWhile(ch => ch == ' ' || ch == '\t').map {
        case '\t' => 2
        case _    => 1
      }.sum
    (width / 2).max(0)

  private val KnownPathExtensions =
    Vector(".dat", ".sc4lot", ".sc4desc", ".sc4model", ".png", ".jpg", ".jpeg", ".bmp", ".disabled")

  private[ui] def looksLikeFilePath(value: String): Boolean =
    val trimmed = value.trim
    val lower = trimmed.toLowerCase(java.util.Locale.ROOT)
    lower.nonEmpty &&
      (isAbsolutePath(trimmed) || KnownPathExtensions.exists(lower.endsWith))

  private def isAbsolutePath(value: String): Boolean =
    value.startsWith("/") ||
      value.startsWith("\\\\") ||
      value.startsWith("~/") ||
      value.matches("^[A-Za-z]:[\\\\/].+")

object RichDetailsHtml:
  def render(document: RichDetailsDocument): String =
    val body = renderBlocks(document.blocks)
    s"""<html><head><style type="text/css">
       |body { font-family: sans-serif; font-size: 12pt; color: ${color("TextArea.foreground", Color(0xEEEAF3))}; margin: 8px; }
       |.title { font-size: 13pt; font-weight: bold; color: ${color("Component.accentColor", Color(0xB78CFF))}; margin-bottom: 8px; }
       |.heading { color: ${color("Label.foreground", Color(0xE3DDE8))}; font-weight: bold; margin-top: 8px; margin-bottom: 3px; }
       |.muted { color: ${color("Label.disabledForeground", Color(0xA7A0AD))}; }
       |.label { color: ${color("Label.foreground", Color(0xE3DDE8))}; font-weight: bold; white-space: nowrap; }
       |.value { color: ${color("TextArea.foreground", Color(0xEEEAF3))}; }
       |a { color: ${color("Component.linkColor", Color(0x82B7FF))}; text-decoration: none; }
       |table { margin: 0; padding: 0; }
       |td { vertical-align: top; padding-top: 2px; padding-bottom: 2px; }
       |</style></head><body>$body</body></html>""".stripMargin

  private def renderBlocks(blocks: Vector[RichDetailsBlock]): String =
    val builder = StringBuilder()
    var index = 0
    while index < blocks.size do
      blocks(index) match
        case fact: RichDetailsBlock.Fact =>
          val facts = Vector.newBuilder[RichDetailsBlock.Fact]
          var cursor = index
          while cursor < blocks.size && blocks(cursor).isInstanceOf[RichDetailsBlock.Fact] do
            facts += blocks(cursor).asInstanceOf[RichDetailsBlock.Fact]
            cursor += 1
          builder.append(renderFacts(facts.result()))
          index = cursor
        case block =>
          builder.append(renderBlock(block))
          index += 1
    builder.toString

  private def renderBlock(block: RichDetailsBlock): String =
    block match
      case RichDetailsBlock.Title(text) =>
        s"""<div class="title">${escape(text)}</div>"""
      case RichDetailsBlock.Heading(text) =>
        s"""<div class="heading">${escape(text)}</div>"""
      case RichDetailsBlock.Paragraph(text) =>
        s"""<p>${escape(text)}</p>"""
      case RichDetailsBlock.Fact(label, value, revealPath) =>
        renderFacts(Vector(RichDetailsBlock.Fact(label, value, revealPath)))
      case RichDetailsBlock.Bullet(value, revealPath, level) =>
        val margin = (level.max(0) * 18).min(72)
        s"""<table cellpadding="0" cellspacing="0" style="margin-left: ${margin}px;"><tr><td class="muted">-</td><td>&nbsp;</td><td class="value">${renderValue(value, revealPath)}</td></tr></table>"""
      case RichDetailsBlock.Blank =>
        """<div style="height: 8px;"></div>"""

  private def renderFacts(facts: Vector[RichDetailsBlock.Fact]): String =
    val rows =
      facts.map { case RichDetailsBlock.Fact(label, value, revealPath) =>
        s"""<tr><td class="label">${escape(label)}</td><td>&nbsp;&nbsp;</td><td class="value">${renderValue(value, revealPath)}</td></tr>"""
      }.mkString
    s"""<table cellpadding="0" cellspacing="0">$rows</table>"""

  private def renderValue(value: String, revealPath: Option[Path]): String =
    val rendered = wrapPath(escape(value))
    revealPath match
      case Some(path) => s"""<a href="${escape(path.toUri.toASCIIString)}">$rendered</a>"""
      case None       => rendered

  private def wrapPath(value: String): String =
    value.replace("/", "/&#8203;").replace("\\", "\\&#8203;")

  private[ui] def escape(value: String): String =
    value
      .replace("&", "&amp;")
      .replace("<", "&lt;")
      .replace(">", "&gt;")
      .replace("\"", "&quot;")
      .replace("'", "&#39;")

  private def color(key: String, fallback: Color): String =
    val value = Option(UIManager.getColor(key)).getOrElse(fallback)
    f"#${value.getRed}%02x${value.getGreen}%02x${value.getBlue}%02x"

final class RichDetailsPane(
    openFileReference: Path => Unit = _ => (),
    resolveFileTarget: String => Option[Path] = _ => None
) extends JEditorPane:
  private val kit = HTMLEditorKit()
  private val defaultCursor = getCursor

  setEditorKit(kit)
  setDocument(kit.createDefaultDocument())
  putClientProperty(JEditorPane.HONOR_DISPLAY_PROPERTIES, true)
  setEditable(false)
  setOpaque(true)
  setBorder(BorderFactory.createEmptyBorder())
  setBackground(UIManager.getColor("TextArea.background"))
  setForeground(UIManager.getColor("TextArea.foreground"))
  addHyperlinkListener(event =>
    event.getEventType match
      case HyperlinkEvent.EventType.ACTIVATED =>
        filePath(event).foreach(openFileReference)
      case HyperlinkEvent.EventType.ENTERED =>
        setCursor(Cursor.getPredefinedCursor(Cursor.HAND_CURSOR))
      case HyperlinkEvent.EventType.EXITED =>
        setCursor(defaultCursor)
  )
  setDetails(RichDetailsDocument.empty)

  def setPlainText(text: String): Unit =
    setDetails(RichDetailsDocument.fromText(text, resolveFileTarget))

  def setDetails(document: RichDetailsDocument): Unit =
    val previousViewportPosition = enclosingViewport.map(viewport => viewport -> viewport.getViewPosition)
    setText(RichDetailsHtml.render(document))
    previousViewportPosition match
      case Some((viewport, position)) =>
        restoreViewportPosition(viewport, position)
      case None =>
        setCaretPosition(0)

  private def enclosingViewport: Option[JViewport] =
    getParent match
      case viewport: JViewport => Some(viewport)
      case _ =>
        Option(SwingUtilities.getAncestorOfClass(classOf[JViewport], this)).map(_.asInstanceOf[JViewport])

  private def restoreViewportPosition(viewport: JViewport, position: Point): Unit =
    SwingUtilities.invokeLater(() =>
      val viewSize = viewport.getViewSize
      val extent = viewport.getExtentSize
      val x = position.x.max(0).min((viewSize.width - extent.width).max(0))
      val y = position.y.max(0).min((viewSize.height - extent.height).max(0))
      viewport.setViewPosition(Point(x, y))
    )

  private def filePath(event: HyperlinkEvent): Option[Path] =
    val uri =
      Option(event.getURL)
        .map(_.toURI)
        .orElse(parseUri(event.getDescription))
    uri.filter(_.getScheme == "file").flatMap { value =>
      try Some(Path.of(value))
      catch case NonFatal(_) => None
    }

  private def parseUri(value: String): Option[URI] =
    try Option(value).map(URI.create)
    catch case _: IllegalArgumentException => None
end RichDetailsPane

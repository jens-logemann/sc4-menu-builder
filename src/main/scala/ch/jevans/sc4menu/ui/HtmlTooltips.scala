package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n

object HtmlTooltips:
  private val MaxTextLength = 420

  def simple(title: String, paragraphs: String*): String =
    rich(title = title, paragraphs = paragraphs.toVector)

  def bulletList(title: String, items: Vector[String]): String =
    val cleanItems = items.map(_.trim).filter(_.nonEmpty)
    val parts =
      Vector(titleBlock(title)) ++
        Option.when(cleanItems.nonEmpty)(bulletListBlock(cleanItems)).toVector
    html(parts.mkString)

  def rich(
      title: String,
      paragraphs: Vector[String] = Vector.empty,
      facts: Vector[(String, String)] = Vector.empty,
      description: Option[String] = None,
      notes: Vector[String] = Vector.empty,
      labeledLists: Vector[(String, Vector[String])] = Vector.empty
  ): String =
    val noteParts = notes.filter(_.trim.nonEmpty)
    val listParts = labeledLists.flatMap { case (label, items) => labeledListBlock(label, items) }
    val parts =
      Vector(titleBlock(title)) ++
        paragraphs.filter(_.trim.nonEmpty).map(paragraphBlock) ++
        description.filter(_.trim.nonEmpty).map(value => labeledParagraph(I18n.text("tooltip.description"), value)).toVector ++
        Option.when(facts.exists(_._2.trim.nonEmpty))(factsTable(facts.filter(_._2.trim.nonEmpty))).toVector ++
        listParts ++
        Option.when(noteParts.nonEmpty)(notesBlock(noteParts)).toVector
    html(parts.mkString)

  def text(value: String): String =
    html(paragraphBlock(value))

  def escape(value: String): String =
    value
      .replace("&", "&amp;")
      .replace("<", "&lt;")
      .replace(">", "&gt;")
      .replace("\"", "&quot;")

  def compact(value: String): String =
    val normalized = value.replaceAll("\\s+", " ").trim
    if normalized.length <= MaxTextLength then normalized
    else normalized.take(MaxTextLength - 1).trim + "..."

  def plainText(value: String): String =
    val withoutStyle = value.replaceAll("(?is)<style[^>]*>.*?</style>", " ")
    val withoutTags = withoutStyle.replaceAll("(?is)<[^>]+>", " ")
    withoutTags
      .replace("&nbsp;", " ")
      .replace("&quot;", "\"")
      .replace("&lt;", "<")
      .replace("&gt;", ">")
      .replace("&amp;", "&")
      .replaceAll("\\s+", " ")
      .trim

  private def html(body: String): String =
    s"""<html><head><style type="text/css">
       |body { font-family: sans-serif; font-size: 11pt; color: #eeeaf3; }
       |.title { color: #c69dff; font-weight: bold; margin-bottom: 5px; }
       |.muted { color: #aaa3b3; }
       |.label { color: #d8d2df; font-weight: bold; white-space: nowrap; }
       |p { margin-top: 0; margin-bottom: 6px; }
       |ul { margin-top: 2px; margin-bottom: 0; margin-left: 18px; padding-left: 0; }
       |li { margin-bottom: 3px; }
       |table { margin-top: 4px; }
       |td { vertical-align: top; padding-top: 2px; padding-bottom: 2px; }
       |.labeled-list { margin-top: 4px; }
       |</style></head><body><table width="380" cellpadding="0" cellspacing="0"><tr><td>$body</td></tr></table></body></html>""".stripMargin

  private def titleBlock(value: String): String =
    s"""<div class="title">${escape(compact(value))}</div>"""

  private def paragraphBlock(value: String): String =
    s"<p>${escape(compact(value))}</p>"

  private def labeledParagraph(label: String, value: String): String =
    s"""<p><span class="label">${escape(label)}:</span> ${escape(compact(value))}</p>"""

  private def noteBlock(value: String): String =
    s"""<p class="muted">${escape(compact(value))}</p>"""

  private def notesBlock(notes: Vector[String]): String =
    "<br>" + notes.map(noteBlock).mkString

  private def bulletListBlock(items: Vector[String]): String =
    val rows =
      items
        .map(value => s"""<li>${escape(compact(value))}</li>""")
        .mkString
    s"""<ul>$rows</ul>"""

  private def labeledListBlock(label: String, items: Vector[String]): Option[String] =
    val cleanItems = items.map(_.trim).filter(_.nonEmpty)
    Option.when(cleanItems.nonEmpty)(
      s"""<div class="labeled-list"><div class="label">${escape(label)}</div>${bulletListBlock(cleanItems)}</div>"""
    )

  private def factValueBlock(value: String): String =
    val lines = value.linesIterator.map(_.trim).filter(_.nonEmpty).toVector
    if lines.size > 1 && lines.forall(_.startsWith("- ")) then
      bulletListBlock(lines.map(_.drop(2).trim).filter(_.nonEmpty))
    else escape(compact(value))

  private def factsTable(facts: Vector[(String, String)]): String =
    val rows =
      facts
        .map { case (label, value) =>
          s"""<tr><td class="label">${escape(label)}</td><td>&nbsp;&nbsp;</td><td>${factValueBlock(value)}</td></tr>"""
        }
        .mkString
    s"""<table cellpadding="0" cellspacing="0">$rows</table>"""

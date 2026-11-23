package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n

object ExportWriteResultDetailsText:
  def tooltip(): String =
    val items =
      I18n
        .text("exportWrite.result.tooltip.items")
        .split("\\|")
        .toVector
        .map(_.trim)
        .filter(_.nonEmpty)
    HtmlTooltips.bulletList(I18n.text("exportWrite.result.tooltip.title"), items)

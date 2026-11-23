package ch.jevans.sc4menu.ui

import java.awt.Font
import java.awt.font.TextAttribute
import java.util

object RowFontStyles:
  def italic(baseFont: Font): Font =
    baseFont.deriveFont(baseFont.getStyle | Font.ITALIC)

  def bold(baseFont: Font): Font =
    baseFont.deriveFont(baseFont.getStyle | Font.BOLD)

  def strikeThrough(baseFont: Font): Font =
    val attributes = util.HashMap(baseFont.getAttributes)
    attributes.put(TextAttribute.STRIKETHROUGH, TextAttribute.STRIKETHROUGH_ON)
    baseFont.deriveFont(attributes)

package ch.jevans.sc4menu.ui

object MenuLabelText:
  private val ButtonIdSuffix = """\s+\(0x[0-9A-Fa-f]+\)$""".r

  def withoutTrailingButtonId(label: String): String =
    ButtonIdSuffix.replaceFirstIn(label, "")
end MenuLabelText

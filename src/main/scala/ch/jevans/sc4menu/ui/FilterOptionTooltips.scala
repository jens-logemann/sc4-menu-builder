package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n

import javax.swing.JComponent

object FilterOptionTooltips:
  def configure(
      component: JComponent,
      title: String,
      description: String,
      enabled: Boolean,
      disabledReason: Option[String] = None
  ): Unit =
    component.setEnabled(enabled)
    component.setToolTipText(html(title, description, if enabled then None else disabledReason))

  def html(title: String, description: String, disabledReason: Option[String] = None): String =
    HtmlTooltips.rich(
      title = title,
      paragraphs = Vector(description),
      notes = disabledReason.map(reason => I18n.text("filter.disabled.reason", reason)).toVector
    )

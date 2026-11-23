package ch.jevans.sc4menu.ui

import javax.swing.{JCheckBox, JLabel, UIManager}

/** Shared visual controls for filter popups; callers own state changes and popup lifecycle. */
object FilterPopupControls:
  def checkBox(
      label: String,
      selected: Boolean,
      tooltip: String,
      enabled: Boolean = true,
      disabledReason: Option[String] = None
  )(onChange: Boolean => Unit): JCheckBox =
    val checkbox = JCheckBox(label)
    checkbox.setOpaque(false)
    checkbox.setForeground(UIManager.getColor("CheckBox.foreground"))
    checkbox.setSelected(selected)
    FilterOptionTooltips.configure(checkbox, label, tooltip, enabled, disabledReason)
    checkbox.addActionListener(_ => onChange(checkbox.isSelected))
    checkbox

  def sectionLabel(text: String): JLabel =
    val label = JLabel(text)
    label.setForeground(UIManager.getColor("Label.foreground"))
    label.setFont(label.getFont.deriveFont(java.awt.Font.BOLD))
    label

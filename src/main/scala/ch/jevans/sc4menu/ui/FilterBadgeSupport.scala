package ch.jevans.sc4menu.ui

object FilterBadgeSupport:
  def selected(values: Boolean*): Int =
    values.count(identity)

  def selectedAvailable(values: (Boolean, Boolean)*): Int =
    values.count { case (isSelected, isAvailable) => isSelected && isAvailable }

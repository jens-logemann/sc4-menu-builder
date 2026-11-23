package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.MenuAssignmentIndex
import ch.jevans.sc4menu.model.TgiKey

object EntryEffectiveItemOrder:
  def apply(targetTgi: TgiKey, sourceItemOrder: Option[Int], assignments: MenuAssignmentIndex): Option[Int] =
    assignments.itemOrderFor(targetTgi).orElse(sourceItemOrder)

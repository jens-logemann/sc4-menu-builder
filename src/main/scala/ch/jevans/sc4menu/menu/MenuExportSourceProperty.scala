package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.model.Sc4SubmenuProperties

object MenuExportSourceProperty:
  def defaultFor(itemKind: PatchedItemKind): Int =
    itemKind match
      case PatchedItemKind.Building => Sc4SubmenuProperties.BuildingSubmenus
      case _                        => Sc4SubmenuProperties.ItemSubmenuParentId

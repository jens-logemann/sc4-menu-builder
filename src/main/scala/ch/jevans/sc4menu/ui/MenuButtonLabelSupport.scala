package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.ManagedGeneratedMenuButton
import ch.jevans.sc4menu.menu.LocatedSubmenuButton
import ch.jevans.sc4menu.model.TgiKey

import java.nio.file.Path

object MenuButtonLabelSupport:
  def labelsForTree(
      topologyButtons: Vector[LocatedSubmenuButton],
      orphanButtons: Vector[LocatedSubmenuButton],
      generatedButtons: Vector[ManagedGeneratedMenuButton],
      generatedRelativePath: Path
  )(labelFor: LocatedSubmenuButton => String): Map[TgiKey, String] =
    buttonsForTree(topologyButtons, orphanButtons, generatedButtons, generatedRelativePath)
      .map(button => button.definition.entryTgi -> labelFor(button))
      .toMap

  def buttonsForTree(
      topologyButtons: Vector[LocatedSubmenuButton],
      orphanButtons: Vector[LocatedSubmenuButton],
      generatedButtons: Vector[ManagedGeneratedMenuButton],
      generatedRelativePath: Path
  ): Vector[LocatedSubmenuButton] =
    (topologyButtons ++ orphanButtons ++ GeneratedMenuButtonUiSupport.locatedButtons(generatedButtons, generatedRelativePath))
      .distinctBy(_.definition.entryTgi)
end MenuButtonLabelSupport

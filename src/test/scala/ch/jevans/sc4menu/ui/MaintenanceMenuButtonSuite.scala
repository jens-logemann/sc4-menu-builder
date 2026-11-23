package ch.jevans.sc4menu.ui

import javax.swing.JMenuItem

class MaintenanceMenuButtonSuite extends munit.FunSuite:
  test("uses an icon-only presentation") {
    val button = MaintenanceMenuButton(actions(canRebuild = true))

    assert(Option(button.getIcon).nonEmpty)
    assert(Option(button.getText).forall(_.isEmpty))
    assertEquals(button.getAccessibleContext.getAccessibleName, "Maintenance")
  }

  test("offers global health and maintenance actions") {
    val button = MaintenanceMenuButton(actions(canRebuild = true))
    val labels = menuItemLabels(button)

    assertEquals(
      labels,
      Vector(
        "Project Health...",
        "Rebuild Managed Output...",
        "Refresh Indexes",
        "Rebuild Caches...",
        "Clean Old Caches...",
        "Reset UI to Defaults...",
        "Reset Tutorial Pages...",
        "Settings...",
        "Reveal Output Folder",
        "Reveal Logs Folder",
        "Help...",
        "About SC4 Menu Builder..."
      )
    )
  }

  test("disables managed output rebuild when health does not allow it") {
    val button = MaintenanceMenuButton(actions(canRebuild = false))
    val rebuild = menuItems(button).find(_.getText == "Rebuild Managed Output...").get

    assert(!rebuild.isEnabled)
  }

  private def menuItemLabels(button: MaintenanceMenuButton): Vector[String] =
    menuItems(button).map(_.getText)

  private def menuItems(button: MaintenanceMenuButton): Vector[JMenuItem] =
    val popup = button.buildPopup()
    (0 until popup.getComponentCount).toVector.collect {
      case index if popup.getComponent(index).isInstanceOf[JMenuItem] =>
        popup.getComponent(index).asInstanceOf[JMenuItem]
    }

  private def actions(canRebuild: Boolean): MaintenanceMenuButton.Actions =
    MaintenanceMenuButton.Actions(
      openProjectHealth = () => (),
      rebuildManagedOutput = () => (),
      rebuildCaches = () => (),
      cleanOldCaches = () => (),
      refreshIndexes = () => (),
      resetUi = () => (),
      resetTutorials = () => (),
      revealOutputFolder = () => (),
      revealLogsFolder = () => (),
      openSettings = () => (),
      showHelp = () => (),
      showAbout = () => (),
      canRebuildManagedOutput = () => canRebuild
    )
end MaintenanceMenuButtonSuite

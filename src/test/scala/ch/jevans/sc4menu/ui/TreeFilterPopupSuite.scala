package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.TreeFilterPreferences
import ch.jevans.sc4menu.i18n.I18n

import java.nio.file.Path
import javax.swing.{JButton, JCheckBox, JLabel, JPanel, JPopupMenu}

class TreeFilterPopupSuite extends munit.FunSuite:
  test("canonical mode shows installed-menu option and disables incompatible filters") {
    SwingDispatch.onEdtAndWait {
      val ordinary = Fixture(TreeFilterPreferences.Reveal)
      assertEquals(ordinary.checks.size, 4)
      assert(!ordinary.checks.exists(_.getText == I18n.text("tree.filter.showMenusWithInstalledEntries")))
      val canonical = Fixture(TreeFilterPreferences.Default.copy(showCanonicalOnly = true))
      assertEquals(canonical.checks.size, 5)
      assert(canonical.check("tree.filter.showCanonicalTree").isSelected)
      assert(canonical.check("tree.filter.showMenusWithInstalledEntries").isEnabled)
      canonical.checks.drop(2).foreach { check =>
        assert(!check.isEnabled)
        assert(check.getToolTipText.contains(I18n.text("tree.filter.disabled.canonicalMode")))
      }
      assertEquals(canonical.content.getInsets, java.awt.Insets(12, 12, 10, 12))
      assert(canonical.content.getComponent(0).asInstanceOf[JLabel].getFont.isBold)
    }
  }

  test("toggle updates current preferences before reopening without losing later changes") {
    SwingDispatch.onEdtAndWait {
      val fixture = Fixture(TreeFilterPreferences.Reveal)
      fixture.preferences = fixture.preferences.copy(showManagedOnly = true, hideNodesWithoutInstalledEntries = true)
      fixture.check("tree.filter.showCanonicalTree").doClick(0)
      assert(fixture.preferences.showCanonicalOnly)
      assert(fixture.preferences.showManagedOnly)
      assert(fixture.preferences.hideNodesWithoutInstalledEntries)
      assertEquals(fixture.events, Vector("update", "reopen"))
    }
  }

  test("patch-source mode disables filter controls and clearing it precedes reopen") {
    SwingDispatch.onEdtAndWait {
      val source = PatchSourceContentFilter(Path.of("menus/source.dat"), Set("0x1234"), "Source")
      val fixture = Fixture(TreeFilterPreferences.Default.copy(showCanonicalOnly = true), Some(source))
      fixture.checks.foreach { check =>
        assert(!check.isEnabled)
        assert(!check.isOpaque)
        assert(check.getToolTipText.contains(I18n.text("tree.filter.disabled.patchSource")))
      }
      val label = fixture.content.getComponents.collectFirst {
        case value: JLabel if value.getText == I18n.text("filter.patchSource.label", source.label) => value
      }.get
      assert(label.getToolTipText.contains(source.relativePath.toString))
      fixture.button("filter.patchSource.clear").doClick(0)
      assertEquals(fixture.events, Vector("clearSource", "reopen"))
      assertEquals(fixture.preferences, TreeFilterPreferences.Default.copy(showCanonicalOnly = true))
    }
  }

  test("reset restores defaults and clear reveals content after clearing patch-source state") {
    SwingDispatch.onEdtAndWait {
      val fixture = Fixture(TreeFilterPreferences.Reveal.copy(showManagedOnly = true))
      fixture.button("common.resetFilters").doClick(0)
      assertEquals(fixture.preferences, TreeFilterPreferences.Default)
      assertEquals(fixture.events, Vector("clearSource", "update", "reopen"))
      fixture.events = Vector.empty
      fixture.button("common.clearFilters").doClick(0)
      assertEquals(fixture.preferences, TreeFilterPreferences.Reveal)
      assertEquals(fixture.events, Vector("clearSource", "update", "reopen"))
    }
  }

  private final class Fixture(initial: TreeFilterPreferences, source: Option[PatchSourceContentFilter] = None):
    var preferences = initial
    var events = Vector.empty[String]
    val popup: JPopupMenu = TreeFilterPopup.create(
      () => preferences,
      source,
      7,
      value => { preferences = value; events :+= "update" },
      () => events :+= "clearSource",
      value => { require(value eq popup); events :+= "reopen" }
    )
    val content = popup.getComponent(0).asInstanceOf[JPanel]
    def checks: Vector[JCheckBox] = content.getComponents.collect { case value: JCheckBox => value }.toVector
    def check(key: String): JCheckBox = checks.find(_.getText == I18n.text(key)).get
    def button(key: String): JButton = content.getComponents.collectFirst {
      case value: JButton if value.getText == I18n.text(key) => value
    }.get

package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.EntryFilterPreferences
import ch.jevans.sc4menu.i18n.I18n

import java.nio.file.Path
import javax.swing.{JButton, JCheckBox, JLabel, JPanel}

class EntryFilterPopupSuite extends munit.FunSuite:
  test("positive-count or selected optional filters stay visible; review is always available") {
    SwingDispatch.onEdtAndWait {
      val empty = Fixture()
      assertEquals(empty.checks.map(_.getText), Vector(I18n.text("entries.filter.needsLocationReview", 0)))
      val counted = Fixture(counts = EntryFilterCounts(1, 2, 3, 4, 5, 6))
      assertEquals(counted.checks.map(_.getText), Vector(
        I18n.text("entries.filter.needsLocationReview", 6),
        I18n.text("entries.filter.showRelatedFlora", 1),
        I18n.text("entries.filter.showOverridden", 2),
        I18n.text("entries.filter.showBlocked", 3),
        I18n.text("entries.filter.showNotInstalled", 4),
        I18n.text("entries.filter.managedChangesOnly", 5)
      ))
      val selected = Fixture(initial = EntryFilterPreferences.Clear(false).copy(
        showRelatedFlora = true, showOverridden = true, showBlocked = true,
        showNotInstalled = true, showManagedOnly = true
      ))
      assertEquals(selected.checks.size, 6)
      assert(selected.checks.tail.forall(_.isSelected))
      assertEquals(counted.content.getInsets, java.awt.Insets(12, 12, 10, 12))
      assert(counted.content.getComponent(0).asInstanceOf[JLabel].getFont.isBold)
      assert(counted.checks.forall(check => !check.isOpaque && check.isEnabled && check.getToolTipText.nonEmpty))
    }
  }

  test("all ordinary toggles preserve live preferences and request ordinary row refresh") {
    SwingDispatch.onEdtAndWait {
      val cases = Vector[(String, EntryFilterPreferences => Boolean)](
        "entries.filter.showRelatedFlora" -> (_.showRelatedFlora),
        "entries.filter.showOverridden" -> (_.showOverridden),
        "entries.filter.showBlocked" -> (_.showBlocked),
        "entries.filter.showNotInstalled" -> (_.showNotInstalled),
        "entries.filter.managedChangesOnly" -> (_.showManagedOnly)
      )
      cases.foreach { (key, selected) =>
        val fixture = Fixture(counts = EntryFilterCounts(1, 1, 1, 1, 1, 0))
        fixture.preferences = fixture.preferences.copy(showNeedsLocationReviewOnly = true, filterBySelectedMenu = true)
        fixture.check(key, 1).doClick(0)
        assert(selected(fixture.preferences))
        assert(fixture.preferences.showNeedsLocationReviewOnly)
        assert(fixture.preferences.filterBySelectedMenu)
        assertEquals(fixture.policies, Vector(EntryFilterPopup.Refresh.Rows))
        assertEquals(fixture.events, Vector("update", "refresh"))
      }
    }
    flush()
  }

  test("review toggle uses scope refresh selecting first and resumes popup after synchronous completion") {
    val fixture = SwingDispatch.onEdtAndWait {
      val value = Fixture()
      value.check("entries.filter.needsLocationReview", 0).doClick(0)
      assert(value.preferences.showNeedsLocationReviewOnly)
      assertEquals(value.policies, Vector(EntryFilterPopup.Refresh.Scope(true)))
      assertEquals(value.events, Vector("update", "refresh"))
      value
    }
    flush()
    assertEquals(fixture.events, Vector("update", "refresh", "reopen"))
  }

  test("reset and clear read restored source scope before mutation and admit only final refresh") {
    for reset <- Vector(true, false) do
      val fixture = SwingDispatch.onEdtAndWait {
        val value = Fixture(initial = EntryFilterPreferences.Clear(true), source = Some(sourceFilter))
        value.savedScope = false
        value.button(if reset then "common.resetFilters" else "common.clearFilters").doClick(0)
        val expected = if reset then EntryFilterPreferences.defaultForEntryScope(false) else EntryFilterPreferences.Clear(false)
        assertEquals(value.preferences, expected)
        assertEquals(value.policies, Vector(EntryFilterPopup.Refresh.Scope(false)))
        assertEquals(value.events, Vector("scope", "clearSource", "update", "refresh"))
        value
      }
      flush()
      assertEquals(fixture.events.last, "reopen")
      assertEquals(fixture.events.count(_ == "reopen"), 1)
  }

  test("reset uses current live scope when source filtering has already been cleared") {
    SwingDispatch.onEdtAndWait {
      val fixture = Fixture(source = Some(sourceFilter))
      fixture.runtimeSource = None
      fixture.preferences = fixture.preferences.copy(filterBySelectedMenu = true)
      fixture.button("common.resetFilters").doClick(0)
      assertEquals(fixture.preferences, EntryFilterPreferences.defaultForEntryScope(true))
    }
    flush()
  }

  test("source-only clear uses admission owner and preserves source display information") {
    val fixture = SwingDispatch.onEdtAndWait {
      val value = Fixture(source = Some(sourceFilter))
      val label = value.content.getComponents.collectFirst {
        case component: JLabel if component.getText == I18n.text("filter.patchSource.label", sourceFilter.label) => component
      }.get
      assert(label.getToolTipText.contains(sourceFilter.relativePath.toString))
      value.button("filter.patchSource.clear").doClick(0)
      assertEquals(value.policies, Vector(EntryFilterPopup.Refresh.ClearSource))
      assertEquals(value.events, Vector("refresh", "clearSource"))
      assertEquals(value.runtimeSource, None)
      value
    }
    flush()
    assertEquals(fixture.events, Vector("refresh", "clearSource", "reopen"))
  }

  private def flush(): Unit = SwingDispatch.onEdtAndWait { () }
  private val sourceFilter = PatchSourceContentFilter(Path.of("menus/source.dat"), Set("0x1234"), "Source")

  private final class Fixture(
      initial: EntryFilterPreferences = EntryFilterPreferences(
        filterBySelectedMenu = false, showRelatedFlora = false, showOverridden = false,
        showBlocked = false, showNotInstalled = false, showManagedOnly = false, showNeedsLocationReviewOnly = false
      ),
      counts: EntryFilterCounts = EntryFilterCounts.Empty,
      source: Option[PatchSourceContentFilter] = None
  ):
    var preferences = initial
    var runtimeSource = source
    var savedScope = false
    var policies = Vector.empty[EntryFilterPopup.Refresh]
    var events = Vector.empty[String]
    val anchor = new JPanel:
      override def isShowing: Boolean = true
    val owner = EntryFilterPopupRefresh(_ => events :+= "reopen")
    private def clearSource(): Unit =
      events :+= "clearSource"
      runtimeSource = None
      owner.rowsReady() // Models source clearing's intermediate synchronous row publication.
    val popup = EntryFilterPopup.create(
      () => preferences,
      source,
      counts,
      () => { events :+= "scope"; if runtimeSource.nonEmpty then savedScope else preferences.filterBySelectedMenu },
      value => { events :+= "update"; preferences = value },
      () => clearSource(),
      (popup, policy) => owner.request(anchor, popup) {
        events :+= "refresh"
        policies :+= policy
        if policy == EntryFilterPopup.Refresh.ClearSource then clearSource()
        owner.rowsReady()
      }
    )
    val content = popup.getComponent(0).asInstanceOf[JPanel]
    def checks: Vector[JCheckBox] = content.getComponents.collect { case value: JCheckBox => value }.toVector
    def check(key: String, count: Int): JCheckBox = checks.find(_.getText == I18n.text(key, count)).get
    def button(key: String): JButton = content.getComponents.collectFirst {
      case value: JButton if value.getText == I18n.text(key) => value
    }.get

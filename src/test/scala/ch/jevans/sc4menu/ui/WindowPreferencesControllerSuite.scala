package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.{UiPreferences, UiWindowBounds, UiWindowPreferences}
import java.awt.{Component, Dimension, Frame, Rectangle}
import java.awt.event.ComponentEvent
import javax.swing.JPanel

class WindowPreferencesControllerSuite extends munit.FunSuite:
  private class Fixture extends WindowPreferencesController.FrameView:
    val panel = JPanel()
    panel.setMinimumSize(Dimension(1100, 680))
    var ui = UiPreferences()
    var state = Frame.NORMAL
    var centered = 0
    var writes = 0
    var displays = Vector(Rectangle(0, 0, 1920, 1080))
    var stateChanged: () => Unit = () => ()
    val owner = WindowPreferencesController(this, () => ui, transform =>
      writes += 1
      ui = transform(ui), () => displays)
    def component: Component = panel
    def extendedState = state
    def setExtendedState(value: Int): Unit = state = value
    def center(): Unit = centered += 1
    def installStateListener(changed: () => Unit): Unit = stateChanged = changed
    def moveEvent(): Unit = panel.dispatchEvent(ComponentEvent(panel, ComponentEvent.COMPONENT_MOVED))
    def resizeEvent(): Unit = panel.dispatchEvent(ComponentEvent(panel, ComponentEvent.COMPONENT_RESIZED))
    def remember(bounds: UiWindowBounds, maximized: Boolean = false): Unit =
      ui = ui.copy(window = UiWindowPreferences(Some(bounds), maximized))
  private def fixture(run: Fixture => Unit): Unit = SwingDispatch.onEdtAndWait(run(new Fixture))
  private val saved = UiWindowBounds(80, 40, 1440, 900)

  test("visible saved bounds restore before maximization without writing preferences") {
    fixture { f =>
      f.remember(saved, true)
      f.state = Frame.ICONIFIED
      f.owner.restoreWindow()
      require(f.panel.getBounds == Rectangle(80, 40, 1440, 900))
      require(f.state == (Frame.ICONIFIED | Frame.MAXIMIZED_BOTH))
      require(f.centered == 0 && f.writes == 0 && !f.owner.isRestoring)
    }
  }
  for invalid <- Vector(None, Some(UiWindowBounds(0, 0, 1099, 680)), Some(UiWindowBounds(0, 0, 1100, 679)),
      Some(UiWindowBounds(3000, 0, 1440, 900))) do
    test(s"missing undersized or offscreen bounds fall back to centered default ($invalid)") {
      fixture { f =>
        f.ui = f.ui.copy(window = UiWindowPreferences(invalid, false))
        f.owner.restoreWindow()
        require(f.panel.getSize == Dimension(1280, 760))
        require(f.centered == 1 && f.writes == 0)
      }
    }
  test("partial screen intersection and absent screen inventory retain usable saved bounds") {
    fixture { f =>
      val partial = UiWindowBounds(-500, -400, 1440, 900)
      f.remember(partial)
      f.owner.restoreWindow()
      require(f.panel.getBounds.x == -500 && f.centered == 0)
      f.displays = Vector.empty
      f.remember(saved.copy(x = 3000))
      f.owner.restoreWindow()
      require(f.panel.getBounds.x == 3000 && f.centered == 0)
    }
  }
  test("normal persistence captures current frame bounds and preserves unrelated preferences") {
    fixture { f =>
      f.ui = f.ui.copy(dismissedHelpTopics = Set("kept"))
      f.panel.setBounds(20, 30, 1300, 800)
      f.owner.persistWindow()
      require(f.ui.window == UiWindowPreferences(Some(UiWindowBounds(20, 30, 1300, 800)), false))
      require(f.ui.dismissedHelpTopics == Set("kept") && f.writes == 1)
    }
  }
  test("maximized persistence reads latest normal bounds while partial maximization captures frame") {
    fixture { f =>
      f.remember(saved)
      f.state = Frame.MAXIMIZED_BOTH
      f.panel.setBounds(0, 0, 1920, 1080)
      f.owner.persistWindow()
      require(f.ui.window == UiWindowPreferences(Some(saved), true))
      val newer = saved.copy(x = 100)
      f.remember(newer)
      f.owner.persistWindow()
      require(f.ui.window.bounds.contains(newer))
      f.state = Frame.MAXIMIZED_HORIZ
      f.owner.persistWindow()
      require(f.ui.window == UiWindowPreferences(Some(UiWindowBounds(0, 0, 1920, 1080)), false))
    }
  }
  test("actual component move resize and state callbacks persist through the shared owner") {
    fixture { f =>
      f.owner.installListeners()
      f.moveEvent()
      f.resizeEvent()
      f.stateChanged()
      require(f.writes == 3)
    }
  }
  test("restoration suppresses actual geometry listeners and ordinary UI writes") {
    fixture { f =>
      f.owner.installListeners()
      f.owner.withRestoration {
        require(f.owner.isRestoring)
        f.moveEvent()
        f.resizeEvent()
        f.stateChanged()
        f.owner.persist(_.copy(selectedMainTab = Some("ignored")))
      }
      require(f.writes == 0 && f.ui.selectedMainTab.isEmpty && !f.owner.isRestoring)
      f.owner.persist(_.copy(selectedMainTab = Some("entries")))
      require(f.writes == 1 && f.ui.selectedMainTab.contains("entries"))
    }
  }
  test("nested throwing restoration retains outer suppression and releases it on exit") {
    fixture { f =>
      f.owner.withRestoration {
        val failed = try f.owner.withRestoration(throw IllegalStateException("restore failed")) catch case _: IllegalStateException => true
        require(failed && f.owner.isRestoring)
        f.owner.persist(identity)
      }
      require(!f.owner.isRestoring && f.writes == 0)
      f.owner.persist(identity)
      require(f.writes == 1)
    }
  }

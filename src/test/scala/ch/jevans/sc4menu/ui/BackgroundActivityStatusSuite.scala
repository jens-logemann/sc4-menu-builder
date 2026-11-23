package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n

import java.util.concurrent.CopyOnWriteArrayList
import javax.swing.{SwingConstants, SwingUtilities}
import scala.jdk.CollectionConverters.*

class BackgroundActivityStatusSuite extends munit.FunSuite:
  test("model keeps keyed active work and recent completion separate") {
    val model = new BackgroundActivityModel(maxRecent = 2)

    val first = model.update("validation", "Validating Plugins")
    assertEquals(first.active.map(_.key), Vector("validation"))
    assertEquals(first.recent, Vector.empty)

    val second = model.update("icons", "Preloading icons")
    assertEquals(second.active.map(_.key), Vector("validation", "icons"))

    val finished = model.finish("validation", Some("Plugins verified"))
    assertEquals(finished.active.map(_.key), Vector("icons"))
    assertEquals(finished.recent.map(_.message), Vector("Plugins verified"))

    val cleared = model.finish("icons", None)
    assertEquals(cleared.active, Vector.empty)
    assertEquals(cleared.recent.map(_.message), Vector("Plugins verified"))
  }

  test("indicator renders a compact localized summary and clears canceled work") {
    val previous = I18n.languageTag
    try
      I18n.setLanguageTag("en")
      val snapshots = CopyOnWriteArrayList[BackgroundActivitySnapshot]()
      val indicator = onEdt(new BackgroundActivityIndicator(recentVisibleMillis = 60, onSnapshotChanged = snapshots.add))

      onEdt {
        indicator.updateActivity("validation", "Validating Plugins")
        assert(indicator.isVisible)
        assertEquals(indicator.getText, "Background: Validating Plugins")
        assert(indicator.isSummaryBusy)
        assert(indicator.getToolTipText.contains("Background Activity"))

        indicator.updateActivity("icons", "Preloading icons")
        assertEquals(indicator.getText, "Background: 2 tasks")
        assert(indicator.isSummaryBusy)

        indicator.finishActivity("validation", Some("Plugins verified"))
        assert(indicator.isVisible)
        assertEquals(indicator.getText, "Background: Preloading icons")
        assert(indicator.isSummaryBusy)

        indicator.finishActivity("icons", None)
        assert(indicator.isVisible)
        assertEquals(indicator.getText, "Background: Plugins verified")
        assert(!indicator.isSummaryBusy)

        indicator.clearActivity("validation")
        assert(!indicator.isVisible)
        assert(!indicator.isSummaryBusy)
      }
      val observed = snapshots.asScala.toVector
      assert(observed.exists(_.active.map(_.key) == Vector("validation", "icons")))
      assertEquals(observed.last, BackgroundActivitySnapshot.Empty)
    finally I18n.setLanguageTag(previous)
  }

  test("indicator keeps capsule padding compact for the status bar") {
    val indicator = onEdt(new BackgroundActivityIndicator())

    onEdt {
      val margin = indicator.getMargin
      assertEquals(margin.top, 0)
      assertEquals(margin.bottom, 0)
      assertEquals(indicator.getVerticalAlignment, SwingConstants.CENTER)
      assert(indicator.getMinimumSize.height <= 22)
    }
  }

  private def onEdt[A](action: => A): A =
    if SwingUtilities.isEventDispatchThread then action
    else
      var result: Either[Throwable, A] = Left(IllegalStateException("EDT action did not run"))
      SwingUtilities.invokeAndWait(() =>
        result =
          try Right(action)
          catch case error: Throwable => Left(error)
      )
      result match
        case Right(value) => value
        case Left(error)  => throw error
end BackgroundActivityStatusSuite

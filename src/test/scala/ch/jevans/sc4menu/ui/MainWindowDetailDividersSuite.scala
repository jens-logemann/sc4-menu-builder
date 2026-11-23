package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.UiPreferences
import javax.swing.{JLabel, JPanel, JSplitPane, SwingUtilities}

class MainWindowDetailDividersSuite extends munit.FunSuite:
  test("entry waits for size while tree restoration retains captured saved position") {
    val harness = Harness(UiPreferences(entryDetailsDividerLocation = Some(360), treeDetailsDividerLocation = Some(300)))
    onEdt {
      harness.entry.setSize(500, 0)
      harness.owner.registerEntry(harness.entry)
      harness.owner.registerTree(harness.tree)
      harness.preferences = harness.preferences.copy(treeDetailsDividerLocation = Some(320))
    }
    flush()
    onEdt {
      assertEquals(harness.tree.getDividerLocation, 300)
      assert(harness.entry.getDividerLocation != 360)
      assertEquals(harness.saved, Vector.empty)
      harness.entry.setSize(500, 700)
    }
    flush()
    onEdt {
      assertEquals(harness.entry.getDividerLocation, 360)
      assertEquals(harness.saved, Vector.empty)
      assertEquals(harness.callbacks, Vector("export", "diagnostics", "diagnostics", "export", "diagnostics"))
    }
  }

  test("entry restoration aligns unsaved tree and user moves persist before peer callbacks") {
    val harness = initialized(UiPreferences(entryDetailsDividerLocation = Some(360)))
    onEdt {
      assertEquals(harness.tree.getDividerLocation, 360)
      harness.clearEvents()
      harness.entry.setDividerLocation(390)
      assertEquals(harness.preferences.entryDetailsDividerLocation, Some(390))
      assertEquals(harness.tree.getDividerLocation, 390)
      assertEquals(harness.callbacks, Vector("save", "export", "diagnostics"))
      assertEquals(harness.saved.size, 1)
      assertEquals(harness.owner.alignedPeerDetailsDividerLocation(harness.entry), None)
    }
    flush()
  }

  test("resize observation and preference reset suppress saves without hiding next user move") {
    val harness = initialized(UiPreferences(entryDetailsDividerLocation = Some(360)))
    onEdt {
      harness.clearEvents()
      harness.tree.setSize(500, 800)
      harness.tree.setDividerLocation(400)
      assertEquals(harness.saved, Vector.empty)
      harness.restoring = true
      harness.owner.resetEntryToDefault()
      harness.owner.alignTreeDetailsDividerWithEntryDetails()
      assertEquals(harness.saved, Vector.empty)
      harness.restoring = false
    }
    flush()
    onEdt {
      harness.tree.setDividerLocation(450)
      assertEquals(harness.preferences.treeDetailsDividerLocation, Some(450))
      assertEquals(harness.saved.size, 1)
    }
    flush()
  }

  test("old deferred cleanup cannot clear a newer programmatic suppression token") {
    val harness = initialized(UiPreferences(entryDetailsDividerLocation = Some(360)))
    onEdt {
      harness.clearEvents()
      harness.entry.setDividerLocation(380)
      SwingUtilities.invokeLater(() => harness.tree.setDividerLocation(399))
      harness.entry.setDividerLocation(400)
    }
    flush()
    onEdt {
      assertEquals(harness.saved.size, 2)
      assert(harness.saved.forall(_.treeDetailsDividerLocation.isEmpty))
      harness.tree.setDividerLocation(410)
      assertEquals(harness.preferences.treeDetailsDividerLocation, Some(410))
      assertEquals(harness.saved.size, 3)
    }
    flush()
  }

  private def initialized(preferences: UiPreferences): Harness =
    val harness = Harness(preferences)
    onEdt {
      harness.owner.registerEntry(harness.entry)
      harness.owner.registerTree(harness.tree)
    }
    flush()
    harness

  private final class Harness(var preferences: UiPreferences):
    var restoring = false
    var saved = Vector.empty[UiPreferences]
    var callbacks = Vector.empty[String]
    val entry = JSplitPane(JSplitPane.VERTICAL_SPLIT, JLabel("Rows"), JLabel("Details"))
    val tree = JSplitPane(JSplitPane.VERTICAL_SPLIT, JLabel("Tree"), JLabel("Details"))
    val root = JPanel(null)
    onEdt {
      root.add(entry)
      root.add(tree)
      entry.setBounds(0, 0, 500, 700)
      tree.setBounds(0, 0, 500, 700)
    }
    val owner = MainWindowDetailDividers(() => preferences, () => restoring, transform => {
      assert(SwingUtilities.isEventDispatchThread)
      preferences = transform(preferences)
      saved :+= preferences
      callbacks :+= "save"
    }, () => callbacks :+= "export", () => callbacks :+= "diagnostics")
    def clearEvents(): Unit =
      saved = Vector.empty
      callbacks = Vector.empty

  private def onEdt(body: => Unit): Unit = SwingUtilities.invokeAndWait(() => body)
  private def flush(): Unit =
    onEdt(())
    onEdt(())

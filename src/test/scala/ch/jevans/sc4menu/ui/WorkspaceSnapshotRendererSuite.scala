package ch.jevans.sc4menu.ui

import javax.swing.SwingUtilities

class WorkspaceSnapshotRendererSuite extends munit.FunSuite:
  private class Fixture extends WorkspaceSnapshotRenderer.Host[String]:
    var events = Vector.empty[String]
    var facts = WorkspaceSnapshotRenderer.Selection(true, true, Some("pending"), Some("current"), Some("saved-entry"), Some("saved-tree"))
    var staged: Option[Boolean] = None
    var installed: Option[String] = None
    var restoredAtStartup: Option[Boolean] = None
    var selectionReads = 0
    var generation: Option[Long] = None
    var afterRestore: () => Unit = () => ()
    var failEntries = false
    val owner = WorkspaceSnapshotRenderer[String](this)
    def restoreDraft(value: String, startup: Boolean): Unit =
      require(SwingUtilities.isEventDispatchThread)
      installed = Some(value)
      restoredAtStartup = Some(startup)
      events :+= "draft"
      afterRestore()
    def refreshDraftChrome(): Unit = events :+= "chrome"
    def stageStartup(pending: Boolean): Unit = { staged = Some(pending); events :+= s"stage:$pending" }
    def selection: WorkspaceSnapshotRenderer.Selection =
      require(installed.contains("loaded") && staged.nonEmpty)
      selectionReads += 1
      events :+= "selection"
      facts
    def renderEntries(value: String, parent: Option[String]): Unit =
      require(value == "loaded")
      events :+= s"entries:${parent.getOrElse("all")}"
      if failEntries then throw IllegalStateException("entry render failed")
    def renderTree(value: String, renderEntriesOnSelection: Boolean): Unit =
      require(value == "loaded")
      events :+= s"tree:$renderEntriesOnSelection"
    def refreshInspection(value: String): Unit = { require(value == "loaded"); events :+= "inspection" }
    def queueMetadata(value: String): Unit = { require(value == "loaded"); events :+= "metadata" }
    def validateManifest(value: String, captured: Long): Unit =
      require(value == "loaded")
      generation = Some(captured)
      events :+= "manifest"
  private def fixture(run: Fixture => Unit): Unit = SwingDispatch.onEdtAndWait(run(new Fixture))

  test("startup stages draft and chrome before selected entries tree inspection metadata and manifest") {
    fixture { f =>
      f.owner.render("loaded", 77L, startup = true)
      require(f.events == Vector("draft", "chrome", "stage:true", "selection", "entries:pending", "tree:false", "inspection", "metadata", "manifest"))
      require(f.selectionReads == 1 && f.generation.contains(77L))
      require(f.restoredAtStartup.contains(true))
    }
  }
  test("All Entries startup paints rows before tree without a selected parent") {
    fixture { f =>
      f.facts = f.facts.copy(filterBySelectedMenu = false)
      f.owner.render("loaded", 2L, startup = true)
      require(f.events.indexOf("entries:all") < f.events.indexOf("tree:false"))
    }
  }
  test("startup outside Entries delegates entry selection to tree") {
    fixture { f =>
      f.facts = f.facts.copy(entriesTabSelected = false)
      f.owner.render("loaded", 2L, startup = true)
      require(!f.events.exists(_.startsWith("entries:")))
      require(f.events.contains("tree:true"))
    }
  }
  test("selected-menu startup without any remembered parent delegates to tree") {
    fixture { f =>
      f.facts = f.facts.copy(pendingTreeParent = None, currentEntryParent = None, savedEntryParent = None, savedTreeParent = None)
      f.owner.render("loaded", 2L, startup = true)
      require(!f.events.exists(_.startsWith("entries:")))
      require(f.events.contains("tree:true"))
    }
  }
  test("delta rendering resets accepted draft but queues no startup work or entry-selection callback") {
    fixture { f =>
      f.owner.render("loaded", 4L, startup = false)
      require(f.events == Vector("draft", "chrome", "stage:false", "selection", "tree:false", "inspection"))
      require(f.generation.isEmpty)
      require(f.restoredAtStartup.contains(false))
    }
  }
  test("selection is captured after draft and startup observers rather than before restoration") {
    fixture { f =>
      f.afterRestore = () => f.facts = f.facts.copy(pendingTreeParent = Some("restored"))
      f.owner.render("loaded", 4L, startup = true)
      require(f.events.contains("entries:restored"))
      require(f.selectionReads == 1)
    }
  }
  test("entry rendering failure does not continue into tree or startup background work") {
    val f = SwingDispatch.onEdtAndWait(new Fixture)
    val failure = SwingDispatch.onEdtAndWait {
      f.failEntries = true
      try { f.owner.render("loaded", 4L, startup = true); None }
      catch case error: IllegalStateException => Some(error)
    }
    assert(failure.nonEmpty)
    assertEquals(f.events.last, "entries:pending")
    assert(!f.events.contains("metadata"))
  }
  test("background rendering is rejected before restoring edit state") {
    val f = SwingDispatch.onEdtAndWait(new Fixture)
    intercept[IllegalArgumentException](f.owner.render("loaded", 4L, startup = true))
    assert(f.events.isEmpty)
  }

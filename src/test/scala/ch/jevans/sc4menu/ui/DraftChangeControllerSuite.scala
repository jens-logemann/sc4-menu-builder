package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.*
import javax.swing.SwingUtilities

class DraftChangeControllerSuite extends munit.FunSuite:
  private val initial = MenuEditDraft(MenuAssignmentIndex.Empty)
  private val ref = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(1, 2))
  private val first = initial.add("first", ref)
  private val second = first.add("second", ref)
  private val row = EntryTableRow("entry", None, None, None, Some(true), "menu", "second", ref.targetTgi,
    itemKind = PatchedItemKind.Building, kindLabel = "Building", sourceLabel = "source", overwritten = false,
    blocked = false, sourceLoadOrder = None, patchSourceOrder = None, nativeTieOrder = None,
    plopCost = None, worth = None, catalogLotSize = None, patchAssignment = None, vanillaEntry = None)
  private class Fixture extends DraftChangeController.Host[String]:
    val state = EntryDraftState()
    state.draft = Some(initial)
    val owner = DraftChangeController[String](state, this)
    var events = Vector.empty[String]
    var current: Option[String] = Some("snapshot")
    var filtersActive = false
    var filterReads = 0
    var invalidations = Vector.empty[DraftAnalysisInvalidation]
    var remembered = Vector.empty[EntryTableRow]
    var summaryOperations = Vector.empty[MenuEditOperation]
    var summaryRows = Vector.empty[EntryTableRow]
    var scheduled = Vector.empty[(MenuEditDraft, Vector[(String, MenuEntryRef)])]
    var requests = Vector.empty[MainWindowRefreshRequest]
    var afterReset: () => Unit = () => ()
    var failSummary = false
    def phase(name: String): Unit = { require(SwingUtilities.isEventDispatchThread); events :+= name }
    def snapshot = current
    def currentDraft(value: String): MenuEditDraft = { require(value == "snapshot"); phase("draft"); state.draft.get }
    def showNoChange(): Unit = phase("no-change")
    def clearManagedHistory(): Unit = phase("history")
    def invalidateAnalysis(value: DraftAnalysisInvalidation, message: String): Unit =
      require(state.replacesSession && message.nonEmpty)
      invalidations :+= value
      phase("invalidate")
    def rememberDisplayRows(rows: Vector[EntryTableRow]): Unit = { remembered = rows; phase("rows") }
    def updateSummary(operations: Vector[MenuEditOperation], rows: Vector[EntryTableRow]): Unit =
      summaryOperations = operations
      summaryRows = rows
      phase("summary")
      if failSummary then throw IllegalStateException("summary failed")
    def schedule(draft: MenuEditDraft, reviews: Vector[(String, MenuEntryRef)]): Unit =
      require(state.draft.exists(_ eq draft))
      scheduled :+= draft -> reviews
      phase("autosave")
    def treeFiltersActive: Boolean = { filterReads += 1; phase("filters"); filtersActive }
    def refresh(value: String, request: MainWindowRefreshRequest): Unit =
      require(value == "snapshot")
      requests :+= request
      phase("refresh")
    def clearSummary(): Unit = phase("clear-summary")
    def resetAnalysis(message: String): Unit = { require(message.nonEmpty); phase("reset"); afterReset() }
    def undoManaged(): Unit = phase("undo-managed")
    def redoManaged(): Unit = phase("redo-managed")
    def apply(value: MenuEditDraft, invalidate: Boolean = true): Unit =
      owner.applyChange("edit", Vector(row), invalidate, Vector("second" -> ref))(_ => value)
  private def fixture(run: Fixture => Unit): Unit = SwingDispatch.onEdtAndWait(run(new Fixture))

  test("apply publishes exactly one epoch before invalidation rows summary autosave and typed refresh") {
    fixture { f =>
      val epoch = f.state.revision
      f.apply(first)
      require(f.state.revision == epoch + 1 && f.state.canUndo && f.state.replacesSession)
      require(f.events == Vector("draft", "history", "invalidate", "rows", "summary", "autosave", "filters", "refresh"))
      require(f.remembered == Vector(row) && f.summaryRows == Vector(row))
      require(f.summaryOperations == first.operations)
      require(f.invalidations == Vector(DraftAnalysisInvalidation.Partial(Set(Some("first")))))
      require(f.scheduled == Vector(first -> Vector("second" -> ref)))
      require(f.requests.head.analysisInvalidation == Some(f.invalidations.head))
      require(f.filterReads == 1)
    }
  }
  test("no-op preserves redo revision replacement history and every downstream effect") {
    fixture { f =>
      f.state.applyChange(initial, first)
      f.state.undo()
      f.state.replacesSession = false
      val epoch = f.state.revision
      f.apply(initial)
      require(f.events == Vector("draft", "no-change"))
      require(f.state.revision == epoch && !f.state.replacesSession && f.state.canRedo)
      require(f.scheduled.isEmpty && f.requests.isEmpty && f.filterReads == 0)
    }
  }
  test("absent snapshot performs no edit calculation or state mutation") {
    fixture { f =>
      f.current = None
      val epoch = f.state.revision
      f.owner.applyChange("edit", Vector(row), true, Vector.empty)(_ => throw IllegalStateException("must not run"))
      require(f.events.isEmpty && f.state.revision == epoch)
    }
  }
  test("explicit invalidation omission retains rows summary autosave and refresh with None") {
    fixture { f =>
      f.apply(first, invalidate = false)
      require(f.invalidations.isEmpty && !f.events.contains("invalidate"))
      require(f.requests.head.analysisInvalidation.isEmpty && f.scheduled.size == 1)
    }
  }
  test("appended suffix affects only new menu scope and summary operations") {
    fixture { f =>
      f.state.draft = Some(first)
      f.filtersActive = true
      f.apply(second)
      require(f.summaryOperations == second.operations.drop(first.operations.size))
      require(f.invalidations == Vector(DraftAnalysisInvalidation.Partial(Set(Some("second")))))
      require(f.requests.head.refreshTree && f.requests.head.refreshEntries)
    }
  }
  test("nonappend replacement clears summary delta and keeps existing full invalidation fallback") {
    fixture { f =>
      f.state.draft = Some(first)
      val replacement = initial.add("other", ref)
      f.apply(replacement)
      require(f.summaryOperations.isEmpty && f.invalidations == Vector(DraftAnalysisInvalidation.Full))
      require(f.scheduled.head._1 eq replacement)
      assertEquals(f.requests.head.analysisInvalidation, Some(DraftAnalysisInvalidation.Full))
    }
  }
  test("throwing change leaves managed history draft revision and effect owners untouched") {
    fixture { f =>
      val epoch = f.state.revision
      val failure = try
        f.owner.applyChange("edit", Vector(row), true, Vector.empty)(_ => throw IllegalStateException("change failed"))
        false
      catch case _: IllegalStateException => true
      require(failure && f.events == Vector("draft") && f.state.revision == epoch)
    }
  }
  test("summary failure stops autosave and refresh after the already published draft") {
    fixture { f =>
      f.failSummary = true
      val failure = try { f.apply(first); false } catch case _: IllegalStateException => true
      require(failure && f.state.draft.contains(first))
      require(f.scheduled.isEmpty && f.requests.isEmpty && f.events.last == "summary")
    }
  }
  test("local undo and redo retain two-epoch publication and hard reset before autosave tree refresh") {
    fixture { f =>
      f.state.applyChange(initial, first)
      val epoch = f.state.revision
      f.owner.undo()
      require(f.state.revision == epoch + 2 && f.state.draft.contains(initial))
      require(f.events == Vector("clear-summary", "reset", "autosave", "refresh"))
      require(f.scheduled.head == (initial -> Vector.empty) && f.requests.head.refreshTree)
      f.events = Vector.empty
      f.owner.redo()
      require(f.state.revision == epoch + 4 && f.state.draft.contains(first))
      require(f.events == Vector("clear-summary", "reset", "autosave", "refresh"))
      require(f.scheduled.last == (first -> Vector.empty) && f.requests.last.refreshTree)
    }
  }
  test("empty local history delegates managed fallback without local reset autosave or refresh") {
    fixture { f =>
      val epoch = f.state.revision
      f.owner.undo()
      f.owner.redo()
      require(f.events == Vector("undo-managed", "redo-managed") && f.state.revision == epoch)
      require(f.scheduled.isEmpty && f.requests.isEmpty)
    }
  }
  test("snapshot loss during history reset retains autosave but skips later view refresh") {
    fixture { f =>
      f.state.applyChange(initial, first)
      f.afterReset = () => f.current = None
      f.owner.undo()
      require(f.events == Vector("clear-summary", "reset", "autosave"))
      require(f.scheduled.size == 1 && f.requests.isEmpty)
    }
  }

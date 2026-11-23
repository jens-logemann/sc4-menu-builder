package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.{EntryDisplayResolution, FloraCycleIndex, NativeBuildingOrdering, NativeFloraOrdering, PatchTargetResolution, VanillaMenuEntryIndex}
import scala.concurrent.duration.Duration

class EntryAnalysisInvalidationControllerSuite extends munit.FunSuite:
  private class Fixture extends EntryAnalysisInvalidationController.Effects:
    val session = TargetAnalysisSession()
    val rows = EntryRowsBaseCache()
    val all = result(None)
    val menu = result(Some("menu"))
    val other = result(Some("other"))
    session.cacheResult(all)
    session.cacheResult(menu)
    session.cacheResult(other)
    session.select(Some(menu))
    var events = Vector.empty[String]
    var rowHook: () => Unit = () => ()
    var batchHook: () => Unit = () => ()
    var revokeHook: () => Unit = () => ()
    var rowFailure = false
    var scopesSeen = Set.empty[Option[String]]
    var selectedAtRows: Option[TargetAnalysisResult] = None
    var cacheAtRows = TargetAnalysisSessionCache.Empty
    var generationAtRows = -1L
    var generationAtBatch = -1L
    val owner = EntryAnalysisInvalidationController(session, this)
    def revokeForeground(): Unit =
      events :+= "revoke"
      require(session.current.nonEmpty && session.generation == 0)
      revokeHook()
    def revokeForegroundScopes(scopes: Set[Option[String]]): Unit =
      scopesSeen = scopes
      events :+= "scopes"
      revokeHook()
    def invalidateRows(): Unit =
      events :+= "rows"
      selectedAtRows = session.current
      cacheAtRows = session.cache
      generationAtRows = session.generation
      rows.invalidate()
      rowHook()
      if rowFailure then throw IllegalStateException("row failure")
    def invalidateBatch(): Unit =
      events :+= "batch"
      generationAtBatch = session.generation
      batchHook()
    def clearDiagnostics(message: String): Unit =
      require(message == "message" && session.current.isEmpty)
      events :+= "diagnostics"
    def partial(scopes: Set[Option[String]]): Unit = owner.invalidate(DraftAnalysisInvalidation.Partial(scopes), "message")
  private def fixture(run: Fixture => Unit): Unit = SwingDispatch.onEdtAndWait(run(new Fixture))

  test("hard reset revokes before mutation and clears analyses and fallbacks before row batch diagnostics") {
    fixture { f =>
      f.owner.reset("message")
      assertEquals(f.events, Vector("revoke", "rows", "batch", "diagnostics"))
      assertEquals(f.selectedAtRows, None)
      assert(f.cacheAtRows eq TargetAnalysisSessionCache.Empty)
      assertEquals(f.generationAtRows, 1L)
      assertEquals(f.generationAtBatch, 1L)
      assertEquals(f.rows.revision, 1L)
      assertEquals(f.session.cache.allEntryDisplayForRows(TargetAnalysisDisplayMode.NamesOnly), None)
    }
  }
  test("Full retains exact display fallback without qualifying cached analysis") {
    fixture { f =>
      f.owner.invalidate(DraftAnalysisInvalidation.Full, "message")
      assertEquals(f.events, Vector("revoke", "rows", "batch", "diagnostics"))
      assertEquals(f.selectedAtRows, None)
      assertEquals(f.generationAtRows, 1L)
      assert(!f.cacheAtRows.hasAllEntryNames && f.cacheAtRows.hasAllEntryNamesForRows)
      assert(f.cacheAtRows.allEntryDisplayForRows(TargetAnalysisDisplayMode.NamesOnly).get eq f.all)
      assertEquals(f.session.cache.best(Some("menu"), TargetAnalysisDisplayMode.NamesOnly), None)
    }
  }
  test("menu partial discards only affected analysis and retains fallback unrelated cache and generation") {
    fixture { f =>
      f.partial(Set(Some("menu")))
      assertEquals(f.events, Vector("scopes", "rows", "diagnostics"))
      assertEquals(f.scopesSeen, Set[Option[String]](Some("menu")))
      assert(f.selectedAtRows.get eq f.menu)
      assertEquals(f.cacheAtRows.best(Some("menu"), TargetAnalysisDisplayMode.NamesOnly), None)
      assert(f.cacheAtRows.forEntryRows(Some("menu"), TargetAnalysisDisplayMode.NamesOnly, None).get eq f.menu)
      assert(f.cacheAtRows.best(None, TargetAnalysisDisplayMode.NamesOnly).get eq f.all)
      assert(f.cacheAtRows.best(Some("other"), TargetAnalysisDisplayMode.NamesOnly).get eq f.other)
      assertEquals(f.session.current, None)
      assertEquals(f.session.generation, 0L)
    }
  }
  test("unaffected selected scope preserves selection and diagnostics") {
    fixture { f =>
      f.session.select(Some(f.other))
      f.partial(Set(Some("menu")))
      assertEquals(f.events, Vector("scopes", "rows"))
      assert(f.session.current.get eq f.other)
      assertEquals(f.session.generation, 0L)
    }
  }
  test("all-entry partial advances generation after rows and before batch without clearing unrelated selection") {
    fixture { f =>
      f.partial(Set(None))
      assertEquals(f.events, Vector("scopes", "rows", "batch"))
      assertEquals(f.generationAtRows, 0L)
      assertEquals(f.generationAtBatch, 1L)
      assert(f.session.current.get eq f.menu)
      assert(f.session.cache.best(Some("menu"), TargetAnalysisDisplayMode.NamesOnly).get eq f.menu)
      assertEquals(f.session.cache.best(None, TargetAnalysisDisplayMode.NamesOnly), None)
      assert(f.session.cache.allEntryDisplayForRows(TargetAnalysisDisplayMode.NamesOnly).get eq f.all)
    }
  }
  test("empty partial still invalidates rows while retaining current analysis generation and batch") {
    fixture { f =>
      f.partial(Set.empty)
      assertEquals(f.events, Vector("scopes", "rows"))
      assert(f.session.current.get eq f.menu)
      assertEquals(f.session.generation, 0L)
      assertEquals(f.rows.revision, 1L)
    }
  }
  test("partial reads selection after callbacks rather than capturing it before row invalidation") {
    fixture { f =>
      f.rowHook = () => f.session.select(Some(f.other))
      f.partial(Set(Some("menu")))
      assertEquals(f.events, Vector("scopes", "rows"))
      assert(f.session.current.get eq f.other)
    }
    fixture { f =>
      f.session.select(Some(f.other))
      f.rowHook = () => f.session.select(Some(f.menu))
      f.partial(Set(Some("menu")))
      assertEquals(f.events, Vector("scopes", "rows", "diagnostics"))
      assertEquals(f.session.current, None)
    }
  }
  test("all-entry partial reads selection after batch invalidation callbacks") {
    fixture { f =>
      f.batchHook = () => f.session.select(Some(f.all))
      f.partial(Set(None))
      assertEquals(f.events, Vector("scopes", "rows", "batch", "diagnostics"))
      assertEquals(f.session.current, None)
      assertEquals(f.session.generation, 1L)
    }
  }
  test("row failure retains earlier scope discard and prevents later generation batch and diagnostics") {
    fixture { f =>
      f.rowFailure = true
      intercept[IllegalStateException](f.partial(Set(None, Some("menu"))))
      assertEquals(f.events, Vector("scopes", "rows"))
      assertEquals(f.session.generation, 0L)
      assert(f.session.current.get eq f.menu)
      assertEquals(f.session.cache.best(Some("menu"), TargetAnalysisDisplayMode.NamesOnly), None)
    }
  }
  test("owner construction performs no effects or session reset") {
    fixture { f =>
      assert(f.events.isEmpty && f.session.current.get.eq(f.menu))
      assertEquals(f.session.generation, 0L)
    }
  }

  private def result(parentId: Option[String]): TargetAnalysisResult =
    TargetAnalysisResult(
      parentId = parentId,
      resolution = PatchTargetResolution(Vector.empty, Vector.empty),
      entryDisplays = EntryDisplayResolution(Map.empty, Vector.empty),
      vanillaEntries = VanillaMenuEntryIndex(Vector.empty, Vector.empty, Vector.empty, Vector.empty),
      suppressedVanillaEntries = VanillaMenuEntryIndex(Vector.empty, Vector.empty, Vector.empty, Vector.empty),
      floraCycleIndex = FloraCycleIndex.Empty,
      nativeBuildingOrdering = NativeBuildingOrdering.Empty,
      nativeFloraOrdering = NativeFloraOrdering.Empty,
      diagnostics = Vector.empty,
      elapsed = Duration.Zero,
      message = "test",
      complete = true,
      entryDisplaysIncludeNames = true,
      entryDisplaysIncludeIcons = false,
      entryDisplaysIncludeDescriptions = false
    )

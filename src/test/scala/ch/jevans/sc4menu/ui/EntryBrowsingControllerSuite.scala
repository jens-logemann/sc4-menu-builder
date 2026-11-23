package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.dbpf.ImageResourceSnapshot
import ch.jevans.sc4menu.menu.PatchedItemKind
import ch.jevans.sc4menu.model.{ResourceKind, TgiKey}
import java.awt.Color
import java.awt.image.BufferedImage
import java.io.ByteArrayOutputStream
import javax.imageio.ImageIO
import java.util.concurrent.{ConcurrentLinkedQueue, CountDownLatch, Executor, TimeUnit}
import java.util.logging.Logger
import javax.swing.{JTable, SwingUtilities}
import scala.jdk.CollectionConverters.*

class EntryBrowsingControllerSuite extends munit.FunSuite:
  private class Fixture extends EntryBrowsingController.Host[String]:
    val events = ConcurrentLinkedQueue[String]()
    val model = EntryTableModel()
    val table = JTable(model)
    val bar = SearchFilterBar("Search", "", () => (), _ => ())
    val logger = Logger.getAnonymousLogger()
    logger.setUseParentHandlers(false)
    val entered = CountDownLatch(1)
    val release = CountDownLatch(1)
    val completed = CountDownLatch(1)
    val cacheReady = CountDownLatch(1)
    var scope: Option[String] = Some("menu")
    var required = false
    var hit = true
    var hold = false
    var current = true
    var open = true
    var drag: Option[TableSelectionState[EntryBrowsingController.RowKey]] = None
    var saved: Option[TableSelectionState[EntryBrowsingController.RowKey]] = None
    var editor = true
    var rows = Vector(entryRow(1, None), entryRow(2, None))
    var prepareHook: () => Unit = () => ()
    val icons = ConcurrentLinkedQueue[Runnable]()
    val busy = MainWindowBusySlot(_ =>
      val operation = new MainWindowBusyOperation(null, 0L)
      val closed = classOf[MainWindowBusyOperation].getDeclaredField("closed")
      closed.setAccessible(true)
      closed.setBoolean(operation, true)
      operation)
    val worker = EntryRowsRefreshController(busy, logger, _ => events.add("failure"),
      () => events.add("worker-ready"), () => completed.countDown())
    val owner = EntryBrowsingController[String](table, model, bar, worker,
      new Executor { def execute(command: Runnable): Unit = { icons.add(command); () } }, logger, this)
    def prepareContext() = Some(EntryBrowsingController.Admission("snapshot", scope, required))
    def prepareRows(value: String, selected: Option[String]) =
      prepareHook()
      events.add("prepare")
      val captured = resultFor(rows, "Menu")
      val held = hold
      EntryBrowsingController.Prepared(Option.when(hit)(captured), () =>
        events.add("miss")
        EntryBrowsingController.Miss(_ =>
          require(!SwingUtilities.isEventDispatchThread)
          events.add("build")
          entered.countDown()
          if held then require(release.await(5, TimeUnit.SECONDS))
          EntryRowsRefreshController.Result(captured, None, false),
          _ => { events.add("adopt"); () }), () => current)
    def dragSelection = drag
    def rowsInstalled(): Unit =
      require(owner.menuRows == rows)
      events.add("installed")
    def savedSelection(keys: Vector[EntryBrowsingController.RowKey], first: Boolean) =
      events.add("saved")
      saved
    def finishSelection(restored: Boolean, first: Boolean): Unit = events.add(s"finish:$restored:$first")
    def updateDetails(): Unit = events.add("details")
    def editorReady = editor
    def focusEditor(row: EntryTableRow): Unit = events.add(s"editor:${row.targetTgi.iid}")
    def rowsReady(): Unit = events.add("ready")
    def cacheHitReady(): Unit = { events.add("hit-ready"); cacheReady.countDown() }
    def isOpen = open
    def key(index: Int) = MenuEntryUiKeys.rowKeys(rows)(index)
    def selection(index: Int) = Some(TableSelectionState(Set(key(index)), index))
    def cleanup(): Unit =
      release.countDown()
      worker.cancelWorker()
      worker.forgetWorker()
      busy.cancel()
  private def flush(): Unit = (1 to 4).foreach(_ => SwingDispatch.onEdtAndWait(()))
  private def withFixture(run: Fixture => Unit): Unit =
    val f = SwingDispatch.onEdtAndWait(new Fixture)
    try run(f)
    finally SwingDispatch.onEdtAndWait(f.cleanup())

  test("cache hit publishes owner state before model and never materializes miss") {
    withFixture { f =>
      SwingDispatch.onEdtAndWait {
        f.model.addTableModelListener(_ => { require(f.owner.displayedRows == f.rows); f.events.add("model"); () })
        f.owner.deferEditor(f.key(1))
        f.owner.refresh(true)
      }
      flush()
      assertEquals(f.events.asScala.toVector, Vector("prepare", "installed", "model", "saved",
        "finish:false:true", "ready", "hit-ready", "editor:2"))
      assertEquals(f.model.getRowCount, 2)
    }
  }
  test("ordinary refresh prefers staged selection over live table selection") {
    withFixture { f =>
      SwingDispatch.onEdtAndWait {
        f.owner.refresh(true)
        f.table.setRowSelectionInterval(0, 0)
        f.owner.stageRestoration(None, f.selection(1))
        f.owner.refresh(false)
      }
      flush()
      assertEquals(f.table.getSelectedRow, 1)
    }
  }
  test("edit preservation prefers live selection over previously staged selection") {
    withFixture { f =>
      SwingDispatch.onEdtAndWait {
        f.owner.refresh(true)
        f.table.setRowSelectionInterval(0, 0)
        f.owner.stageRestoration(None, f.selection(1))
        f.owner.preserveCurrentRestoration()
        f.owner.refresh(false)
      }
      flush()
      assertEquals(f.table.getSelectedRow, 0)
    }
  }
  test("drag intent outranks live and staged selection in both refresh commands") {
    withFixture { f =>
      SwingDispatch.onEdtAndWait {
        f.owner.refresh(true)
        f.table.setRowSelectionInterval(0, 0)
        f.owner.stageRestoration(None, f.selection(0))
        f.drag = f.selection(1)
        f.owner.preserveCurrentRestoration()
        f.owner.refresh(false)
      }
      flush()
      assertEquals(f.table.getSelectedRow, 1)
    }
  }
  test("select first clears staged restoration and still queries saved selection") {
    withFixture { f =>
      SwingDispatch.onEdtAndWait {
        f.owner.stageRestoration(None, f.selection(1))
        f.owner.refresh(true)
      }
      flush()
      assertEquals(f.table.getSelectedRow, 0)
      assert(f.events.contains("saved"))
    }
  }
  test("scope change clears rows before domain preparation") {
    withFixture { f =>
      SwingDispatch.onEdtAndWait {
        f.owner.refresh(true)
        f.scope = Some("other")
        f.prepareHook = () => require(f.model.getRowCount == 0 && f.owner.displayedRows.isEmpty)
        f.owner.refresh(false)
      }
      assert(f.events.contains("details"))
    }
  }
  test("required menu clears published rows without preparing a projection") {
    withFixture { f =>
      SwingDispatch.onEdtAndWait {
        f.owner.refresh(true)
        f.events.clear()
        f.required = true
        f.owner.refresh(false)
      }
      assertEquals(f.model.getRowCount, 0)
      assertEquals(f.events.asScala.toVector, Vector("details", "ready"))
    }
  }
  test("miss builds off EDT and adopts before table publication") {
    withFixture { f =>
      SwingDispatch.onEdtAndWait { f.hit = false; f.owner.refresh(false) }
      val finished = f.completed.await(5, TimeUnit.SECONDS)
      assert(finished)
      val events = f.events.asScala.toVector
      assert(events.indexOf("build") < events.indexOf("adopt"))
      assert(events.indexOf("adopt") < events.indexOf("installed"))
      assertEquals(f.model.getRowCount, 2)
    }
  }
  test("cache hit revokes held miss before cache preparation and ignores late result") {
    withFixture { f =>
      SwingDispatch.onEdtAndWait { f.hit = false; f.hold = true; f.owner.refresh(false) }
      val entered = f.entered.await(5, TimeUnit.SECONDS)
      assert(entered)
      SwingDispatch.onEdtAndWait {
        f.hit = true
        f.prepareHook = () => require(f.worker.isIdle)
        f.owner.refresh(true)
        f.release.countDown()
      }
      flush()
      assert(!f.events.contains("adopt"))
      assertEquals(f.model.getRowCount, 2)
    }
  }
  test("stale miss retries through fresh cache admission after worker release") {
    withFixture { f =>
      SwingDispatch.onEdtAndWait { f.hit = false; f.hold = true; f.owner.refresh(false) }
      val entered = f.entered.await(5, TimeUnit.SECONDS)
      assert(entered)
      SwingDispatch.onEdtAndWait {
        f.current = false
        f.hit = true
        f.prepareHook = () => require(f.worker.isIdle)
        f.release.countDown()
      }
      val finished = f.cacheReady.await(5, TimeUnit.SECONDS)
      assert(finished)
      assert(!f.events.contains("adopt"))
      assert(f.events.contains("hit-ready"))
    }
  }
  test("closed stale miss does not readmit a projection") {
    withFixture { f =>
      SwingDispatch.onEdtAndWait { f.hit = false; f.hold = true; f.owner.refresh(false) }
      val entered = f.entered.await(5, TimeUnit.SECONDS)
      assert(entered)
      SwingDispatch.onEdtAndWait { f.current = false; f.open = false; f.release.countDown() }
      val finished = f.completed.await(5, TimeUnit.SECONDS)
      assert(finished)
      assertEquals(f.events.asScala.count(_ == "prepare"), 1)
      assertEquals(f.model.getRowCount, 0)
    }
  }
  test("selected menu icon work remains capped and reset invalidates queued decode") {
    withFixture { f =>
      SwingDispatch.onEdtAndWait {
        f.rows = (1 to 130).toVector.map(i => entryRow(i, Some(iconSnapshot(i))))
        f.owner.refresh(false)
      }
      f.icons.poll().run()
      assertEquals(f.rows.count(_.isDisplayIconPrepared), 128)
      SwingDispatch.onEdtAndWait {
        f.rows = Vector(entryRow(200, Some(iconSnapshot(200))))
        f.owner.refresh(false)
        f.owner.clearPendingRows("", false)
      }
      f.icons.poll().run()
      assert(!f.rows.head.isDisplayIconPrepared)
    }
  }
  test("all entries does not schedule background icon decoding") {
    withFixture { f =>
      SwingDispatch.onEdtAndWait {
        f.scope = None
        f.rows = Vector(entryRow(1, Some(iconSnapshot(1))))
        f.owner.refresh(false)
      }
      assert(f.icons.isEmpty)
      assert(!f.rows.head.isDisplayIconPrepared)
    }
  }
  test("unresolvable selection stays staged through empty publication") {
    withFixture { f =>
      val original = f.rows
      SwingDispatch.onEdtAndWait {
        f.owner.stageRestoration(None, f.selection(1))
        f.rows = Vector.empty
        f.owner.refresh(false)
      }
      flush()
      SwingDispatch.onEdtAndWait { f.rows = original; f.owner.refresh(false) }
      flush()
      assertEquals(f.table.getSelectedRow, 1)
    }
  }
  test("unresolvable viewport stays staged until its anchor returns") {
    withFixture { f =>
      val original = f.rows
      val pane = SwingDispatch.onEdtAndWait {
        val pane = new javax.swing.JScrollPane(f.table)
        f.table.setRowHeight(20)
        f.owner.stageRestoration(Some(TableViewportState(new java.awt.Point(0, 0), Some(f.key(1)), 3)), None)
        f.rows = Vector(original.head)
        f.owner.refresh(false)
        pane
      }
      flush()
      SwingDispatch.onEdtAndWait { f.rows = original; f.owner.refresh(false) }
      flush()
      assertEquals(pane.getViewport.getViewPosition.y, 23)
    }
  }
  test("deferred editor waits for hydration and resolves menu rows before filtered display") {
    withFixture { f =>
      SwingDispatch.onEdtAndWait {
        f.editor = false
        f.owner.deferEditor(f.key(1))
        f.owner.refresh(false)
      }
      flush()
      assert(!f.events.contains("editor:2"))
      SwingDispatch.onEdtAndWait {
        f.editor = true
        val result = resultFor(f.rows, "Menu").copy(displayedRows = Vector(f.rows.head))
        f.owner.publish(result, false, None, None, f.scope)
      }
      flush()
      SwingDispatch.onEdtAndWait(f.owner.refresh(false))
      flush()
      assertEquals(f.events.asScala.count(_ == "editor:2"), 1)
    }
  }
  private def entryRow(instanceId: Int, icon: Option[ImageResourceSnapshot]): EntryTableRow =
    EntryTableRow(
      entryLabel = "Selected Entry",
      description = None,
      icon = icon,
      itemOrder = None,
      installed = Some(true),
      menuLabel = "Water",
      parentId = "0xF3A6FAE0",
      targetTgi = TgiKey(TgiKey.ExemplarType, 0x11111111, instanceId),
      itemKind = PatchedItemKind.Building,
      kindLabel = "Building",
      sourceLabel = "submenu patch",
      overwritten = false,
      blocked = false,
      sourceLoadOrder = None,
      patchSourceOrder = None,
      nativeTieOrder = None,
      plopCost = None,
      worth = None,
      catalogLotSize = None,
      patchAssignment = None,
      vanillaEntry = None
    )

  private def resultFor(rows: Vector[EntryTableRow], scopeLabel: String): EntryTableRowsBuilder.Result =
    val baseRows = EntryTableRowsBuilder.BaseRows(rows, relatedFloraHiddenRows = 0, scopeLabel = scopeLabel)
    EntryTableRowsBuilder.Result(
      menuScopeRows = rows,
      displayedRows = rows,
      filterCounts = EntryFilterCounts.Empty,
      activeFilterCount = 0,
      scopeLabel = scopeLabel,
      queryMatchedCount = rows.size,
      availableCount = rows.size,
      baseRows = baseRows
    )

  private def iconSnapshot(instanceId: Int): ImageResourceSnapshot =
    val image = BufferedImage(44, 44, BufferedImage.TYPE_INT_ARGB)
    val graphics = image.createGraphics()
    try
      graphics.setColor(Color.CYAN)
      graphics.fillRect(0, 0, image.getWidth, image.getHeight)
    finally graphics.dispose()
    val bytes = encodePng(image)
    ImageResourceSnapshot(
      entryTgi = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, instanceId),
      kind = ResourceKind.PngImage,
      byteSize = bytes.length,
      width = Some(image.getWidth),
      height = Some(image.getHeight),
      bytes = bytes
    )

  private def encodePng(image: BufferedImage): Array[Byte] =
    val output = ByteArrayOutputStream()
    ImageIO.write(image, "png", output)
    output.toByteArray

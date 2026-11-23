package ch.jevans.sc4menu.ui

import java.awt.Point
import java.util.concurrent.{ConcurrentLinkedQueue, CountDownLatch, TimeUnit}
import java.util.logging.Logger
import javax.swing.{JScrollPane, JTree, SwingUtilities}
import javax.swing.tree.{DefaultMutableTreeNode}
import scala.jdk.CollectionConverters.*

class TreeBrowsingControllerSuite extends munit.FunSuite:
  private def model(): MenuTreeModelBuilder.Result =
    val root = DefaultMutableTreeNode(MenuTreePayload.root)
    val a = DefaultMutableTreeNode(MenuTreePayload.parent("a", "0xA"))
    a.add(DefaultMutableTreeNode(MenuTreePayload.parent("hidden", "0xC")))
    root.add(a)
    root.add(DefaultMutableTreeNode(MenuTreePayload.parent("b", "0xB")))
    MenuTreeModelBuilder.Result(root, 3, 4)
  private class Fixture extends TreeBrowsingController.Host[String]:
    val tree = JTree(model().root)
    tree.setRootVisible(false)
    tree.setRowHeight(20)
    val pane = JScrollPane(tree)
    pane.setSize(240, 100)
    pane.doLayout()
    tree.setSize(tree.getPreferredSize)
    val logger = Logger.getAnonymousLogger()
    logger.setUseParentHandlers(false)
    val events = ConcurrentLinkedQueue[String]()
    val done = CountDownLatch(1)
    val entered = CountDownLatch(1)
    val release = CountDownLatch(1)
    var hold = false
    var open = true
    var current = "snapshot"
    var facts = TreeBrowsingController.SelectionFacts(None, false, None)
    var expansion: Option[Set[String]] = Some(Set.empty)
    var needsSummary = false
    var keepProvisional = false
    var exportSelects = false
    var captureCount = 0
    var captureHook: () => Unit = () => ()
    val busy = MainWindowBusySlot(_ =>
      val operation = new MainWindowBusyOperation(null, 0L)
      val closed = classOf[MainWindowBusyOperation].getDeclaredField("closed")
      closed.setAccessible(true)
      closed.setBoolean(operation, true)
      operation)
    val worker = TreeModelBuildController[MenuTreeModelBuilder.Result](busy, logger,
      () => events.add("failure"), () => { events.add("complete"); done.countDown() })
    val owner = TreeBrowsingController[String](tree, worker, busy, None, this)
    def isOpen: Boolean = open
    def selectionFacts: TreeBrowsingController.SelectionFacts = facts
    def expandedParentIds: Option[Set[String]] = expansion
    def needsSummaryPreparation: Boolean = needsSummary
    def prepareSummaryAndKeepProvisional(value: String): Boolean =
      events.add("summary")
      keepProvisional
    def captureBuilder(value: String): TreeBrowsingController.Builder =
      require(SwingUtilities.isEventDispatchThread)
      captureCount += 1
      events.add("capture")
      captureHook()
      val held = hold
      _ =>
        require(!SwingUtilities.isEventDispatchThread)
        events.add("build")
        if held then
          entered.countDown()
          require(release.await(5, TimeUnit.SECONDS))
        model()
    def isSnapshotCurrent(value: String): Boolean = value == current
    def renderingStarted(): Unit = events.add("rendering")
    def countsPublished(): Unit =
      require(SwingUtilities.isEventDispatchThread)
      require(owner.visibleCount == 3 && owner.totalCount == 4)
      require(tree.getModel.getRoot.isInstanceOf[DefaultMutableTreeNode])
      events.add("counts")
    def revealExportButtons(): Boolean =
      events.add("export")
      if exportSelects then owner.findVisibleParentPath("0xB").foreach(tree.setSelectionPath)
      exportSelects
    def settleStartupEntries(): Unit = events.add("settle")
    def publish(parent: Option[String] = None, entries: Boolean = true,
        pending: Option[TreeViewportState] = None, currentViewport: Option[TreeViewportState] = None): Unit =
      owner.publish(model(), parent, None, pending, currentViewport, entries)
    def cleanup(): Unit =
      release.countDown()
      open = false
      worker.cancelWorker()
      worker.forgetWorker()
      busy.cancel()
  private def fixture(action: Fixture => Unit): Unit =
    val f = SwingDispatch.onEdtAndWait(new Fixture)
    try action(f)
    finally SwingDispatch.onEdtAndWait(f.cleanup())
  private def flush(): Unit = (1 to 4).foreach(_ => SwingDispatch.onEdtAndWait(()))

  test("model publication records counts before chrome and expansion before export/selection") {
    fixture { f => SwingDispatch.onEdtAndWait {
      f.expansion = None
      f.publish(Some("0xa"))
      require(f.events.asScala.toVector == Vector("counts", "export", "settle"))
      require(f.tree.getSelectionPath == f.owner.findVisibleParentPath("0xA").get)
      require(f.tree.isExpanded(f.owner.findVisibleParentPath("0xA").get))
    }}
  }

  test("visible-row lookup is case insensitive and excludes collapsed descendants") {
    fixture { f => SwingDispatch.onEdtAndWait {
      f.owner.restoreExpansion()
      require(f.owner.findVisibleParentPath("0xa").nonEmpty)
      require(f.owner.findVisibleParentPath("0xC").isEmpty)
      f.tree.expandPath(f.owner.findVisibleParentPath("0xA").get)
      require(f.owner.findVisibleParentPath("0xc").nonEmpty)
    }}
  }

  test("export reveal precedes ordinary parent restoration and default selection") {
    fixture { f => SwingDispatch.onEdtAndWait {
      f.exportSelects = true
      f.publish(Some("0xA"))
      require(f.tree.getSelectionPath == f.owner.findVisibleParentPath("0xB").get)
    }}
  }

  test("unavailable parent defaults to first visible row") {
    fixture { f => SwingDispatch.onEdtAndWait {
      f.publish(Some("missing"))
      require(f.tree.getSelectionRows.toVector == Vector(0))
    }}
  }

  test("selection and expansion suppression cover actual listeners and restore afterward") {
    fixture { f => SwingDispatch.onEdtAndWait {
      f.expansion = None
      f.tree.addTreeSelectionListener(_ => require(!f.owner.selectionRendersEntries))
      f.tree.addTreeExpansionListener(new javax.swing.event.TreeExpansionListener:
        def treeExpanded(event: javax.swing.event.TreeExpansionEvent): Unit = require(f.owner.expansionPreferencesSuppressed)
        def treeCollapsed(event: javax.swing.event.TreeExpansionEvent): Unit = require(f.owner.expansionPreferencesSuppressed))
      f.publish(Some("0xA"), entries = false)
      require(f.owner.selectionRendersEntries && !f.owner.expansionPreferencesSuppressed)
    }}
  }

  test("nested suppression restores previous values even after throwing callbacks") {
    fixture { f => SwingDispatch.onEdtAndWait {
      f.owner.withoutSelectionEntryRender {
        require(!f.owner.selectionRendersEntries)
        try f.owner.withoutSelectionEntryRender(throw IllegalStateException("selection"))
        catch case _: IllegalStateException => ()
        require(!f.owner.selectionRendersEntries)
      }
      f.owner.withoutExpansionPreferenceCapture {
        try f.owner.withoutExpansionPreferenceCapture(throw IllegalStateException("expansion"))
        catch case _: IllegalStateException => ()
        require(f.owner.expansionPreferencesSuppressed)
      }
      require(f.owner.selectionRendersEntries && !f.owner.expansionPreferencesSuppressed)
    }}
  }

  test("obsolete deferred selection completion cannot clear newer reload intent") {
    fixture { f =>
      SwingDispatch.onEdtAndWait {
        f.owner.prepareReloadSelection(Some("0xA"))
        f.publish(Some("0xA"))
        f.owner.prepareReloadSelection(Some("0xB"))
      }
      flush()
      SwingDispatch.onEdtAndWait {
        require(f.owner.pendingParent.contains("0xB"))
        f.publish(Some("0xB"))
      }
      flush()
      SwingDispatch.onEdtAndWait(require(f.owner.pendingParent.isEmpty))
    }
  }

  test("viewport restoration chooses resolvable current anchor when pending anchor vanished") {
    fixture { f => SwingDispatch.onEdtAndWait {
      f.owner.prepareReloadSelection(None)
      val keys = TreeViewportPreserver.rowKeys(f.tree)
      val pending = TreeViewportState(Point(0, 80), Some("missing"), 0)
      val current = TreeViewportState(Point(0, 0), keys.headOption, 0)
      f.publish(pending = Some(pending), currentViewport = Some(current))
      require(f.pane.getViewport.getViewPosition.y == 0)
    }}
    flush()
  }

  test("summary prerequisite retains provisional model without capture or worker admission") {
    fixture { f => SwingDispatch.onEdtAndWait {
      f.needsSummary = true
      f.keepProvisional = true
      val root = f.tree.getModel.getRoot
      f.owner.renderWhenReady("snapshot")
      require(f.events.asScala.toVector == Vector("summary"))
      require(f.captureCount == 0 && f.worker.isIdle && !f.busy.isActive)
      require(f.tree.getModel.getRoot eq root)
    }}
  }

  test("actual worker captures on EDT, builds off EDT and publishes before both settlement callbacks") {
    fixture { f =>
      SwingDispatch.onEdtAndWait(f.owner.render("snapshot", Some("0xB")))
      val completed = f.done.await(5, TimeUnit.SECONDS)
      assert(completed)
      assertEquals(f.events.asScala.toVector, Vector("rendering", "capture", "build", "counts", "export", "settle", "settle", "complete"))
      SwingDispatch.onEdtAndWait(require(f.worker.isIdle && !f.busy.isActive))
    }
  }

  for turnover <- Vector("snapshot", "closed") do
    test(s"held tree build rejects $turnover publication and still releases worker/busy") {
      fixture { f =>
        val finished = CountDownLatch(1)
        SwingDispatch.onEdtAndWait {
          f.hold = true
          f.owner.render("snapshot")
          val field = f.worker.getClass.getDeclaredFields.find(_.getName.endsWith("activeWorker")).get
          field.setAccessible(true)
          val worker = field.get(f.worker).asInstanceOf[Option[javax.swing.SwingWorker[MenuTreeModelBuilder.Result, Unit]]].get
          worker.addPropertyChangeListener(event =>
            if event.getPropertyName == "state" && event.getNewValue == javax.swing.SwingWorker.StateValue.DONE then finished.countDown())
        }
        val entered = f.entered.await(5, TimeUnit.SECONDS)
        assert(entered)
        SwingDispatch.onEdtAndWait {
          if turnover == "snapshot" then f.current = "replacement" else f.open = false
          f.release.countDown()
        }
        val completed = finished.await(5, TimeUnit.SECONDS)
        assert(completed)
        assert(!f.events.asScala.exists(Set("counts", "export", "settle", "complete")))
        SwingDispatch.onEdtAndWait(require(f.worker.isIdle && !f.busy.isActive))
      }
    }

  test("replacement admission cancels previous worker before capturing new domain input") {
    fixture { f =>
      SwingDispatch.onEdtAndWait {
        f.hold = true
        f.owner.render("snapshot")
      }
      val entered = f.entered.await(5, TimeUnit.SECONDS)
      assert(entered)
      SwingDispatch.onEdtAndWait {
        val field = f.worker.getClass.getDeclaredFields.find(_.getName.endsWith("activeWorker")).get
        field.setAccessible(true)
        val old = field.get(f.worker).asInstanceOf[Option[javax.swing.SwingWorker[MenuTreeModelBuilder.Result, Unit]]].get
        f.hold = false
        f.captureHook = () => require(old.isCancelled)
        f.owner.render("snapshot")
        f.release.countDown()
      }
      val completed = f.done.await(5, TimeUnit.SECONDS)
      assert(completed)
      SwingDispatch.onEdtAndWait(require(f.captureCount == 2 && f.worker.isIdle))
    }
  }

  test("closed render rejects before selection facts, capture or admission") {
    fixture { f => SwingDispatch.onEdtAndWait {
      f.open = false
      f.owner.render("snapshot")
      require(f.events.isEmpty && f.captureCount == 0 && !f.busy.isActive)
    }}
  }

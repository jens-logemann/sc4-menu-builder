package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.AppConfig
import ch.jevans.sc4menu.dbpf.{DbpfPackageIndexResult, TgiIndex}
import ch.jevans.sc4menu.menu.*
import ch.jevans.sc4menu.scan.PluginScanResult
import ch.jevans.sc4menu.workspace.{MenuBuilderSnapshot, PluginMenuMetadataSource}
import java.nio.file.Path
import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.AtomicBoolean
import javax.swing.SwingUtilities
import scala.concurrent.duration.Duration

class MenuScopeRowsPreparationSuite extends munit.FunSuite:
  test("large captured menu builds all membership off EDT and publishes base rows only on EDT") {
    val assignments = Vector.tabulate(2050) { n =>
      val tgi = ch.jevans.sc4menu.model.TgiKey(ch.jevans.sc4menu.model.TgiKey.ExemplarType, 1, n + 1)
      MenuEntryAssignment("parent", PatchedItemKind.Building, None, PatchTargetReference(tgi.gid, tgi.iid), tgi,
        Path.of("source.dat"), ch.jevans.sc4menu.model.Sc4SubmenuProperties.ItemSubmenu)
    }
    val assignmentIndex = MenuAssignmentIndex(assignments, Vector.empty)
    val value = minimalSnapshot().copy(assignmentIndex = assignmentIndex)
    val backgroundRead = AtomicBoolean(false)
    val done = CountDownLatch(1)
    var result = Vector.empty[EntryTableRow]
    var failure: Option[Throwable] = None
    val input = EntryTableRowsBuilder.Input(value, Some("parent"), MenuEditDraft(assignmentIndex), None,
      resourceEdits = Vector.empty, draftDisplayRows = Map.empty, searchText = "",
      filterEntriesBySelectedNode = true, showRelatedFloraEntries = false, showOverriddenEntries = false, showBlockedEntries = false,
      parentLabel = _ => { backgroundRead.set(!SwingUtilities.isEventDispatchThread); "Parent" })
    val owner = TreePopupRowsController(error => { failure = Some(error); done.countDown() })
    SwingUtilities.invokeAndWait(() => {
      val preparation = MenuScopeRowsPreparation.captured(input, None, () => true, built => {
        if !SwingUtilities.isEventDispatchThread then throw AssertionError("cache outside EDT")
        if built.builtBaseRows.isEmpty then throw AssertionError("missing base publication")
      })
      owner.request(preparation, () => true) { rows => result = rows.rows; done.countDown() }
    })
    val reached = done.await(10, TimeUnit.SECONDS)
    assert(reached)
    failure.foreach(throw _)
    assert(backgroundRead.get())
    assertEquals(result.map(_.targetTgi).toSet, assignments.map(_.targetTgi).toSet)
    assertEquals(result.size, 2050)
  }

  test("cached empty base is reused without rebuilding or forcing providers") {
    val value = minimalSnapshot()
    val input = EntryTableRowsBuilder.Input(value, Some("parent"), MenuEditDraft(MenuAssignmentIndex.Empty), None,
      resourceEdits = Vector.empty, draftDisplayRows = Map.empty, searchText = "",
      filterEntriesBySelectedNode = true, showRelatedFloraEntries = false, showOverriddenEntries = false, showBlockedEntries = false,
      parentLabel = _ => throw AssertionError("base rebuilt"))
    val preparation = MenuScopeRowsPreparation.captured(input,
      Some(EntryTableRowsBuilder.BaseRows(Vector.empty, 0, "Cached")), () => true, _ => ())
    val built = preparation.build(() => false)
    assertEquals(built.rows, Vector.empty)
    assertEquals(built.builtBaseRows, None)
  }

  private def minimalSnapshot(): MenuBuilderSnapshot =
    val scan = PluginScanResult(Vector.empty, Vector.empty)
    val dbpf = DbpfPackageIndexResult(Vector.empty, Vector.empty)
    MenuBuilderSnapshot(AppConfig.Default, scan, scan, dbpf, CoreMenuIconResolution(Map.empty, Map.empty, Vector.empty), scan,
      PluginMenuMetadataSource.eager(ch.jevans.sc4menu.workspace.PluginMenuMetadataAnalysis(
        dbpf, TgiIndex.Empty, Vector.empty, dbpf, TgiIndex.Empty, Vector.empty, FloraCycleIndex.Empty,
        ch.jevans.sc4menu.cache.PluginDirectoryCacheStats(0, 0, 0, 0, 0, 0),
        ch.jevans.sc4menu.cache.PluginExemplarMetadataCacheStats(0, 0, 0, 0, 0), Vector.empty, Duration.Zero
      )), dbpf, TgiIndex.Empty, Vector.empty, ButtonResourceResolution(Vector.empty, Vector.empty),
      ButtonIconResolution(Vector.empty, Vector.empty), MenuAssignmentIndex.Empty, None,
      MenuTopology.fromFacts(Vector.empty), Duration.Zero)

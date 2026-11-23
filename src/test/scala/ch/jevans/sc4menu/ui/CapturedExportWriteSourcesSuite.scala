package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.dbpf.{TgiLookup, TgiOccurrence}
import ch.jevans.sc4menu.menu.*
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.workspace.MenuBuilderSnapshot
import java.nio.file.Path
import java.util.concurrent.atomic.AtomicInteger
import java.util.logging.Logger
import javax.swing.SwingUtilities

class CapturedExportWriteSourcesSuite extends munit.FunSuite:
  private class Lookup extends TgiLookup:
    val calls = AtomicInteger()
    override def prefetch(tgis: Set[TgiKey]): Unit =
      require(!SwingUtilities.isEventDispatchThread)
      calls.incrementAndGet()
    override def occurrences(tgi: TgiKey): Vector[TgiOccurrence] = Vector.empty

  test("capture and alias-free write do not evaluate lazy lookup or fallback") {
    var lookupCalls = 0
    val sources = SwingDispatch.onEdtAndWait {
      CapturedExportWriteSources.prepare(None, Some(FloraCycleIndex.Empty),
        () => { lookupCalls += 1; fail("No aliases require no lookup") }, None, None, None,
        ExportTgiReservationCache[MenuBuilderSnapshot](), Logger.getAnonymousLogger())
    }
    assertEquals(lookupCalls, 0)
    assertEquals(sources.resolveGeneratedAliases(Vector.empty), Vector.empty)
    assertEquals(sources.writeOptions(Path.of("/synthetic/output.dat")).reservedTgis, Set.empty)
    assertEquals(lookupCalls, 0)
  }

  test("lazy captured-snapshot lookup and prefetch execute only on background resolution") {
    val loaded = Lookup()
    val plugin = Lookup()
    var lookupCalls = 0
    val sources = SwingDispatch.onEdtAndWait {
      CapturedExportWriteSources.prepare(None, None,
        () => { require(!SwingUtilities.isEventDispatchThread); lookupCalls += 1; Some(loaded) },
        Some(plugin), None, None, ExportTgiReservationCache[MenuBuilderSnapshot](), Logger.getAnonymousLogger())
    }
    assertEquals(lookupCalls, 0)
    val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(1, 2))
    val alias = GeneratedEntryAlias(TgiKey(TgiKey.ExemplarType, 1, 3),
      GeneratedEntryAliasSpec(entry, Path.of("/synthetic/missing-alias-source.dat"), 1, None, "alias"))
    assertEquals(sources.resolveGeneratedAliases(Vector(alias)), Vector(alias))
    assertEquals(lookupCalls, 1)
    assert(loaded.calls.get() > 0)
    assertEquals(plugin.calls.get(), 0)
  }

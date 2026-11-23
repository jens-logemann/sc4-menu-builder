package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.dbpf.{TgiLookup, TgiOccurrence}
import ch.jevans.sc4menu.menu.{
  MenuEditOperation,
  MenuEntryRef,
  MenuTreeEntryCounts,
  MenuTreeEntrySummary,
  MenuTreeEntrySummaryDelta,
  PatchTargetReference,
  PatchedItemKind
}
import ch.jevans.sc4menu.model.{ResourceKind, TgiKey}
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState}

import java.nio.file.Path

class MenuTreeEntrySummaryDeltaSuite extends munit.FunSuite:
  test("keeps source placeholder and adds target count for an installed entry move") {
    val entry = entryRef(0x11110001)
    val summary =
      MenuTreeEntrySummary(
        Map(
          "source" -> MenuTreeEntryCounts(totalEntries = 2, installedEntries = 2),
          "target" -> MenuTreeEntryCounts(totalEntries = 3, installedEntries = 1)
        )
      )

    val updated =
      MenuTreeEntrySummaryDelta
        .applyOperations(
          summary,
          Vector(MenuEditOperation.Move("source", "target", entry)),
          candidate => candidate == entry
        )
        .get

    assertEquals(updated.countsFor("source"), MenuTreeEntryCounts(totalEntries = 2, installedEntries = 2))
    assertEquals(updated.countsFor("target"), MenuTreeEntryCounts(totalEntries = 4, installedEntries = 2))
  }

  test("ignores reorders and copy-source markers because counts do not change") {
    val entry = entryRef(0x11110002)
    val summary = MenuTreeEntrySummary(Map("source" -> MenuTreeEntryCounts(1, 1)))

    val updated =
      MenuTreeEntrySummaryDelta
        .applyOperations(
          summary,
          Vector(
            MenuEditOperation.CopySource("source", entry),
            MenuEditOperation.Reorder("source", Vector(entry), Set(entry), Vector(100))
          ),
          _ => true
        )
        .get

    assertEquals(updated, summary)
    assert(!MenuTreeEntrySummaryDelta.affectsEntryCounts(Vector(MenuEditOperation.Reorder("source", Vector(entry), Set(entry), Vector(100)))))
  }

  test("memoizes installed lookup for move source and target adjustments") {
    val entry = entryRef(0x11110004)
    val summary =
      MenuTreeEntrySummary(
        Map(
          "source" -> MenuTreeEntryCounts(totalEntries = 1, installedEntries = 1),
          "target" -> MenuTreeEntryCounts.Empty
        )
      )
    var lookupCalls = 0

    val updated =
      MenuTreeEntrySummaryDelta
        .applyOperations(
          summary,
          Vector(MenuEditOperation.Move("source", "target", entry)),
          candidate =>
            lookupCalls += 1
            candidate == entry
        )
        .get

    assertEquals(lookupCalls, 1)
    assertEquals(updated.countsFor("source"), MenuTreeEntryCounts(totalEntries = 1, installedEntries = 1))
    assertEquals(updated.countsFor("target"), MenuTreeEntryCounts(totalEntries = 1, installedEntries = 1))
  }

  test("keeps source count for a pending remove placeholder") {
    val entry = entryRef(0x11110007)
    val summary = MenuTreeEntrySummary(Map("source" -> MenuTreeEntryCounts(1, 1)))

    val updated =
      MenuTreeEntrySummaryDelta
        .applyOperations(
          summary,
          Vector(MenuEditOperation.Remove("source", entry)),
          _ => true
        )
        .get

    assertEquals(updated, summary)
    assert(!MenuTreeEntrySummaryDelta.affectsEntryCounts(Vector(MenuEditOperation.Remove("source", entry))))
  }

  test("lookup helper prefetches only changed entry TGIs and avoids duplicate occurrence checks") {
    val installed = entryRef(0x11110005)
    val reordered = entryRef(0x11110006)
    val lookup = RecordingLookup(Set(installed.targetTgi))
    val summary =
      MenuTreeEntrySummary(
        Map(
          "source" -> MenuTreeEntryCounts(totalEntries = 1, installedEntries = 1),
          "target" -> MenuTreeEntryCounts.Empty
        )
      )

    val updated =
      MenuTreeEntrySummaryDelta
        .applyOperationsWithLookup(
          summary,
          Vector(
            MenuEditOperation.Move("source", "target", installed),
            MenuEditOperation.Reorder("source", Vector(reordered), Set(reordered), Vector(100))
          ),
          lookup
        )
        .get

    assertEquals(lookup.prefetched, Set(installed.targetTgi))
    assertEquals(lookup.occurrenceCalls, Vector(installed.targetTgi))
    assertEquals(updated.countsFor("target"), MenuTreeEntryCounts(totalEntries = 1, installedEntries = 1))
  }

  test("ignores button operations because entry counts are keyed by button ID") {
    val summary = MenuTreeEntrySummary(Map("source" -> MenuTreeEntryCounts(2, 2)))
    val operation = MenuEditOperation.MoveButton("source", "target", ch.jevans.sc4menu.menu.MenuButtonRef(entryRef(1).targetTgi))

    assertEquals(MenuTreeEntrySummaryDelta.applyOperations(summary, Vector(operation), _ => true), Some(summary))
  }

  private def entryRef(instanceId: Int): MenuEntryRef =
    MenuEntryRef(
      itemKind = PatchedItemKind.Building,
      target = PatchTargetReference(0x12345678, instanceId),
      buttonClass = None
    )

  private final class RecordingLookup(installed: Set[TgiKey]) extends TgiLookup:
    var prefetched: Set[TgiKey] = Set.empty
    var occurrenceCalls: Vector[TgiKey] = Vector.empty

    override def prefetch(tgis: Set[TgiKey]): Unit =
      prefetched = prefetched ++ tgis

    override def occurrences(tgi: TgiKey): Vector[TgiOccurrence] =
      occurrenceCalls = occurrenceCalls :+ tgi
      if installed.contains(tgi) then Vector(TgiOccurrence(tgi, ResourceKind.Exemplar, pluginFile, 0, 0))
      else Vector.empty

  private val pluginFile =
    PluginFile(Path.of("plugin.dat"), Path.of("plugin.dat"), PluginFileKind.Dat, PluginFileState.Enabled, 0L, 0L)
end MenuTreeEntrySummaryDeltaSuite

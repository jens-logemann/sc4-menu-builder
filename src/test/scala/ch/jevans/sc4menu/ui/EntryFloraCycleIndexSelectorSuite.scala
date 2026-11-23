package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.{FloraCycle, FloraCycleIndex}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.ui.{EntryFloraCycleAnalysis, EntryFloraCycleIndexSelector}

class EntryFloraCycleIndexSelectorSuite extends munit.FunSuite:
  test("uses the startup cycle index while selected entry analysis is incomplete") {
    val root = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0xaf448900)
    val member = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0xaf448901)
    val fallback = FloraCycleIndex.fromCycles(Vector(FloraCycle(root, Vector(root, member))))

    val selected =
      EntryFloraCycleIndexSelector.forEntryRows(
        Some(EntryFloraCycleAnalysis(FloraCycleIndex.Empty, complete = false)),
        fallback
      )

    assertEquals(selected.primaryFor(member), Some(root))
  }

  test("uses the complete selected analysis when it has cycle data") {
    val fallbackRoot = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0xaf448900)
    val fallbackMember = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0xaf448901)
    val selectedRoot = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x5f83000c)
    val selectedMember = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x5f83000d)
    val fallback = FloraCycleIndex.fromCycles(Vector(FloraCycle(fallbackRoot, Vector(fallbackRoot, fallbackMember))))
    val complete = FloraCycleIndex.fromCycles(Vector(FloraCycle(selectedRoot, Vector(selectedRoot, selectedMember))))

    val selected =
      EntryFloraCycleIndexSelector.forEntryRows(
        Some(EntryFloraCycleAnalysis(complete, complete = true)),
        fallback
      )

    assertEquals(selected.primaryFor(selectedMember), Some(selectedRoot))
    assertEquals(selected.primaryFor(fallbackMember), None)
  }
end EntryFloraCycleIndexSelectorSuite

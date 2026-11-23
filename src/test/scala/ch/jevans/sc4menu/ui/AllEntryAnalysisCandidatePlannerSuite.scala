package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.{EntryRowSearchCoverage, EntryRowSearchFact, EntryRowSearchIndex}
import ch.jevans.sc4menu.menu.{
  EntryDisplayKey,
  MenuAssignmentIndex,
  MenuEditDraft,
  MenuEntryAssignment,
  MenuEntrySourceOrder,
  PatchTargetReference,
  PatchedItemKind
}
import ch.jevans.sc4menu.model.{Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.ui.{AllEntryAnalysisCandidatePlanner, PatchSourceContentFilter}

import java.nio.file.Path

class AllEntryAnalysisCandidatePlannerSuite extends munit.FunSuite:
  test("blank unfiltered all entries keeps full analysis semantics") {
    val target = TgiKey(TgiKey.ExemplarType, 0x2A3858E4, 0x12345678)
    val plan =
      AllEntryAnalysisCandidatePlanner.plan(
        input(draftWithAssignments(assignment("0xAAAA0001", target, Path.of("patches/a.dat"))))
      )

    assertEquals(plan, None)
  }

  test("source package filter narrows all-entry candidates by patch file") {
    val kept = TgiKey(TgiKey.ExemplarType, 0x2A3858E4, 0x12345678)
    val dropped = TgiKey(TgiKey.ExemplarType, 0x2A3858E4, 0x87654321)
    val filter = PatchSourceContentFilter(Path.of("patches/a.dat"), Set("0xAAAA0001"), "A")
    val plan =
      AllEntryAnalysisCandidatePlanner.plan(
        input(
          draftWithAssignments(
            assignment("0xAAAA0001", kept, Path.of("patches/a.dat")),
            assignment("0xBBBB0002", dropped, Path.of("patches/b.dat"))
          ),
          sourcePackageFilter = Some(filter)
        )
      ).getOrElse(fail("expected source-filtered candidate plan"))

    assertEquals(plan.targets, Set(kept))
  }

  test("search alone keeps full analysis semantics") {
    val kept = TgiKey(TgiKey.ExemplarType, 0x2A3858E4, 0x12345678)
    val dropped = TgiKey(TgiKey.ExemplarType, 0x2A3858E4, 0x87654321)
    val plan =
      AllEntryAnalysisCandidatePlanner.plan(
        input(
          draftWithAssignments(
            assignment("0xAAAA0001", kept, Path.of("patches/a.dat")),
            assignment("0xBBBB0002", dropped, Path.of("patches/b.dat"))
          ),
          searchText = "parks"
        )
      )

    assertEquals(plan, None)
  }

  test("complete row search index narrows search-only all-entry candidates") {
    val kept = TgiKey(TgiKey.ExemplarType, 0x2A3858E4, 0x12345678)
    val dropped = TgiKey(TgiKey.ExemplarType, 0x2A3858E4, 0x87654321)
    val plan =
      AllEntryAnalysisCandidatePlanner.plan(
        input(
          draftWithAssignments(
            assignment("0xAAAA0001", kept, Path.of("patches/a.dat")),
            assignment("0xBBBB0002", dropped, Path.of("patches/b.dat"))
          ),
          searchText = "small station",
          rowSearchIndex = Some(rowSearchIndex(
            EntryRowSearchFact(EntryDisplayKey(PatchedItemKind.Building, kept), "small fire station"),
            EntryRowSearchFact(EntryDisplayKey(PatchedItemKind.Building, dropped), "large park")
          ))
        )
      ).getOrElse(fail("expected search-index candidate plan"))

    assertEquals(plan.targets, Set(kept))
  }

  test("broad indexed search keeps full analysis semantics instead of creating a near-full candidate scope") {
    val targets =
      (0 until 2200).map(index => TgiKey(TgiKey.ExemplarType, 0x2A3858E4, 0x10000000 + index)).toVector
    val facts =
      targets.map(target => EntryRowSearchFact(EntryDisplayKey(PatchedItemKind.Building, target), "common"))
    val plan =
      AllEntryAnalysisCandidatePlanner.plan(
        input(
          draftWithAssignments(targets.map(target => assignment("0xAAAA0001", target, Path.of("patches/a.dat")))*),
          searchText = "common",
          rowSearchIndex = Some(rowSearchIndex(facts*))
        )
      )

    assertEquals(plan, None)
  }

  test("broad indexed search does not discard exact source filter narrowing") {
    val sourceTargets =
      (0 until 6).map(index => TgiKey(TgiKey.ExemplarType, 0x2A3858E4, 0x20000000 + index)).toVector
    val unrelatedTargets =
      (0 until 2200).map(index => TgiKey(TgiKey.ExemplarType, 0x2A3858E4, 0x30000000 + index)).toVector
    val allTargets = sourceTargets ++ unrelatedTargets
    val filter = PatchSourceContentFilter(Path.of("patches/a.dat"), Set("0xAAAA0001"), "A")
    val plan =
      AllEntryAnalysisCandidatePlanner.plan(
        input(
          draftWithAssignments(
            (sourceTargets.map(target => assignment("0xAAAA0001", target, Path.of("patches/a.dat"))) ++
              unrelatedTargets.map(target => assignment("0xBBBB0002", target, Path.of("patches/b.dat"))))*
          ),
          searchText = "common",
          sourcePackageFilter = Some(filter),
          rowSearchIndex = Some(rowSearchIndex(
            allTargets.map(target => EntryRowSearchFact(EntryDisplayKey(PatchedItemKind.Building, target), "common"))*
          ))
        )
      ).getOrElse(fail("expected exact source-filtered candidate plan"))

    assertEquals(plan.targets, sourceTargets.toSet)
  }

  test("row search index does not narrow search-only candidates when stable facts do not cover the query") {
    val kept = TgiKey(TgiKey.ExemplarType, 0x2A3858E4, 0x12345678)
    val plan =
      AllEntryAnalysisCandidatePlanner.plan(
        input(
          draftWithAssignments(assignment("0xAAAA0001", kept, Path.of("patches/a.dat"))),
          searchText = "managed draft label",
          rowSearchIndex = Some(rowSearchIndex(
            EntryRowSearchFact(EntryDisplayKey(PatchedItemKind.Building, kept), "small fire station")
          ))
        )
      )

    assertEquals(plan, None)
  }

  test("row search index unions volatile draft targets to avoid false negatives") {
    val indexed = TgiKey(TgiKey.ExemplarType, 0x2A3858E4, 0x12345678)
    val volatile = TgiKey(TgiKey.ExemplarType, 0x2A3858E4, 0x87654321)
    val plan =
      AllEntryAnalysisCandidatePlanner.plan(
        input(
          draftWithAssignments(
            assignment("0xAAAA0001", indexed, Path.of("patches/a.dat")),
            assignment("0xBBBB0002", volatile, Path.of("patches/b.dat"))
          ),
          searchText = "edited name",
          rowSearchIndex = Some(rowSearchIndex(
            EntryRowSearchFact(EntryDisplayKey(PatchedItemKind.Building, indexed), "edited name from cache")
          )),
          volatileTargets = Set(volatile)
        )
      ).getOrElse(fail("expected search-index candidate plan"))

    assertEquals(plan.targets, Set(indexed, volatile))
  }

  test("search does not shrink an exact source-filter candidate universe") {
    val kept = TgiKey(TgiKey.ExemplarType, 0x2A3858E4, 0x12345678)
    val alsoKept = TgiKey(TgiKey.ExemplarType, 0x2A3858E4, 0x87654321)
    val dropped = TgiKey(TgiKey.ExemplarType, 0x2A3858E4, 0x13572468)
    val filter = PatchSourceContentFilter(Path.of("patches/a.dat"), Set("0xAAAA0001"), "A")
    val plan =
      AllEntryAnalysisCandidatePlanner.plan(
        input(
          draftWithAssignments(
            assignment("0xAAAA0001", kept, Path.of("patches/a.dat")),
            assignment("0xBBBB0002", alsoKept, Path.of("patches/a.dat")),
            assignment("0xCCCC0003", dropped, Path.of("patches/b.dat"))
          ),
          searchText = "parks",
          sourcePackageFilter = Some(filter)
        )
      ).getOrElse(fail("expected source-filtered candidate plan"))

    assertEquals(plan.targets, Set(kept, alsoKept))
  }

  test("row search index does not shrink an exact filter when stable facts do not cover the query") {
    val kept = TgiKey(TgiKey.ExemplarType, 0x2A3858E4, 0x12345678)
    val alsoKept = TgiKey(TgiKey.ExemplarType, 0x2A3858E4, 0x87654321)
    val dropped = TgiKey(TgiKey.ExemplarType, 0x2A3858E4, 0x13572468)
    val filter = PatchSourceContentFilter(Path.of("patches/a.dat"), Set("0xAAAA0001"), "A")
    val plan =
      AllEntryAnalysisCandidatePlanner.plan(
        input(
          draftWithAssignments(
            assignment("0xAAAA0001", kept, Path.of("patches/a.dat")),
            assignment("0xBBBB0002", alsoKept, Path.of("patches/a.dat")),
            assignment("0xCCCC0003", dropped, Path.of("patches/b.dat"))
          ),
          searchText = "edited managed name",
          sourcePackageFilter = Some(filter),
          rowSearchIndex = Some(rowSearchIndex(
            EntryRowSearchFact(EntryDisplayKey(PatchedItemKind.Building, kept), "fire station"),
            EntryRowSearchFact(EntryDisplayKey(PatchedItemKind.Building, alsoKept), "small park"),
            EntryRowSearchFact(EntryDisplayKey(PatchedItemKind.Building, dropped), "rail station")
          ))
        )
      ).getOrElse(fail("expected source-filtered candidate plan"))

    assertEquals(plan.targets, Set(kept, alsoKept))
    assert(plan.reason.contains("search applies after candidate analysis"))
  }

  test("row search index can shrink an exact source-filter candidate universe") {
    val kept = TgiKey(TgiKey.ExemplarType, 0x2A3858E4, 0x12345678)
    val alsoKept = TgiKey(TgiKey.ExemplarType, 0x2A3858E4, 0x87654321)
    val dropped = TgiKey(TgiKey.ExemplarType, 0x2A3858E4, 0x13572468)
    val filter = PatchSourceContentFilter(Path.of("patches/a.dat"), Set("0xAAAA0001"), "A")
    val plan =
      AllEntryAnalysisCandidatePlanner.plan(
        input(
          draftWithAssignments(
            assignment("0xAAAA0001", kept, Path.of("patches/a.dat")),
            assignment("0xBBBB0002", alsoKept, Path.of("patches/a.dat")),
            assignment("0xCCCC0003", dropped, Path.of("patches/b.dat"))
          ),
          searchText = "station",
          sourcePackageFilter = Some(filter),
          rowSearchIndex = Some(rowSearchIndex(
            EntryRowSearchFact(EntryDisplayKey(PatchedItemKind.Building, kept), "fire station"),
            EntryRowSearchFact(EntryDisplayKey(PatchedItemKind.Building, alsoKept), "small park"),
            EntryRowSearchFact(EntryDisplayKey(PatchedItemKind.Building, dropped), "rail station")
          ))
        )
      ).getOrElse(fail("expected source-filtered candidate plan"))

    assertEquals(plan.targets, Set(kept))
  }

  private def input(
      draft: MenuEditDraft,
      searchText: String = "",
      sourcePackageFilter: Option[PatchSourceContentFilter] = None,
      showManagedOnly: Boolean = false,
      rowSearchIndex: Option[EntryRowSearchIndex] = None,
      volatileTargets: Set[TgiKey] = Set.empty
  ): AllEntryAnalysisCandidatePlanner.Input =
    AllEntryAnalysisCandidatePlanner.Input(
      scope = None,
      searchText = searchText,
      sourcePackageFilter = sourcePackageFilter,
      showManagedOnly = showManagedOnly,
      draft = draft,
      rowSearchIndex = rowSearchIndex,
      volatileTargets = volatileTargets
    )

  private def draftWithAssignments(assignments: MenuEntryAssignment*): MenuEditDraft =
    MenuEditDraft(MenuAssignmentIndex(assignments.toVector, Vector.empty))

  private def assignment(parentId: String, target: TgiKey, patchFile: Path): MenuEntryAssignment =
    MenuEntryAssignment(
      parentId = parentId,
      itemKind = PatchedItemKind.Building,
      buttonClass = None,
      target = PatchTargetReference(target.gid, target.iid),
      patchTgi = TgiKey(TgiKey.ExemplarType, 0xF38748F8, target.iid ^ 0x11111111),
      patchFile = patchFile,
      sourcePropertyId = Sc4SubmenuProperties.BuildingSubmenus,
      sourceOrder = MenuEntrySourceOrder.Unspecified
    )

  private def rowSearchIndex(facts: EntryRowSearchFact*): EntryRowSearchIndex =
    EntryRowSearchIndex(
      fingerprint = "test",
      coverage = EntryRowSearchCoverage.Full,
      factsByKey = facts.map(fact => fact.key -> fact).toMap,
      rowSnapshotFingerprint = "test"
    )
end AllEntryAnalysisCandidatePlannerSuite

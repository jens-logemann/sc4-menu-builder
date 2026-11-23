package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.{DisplaySnapshotRequest, EntryDisplayNameSearchCacheStatus, EntryDisplayNameSearchStore, PluginDirectoryCacheStats, PluginExemplarMetadataCacheStats}
import ch.jevans.sc4menu.dbpf.{DbpfPackageIndexResult, DbpfPropertyValue, ExemplarPropertySnapshot, TgiIndex, TgiIndexSource, TgiOccurrence}
import ch.jevans.sc4menu.menu.{
  CatalogLotBindingIndex,
  EntryBlockedReason,
  EntryDisplayKey,
  EntryDisplayResourceCache,
  FloraCycleIndex,
  EntryDisplayResolveOptions,
  MenuEntryAssignment,
  MenuEntrySourceOrder,
  MenuAssignmentIndex,
  MenuEditDraft,
  NativeBuildingOrdering,
  NativeFloraOrdering,
  PatchTargetReference,
  PatchedItemKind,
  VanillaMenuEntry,
  VanillaMenuEntryIndex
}
import ch.jevans.sc4menu.menu.{VanillaMenuPlacement, VanillaMenuPlacementSource}
import ch.jevans.sc4menu.model.{ResourceKind, Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState}
import ch.jevans.sc4menu.ui.{CoreAnalysisCache, TargetAnalysisBuilder, TargetAnalysisScopeCoverage}
import ch.jevans.sc4menu.workspace.PluginVanillaAnalysis
import ch.jevans.sc4menu.workspace.PluginVanillaAnalysis.CoreSnapshotMetadata

import java.nio.file.{Files, Path}
import scala.concurrent.duration.Duration

class TargetAnalysisBuilderSuite extends munit.FunSuite:
  test("selected-menu target analysis requests targeted plugin graph display snapshots") {
    val requested = collection.mutable.ArrayBuffer.empty[DisplaySnapshotRequest]
    val target = TgiKey(TgiKey.ExemplarType, 0x2A3858E4, 0x12345678)

    TargetAnalysisBuilder.buildTargetAnalysis(
      current = null,
      parentId = Some("menu"),
      draft = draftWithAssignment(target),
      core = emptyCore,
      loadPlugin = (_, displaySnapshotRequest) =>
        requested += displaySnapshotRequest
        emptyPlugin
    )

    assertEquals(requested.toVector, Vector(DisplaySnapshotRequest.Targeted(Set(target))))
  }

  test("selected-menu target analysis marks building patch targets without Lot Resource Key as blocked") {
    val target = TgiKey(TgiKey.ExemplarType, 0x07BDDF1C, 0x298F0000)
    val index = TgiIndex(Map(target -> Vector(occurrence(target, 0))))
    val plugin =
      emptyPlugin.copy(
        pluginTgiIndexSource = TgiIndexSource.eager(index),
        tgiIndex = index,
        displaySnapshotsByTgi = Map(
          target ->
            displaySnapshot(
              target,
              "CAM hidden building",
              Map(
                Sc4SubmenuProperties.UserVisible -> DbpfPropertyValue.Single("false")
              )
            )
        )
      )

    val result =
      TargetAnalysisBuilder.buildTargetAnalysis(
        current = null,
        parentId = Some("menu"),
        draft = draftWithAssignment(target),
        core = emptyCore,
        loadPlugin = (_, _) => plugin,
        entryDisplayOptions = EntryDisplayResolveOptions.NamesOnly
      )

    val display = result.entryDisplays.displayForKey(EntryDisplayKey(PatchedItemKind.Building, target))
    assert(display.blocked)
    assertEquals(display.blockedReason, Some(EntryBlockedReason.MissingLotResourceKey))
  }

  test("full all-entry target analysis requests complete plugin graph display snapshots") {
    val requested = collection.mutable.ArrayBuffer.empty[DisplaySnapshotRequest]
    val target = TgiKey(TgiKey.ExemplarType, 0x2A3858E4, 0x12345678)

    TargetAnalysisBuilder.buildTargetAnalysis(
      current = null,
      parentId = None,
      draft = draftWithAssignment(target),
      core = emptyCore,
      loadPlugin = (_, displaySnapshotRequest) =>
        requested += displaySnapshotRequest
        emptyPlugin
    )

    assertEquals(requested.toVector, Vector(DisplaySnapshotRequest.All))
  }

  test("candidate-limited all-entry analysis filters patch targets before plugin graph work") {
    val requested = collection.mutable.ArrayBuffer.empty[DisplaySnapshotRequest]
    val kept = TgiKey(TgiKey.ExemplarType, 0x2A3858E4, 0x12345678)
    val dropped = TgiKey(TgiKey.ExemplarType, 0x2A3858E4, 0x87654321)
    val index = TgiIndex(
      Map(
        kept -> Vector(occurrence(kept, 0)),
        dropped -> Vector(occurrence(dropped, 1))
      )
    )
    val plugin =
      emptyPlugin.copy(
        pluginTgiIndexSource = TgiIndexSource.eager(index),
        tgiIndex = index,
        displaySnapshotsByTgi = Map(
          kept -> displaySnapshot(kept, "Kept"),
          dropped -> displaySnapshot(dropped, "Dropped")
        )
      )

    val result =
      TargetAnalysisBuilder.buildTargetAnalysis(
        current = null,
        parentId = None,
        draft = draftWithAssignments(kept, dropped),
        core = emptyCore,
        loadPlugin = (_, displaySnapshotRequest) =>
          requested += displaySnapshotRequest
          plugin,
        entryDisplayOptions = EntryDisplayResolveOptions.NamesOnly,
        candidateTargets = Some(Set(kept))
      )

    assertEquals(requested.toVector, Vector(DisplaySnapshotRequest.Targeted(Set(kept))))
    assertEquals(result.scopeCoverage, TargetAnalysisScopeCoverage.CandidateTargets(Set(kept)))
    assertEquals(result.resolution.targets.map(_.targetTgi), Vector(kept))
    assertEquals(result.entryDisplays.displaysByKey.keySet, Set(EntryDisplayKey(PatchedItemKind.Building, kept)))
  }

  test("target analysis keeps active vanilla display properties before overwritten duplicates") {
    val target = TgiKey(TgiKey.ExemplarType, 0x8A3858D8, 0x03C30000)
    val index = TgiIndex(Map(target -> Vector(occurrence(target, 2))))
    val active =
      vanillaEntry(target, "Active Village Hall").copy(
        displayProperties = displayProperties("Active Village Hall") ++ Map(
          Sc4SubmenuProperties.ItemOrder -> DbpfPropertyValue.Single("0x000001D6"),
          Sc4SubmenuProperties.PlopCost -> DbpfPropertyValue.Single("4250"),
          Sc4SubmenuProperties.LotResourceKey -> DbpfPropertyValue.Single("0x12345678")
        ),
        entryOrdinal = 2
      )
    val overwritten =
      vanillaEntry(target, "Overwritten Village Hall").copy(
        displayProperties = displayProperties("Overwritten Village Hall") ++ Map(
          Sc4SubmenuProperties.ItemOrder -> DbpfPropertyValue.Single("0x00000168"),
          Sc4SubmenuProperties.PlopCost -> DbpfPropertyValue.Single("0"),
          Sc4SubmenuProperties.LotResourceKey -> DbpfPropertyValue.Single("0x12345678")
        ),
        entryOrdinal = 1
      )
    val plugin =
      emptyPlugin.copy(
        pluginTgiIndexSource = TgiIndexSource.eager(index),
        tgiIndex = index,
        vanillaEntries = VanillaMenuEntryIndex(Vector(active), Vector(overwritten), Vector.empty, Vector.empty)
      )

    val result =
      TargetAnalysisBuilder.buildTargetAnalysis(
        current = null,
        parentId = Some("menu"),
        draft = MenuEditDraft(MenuAssignmentIndex.Empty),
        core = emptyCore,
        loadPlugin = (_, _) => plugin,
        entryDisplayOptions = EntryDisplayResolveOptions.NamesOnly
    )
    val display = result.entryDisplays.displayForKey(EntryDisplayKey(PatchedItemKind.Building, target))

    assertEquals(result.vanillaEntries.entries.map(_.entryOrdinal), Vector(2))
    assertEquals(result.vanillaEntries.overwrittenEntries.map(_.entryOrdinal), Vector(1))
    assertEquals(display.label, "Active Village Hall")
    assertEquals(display.itemOrder, Some(0x000001d6))
    assertEquals(display.plopCost, Some(4250L))
  }

  test("only full all-entry name analysis saves the persistent display-name index") {
    val root = Files.createTempDirectory("sc4-target-analysis-display-name-index")
    val cachePath = root.resolve("entry-display-name-search.bin")
    val target = TgiKey(TgiKey.ExemplarType, 0x2A3858E4, 0x12345678)
    val index = TgiIndex(Map(target -> Vector(occurrence(target, 0))))
    val plugin =
      emptyPlugin.copy(
        pluginTgiIndexSource = TgiIndexSource.eager(index),
        tgiIndex = index,
        displaySnapshotsByTgi = Map(target -> displaySnapshot(target, "Cached Candidate"))
      )
    val nameStore = EntryDisplayNameSearchStore(Vector(pluginFile), cachePath)
    val resourceCache = EntryDisplayResourceCache(None, Some(nameStore))

    TargetAnalysisBuilder.buildTargetAnalysis(
      current = null,
      parentId = None,
      draft = draftWithAssignment(target),
      core = emptyCore,
      loadPlugin = (_, _) => plugin,
      entryDisplayOptions = EntryDisplayResolveOptions.NamesOnly,
      candidateTargets = Some(Set(target)),
      entryDisplayResourceCache = resourceCache
    )

    assert(!Files.exists(cachePath))

    TargetAnalysisBuilder.buildTargetAnalysis(
      current = null,
      parentId = None,
      draft = draftWithAssignment(target),
      core = emptyCore,
      loadPlugin = (_, _) => plugin,
      entryDisplayOptions = EntryDisplayResolveOptions.NamesOnly,
      entryDisplayResourceCache = resourceCache
    )

    val loaded = nameStore.loadFull()
    assertEquals(loaded.status, EntryDisplayNameSearchCacheStatus.Hit)
    assertEquals(
      loaded.index.getOrElse(fail("Expected saved display-name index")).knownNames(Vector(EntryDisplayKey(PatchedItemKind.Building, target))),
      Map(EntryDisplayKey(PatchedItemKind.Building, target) -> Some("Cached Candidate"))
    )
  }

  test("all-entry target analysis can be marked as text-only display data") {
    val result =
      TargetAnalysisBuilder.buildTargetAnalysis(
        current = null,
        parentId = None,
        draft = emptyDraft,
        core = emptyCore,
        loadPlugin = (_, _) => emptyPlugin,
        entryDisplayOptions = EntryDisplayResolveOptions.TextOnly
      )

    assertEquals(result.complete, true)
    assertEquals(result.entryDisplaysIncludeIcons, false)
    assertEquals(result.entryDisplaysIncludeDescriptions, true)
  }

  test("all-entry target analysis can be marked as names-only display data") {
    val result =
      TargetAnalysisBuilder.buildTargetAnalysis(
        current = null,
        parentId = None,
        draft = emptyDraft,
        core = emptyCore,
        loadPlugin = (_, _) => emptyPlugin,
        entryDisplayOptions = EntryDisplayResolveOptions.NamesOnly
      )

    assertEquals(result.complete, true)
    assertEquals(result.entryDisplaysIncludeIcons, false)
    assertEquals(result.entryDisplaysIncludeDescriptions, false)
    assert(result.message.startsWith("Resolved"))
  }

  test("all-entry target analysis resolves patch and vanilla displays in one combined pass") {
    val patchTarget = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val vanillaTarget = TgiKey(TgiKey.ExemplarType, 0x33333333, 0x44444444)
    val index = TgiIndex(
      Map(
        patchTarget -> Vector(occurrence(patchTarget, 0)),
        vanillaTarget -> Vector(occurrence(vanillaTarget, 1))
      )
    )
    val plugin =
      emptyPlugin.copy(
        pluginTgiIndexSource = TgiIndexSource.eager(index),
        tgiIndex = index,
        vanillaEntries = VanillaMenuEntryIndex(Vector(vanillaEntry(vanillaTarget, "Vanilla Label")), Vector.empty, Vector.empty, Vector.empty),
        displaySnapshotsByTgi = Map(patchTarget -> displaySnapshot(patchTarget, "Patch Label"))
      )

    val result =
      TargetAnalysisBuilder.buildTargetAnalysis(
        current = null,
        parentId = None,
        draft = draftWithAssignment(patchTarget),
        core = emptyCore,
        loadPlugin = (_, _) => plugin,
        entryDisplayOptions = EntryDisplayResolveOptions.TextOnly
      )

    assertEquals(result.entryDisplays.displayForKey(EntryDisplayKey(PatchedItemKind.Building, patchTarget)).label, "Patch Label")
    assertEquals(result.entryDisplays.displayForKey(EntryDisplayKey(PatchedItemKind.Building, vanillaTarget)).label, "Vanilla Label")
    assert(result.phaseTimings.exists(_.label == "target analysis: combined display resolution"))
    assert(!result.phaseTimings.exists(_.label == "target analysis: patch display resolution"))
    assert(!result.phaseTimings.exists(_.label == "target analysis: vanilla display resolution"))
  }

  test("selected-menu target analysis resolves display data for hidden draft removals") {
    val target = TgiKey(TgiKey.ExemplarType, 0xE83E0437, 0x19620270)
    val index = TgiIndex(Map(target -> Vector(occurrence(target, 0))))
    val plugin =
      emptyPlugin.copy(
        pluginTgiIndexSource = TgiIndexSource.eager(index),
        tgiIndex = index,
        displaySnapshotsByTgi = Map(target -> displaySnapshot(target, "Poplars evergreen"))
      )
    val draft =
      draftWithAssignment(target, PatchedItemKind.Flora, Some(4)).remove(
        "menu",
        ch.jevans.sc4menu.menu.MenuEntryRef(PatchedItemKind.Flora, PatchTargetReference(target.gid, target.iid), Some(4))
      )

    val result =
      TargetAnalysisBuilder.buildTargetAnalysis(
        current = null,
        parentId = Some("menu"),
        draft = draft,
        core = emptyCore,
        loadPlugin = (_, _) => plugin,
        entryDisplayOptions = EntryDisplayResolveOptions.TextOnly
      )

    assertEquals(result.entryDisplays.displayForKey(EntryDisplayKey(PatchedItemKind.Flora, target)).label, "Poplars evergreen")
  }

  test("finished analysis with incomplete core or plugin sources withholds full name coverage") {
    val root = Files.createTempDirectory("sc4-incomplete-analysis-names")
    val path = root.resolve("names.bin")
    val store = EntryDisplayNameSearchStore(Vector.empty, path)
    val cache = EntryDisplayResourceCache(None, Some(store))
    val failure = ch.jevans.sc4menu.scan.ScanDiagnostic(None, ch.jevans.sc4menu.scan.DiagnosticSeverity.Warning,
      "unreadable exemplar", ch.jevans.sc4menu.scan.DiagnosticCode.DbpfDecodeFailed)
    def build(core: CoreAnalysisCache, plugin: PluginVanillaAnalysis) = TargetAnalysisBuilder.buildTargetAnalysis(
      current = null, parentId = None, draft = emptyDraft, core = core, loadPlugin = (_, _) => plugin,
      entryDisplayOptions = EntryDisplayResolveOptions.NamesOnly, entryDisplayResourceCache = cache)
    val coreIncomplete = build(emptyCore.copy(coreSnapshots = CoreSnapshotMetadata(Vector.empty, Vector(failure))), emptyPlugin)
    assert(coreIncomplete.complete)
    assert(!coreIncomplete.sourceComplete)
    assert(!coreIncomplete.canPersistFullEntryRows)
    assert(!Files.exists(path))
    val pluginIncomplete = build(emptyCore, emptyPlugin.copy(diagnostics = Vector(failure)))
    assert(pluginIncomplete.complete)
    assert(!pluginIncomplete.sourceComplete)
    assert(!pluginIncomplete.canPersistFullEntryRows)
    assert(!Files.exists(path))
    val complete = build(emptyCore, emptyPlugin)
    assert(complete.sourceComplete)
    assert(complete.canPersistFullEntryRows)
    assert(!complete.copy(complete = false).canPersistFullEntryRows)
    assert(!complete.copy(parentId = Some("menu")).canPersistFullEntryRows)
    assert(!complete.copy(entryDisplaysIncludeNames = false).canPersistFullEntryRows)
    assert(!complete.copy(scopeCoverage = TargetAnalysisScopeCoverage.CandidateTargets(Set.empty)).canPersistFullEntryRows)
    assertEquals(store.loadFull().status, EntryDisplayNameSearchCacheStatus.Hit)
  }

  private def emptyDraft: MenuEditDraft =
    MenuEditDraft(MenuAssignmentIndex(Vector.empty, Vector.empty))

  private def draftWithAssignment(
      target: TgiKey,
      itemKind: PatchedItemKind = PatchedItemKind.Building,
      buttonClass: Option[Int] = None
  ): MenuEditDraft =
    MenuEditDraft(
      MenuAssignmentIndex(
        Vector(
          MenuEntryAssignment(
            parentId = "menu",
            itemKind = itemKind,
            buttonClass = buttonClass,
            target = PatchTargetReference(target.gid, target.iid),
            patchTgi = TgiKey(TgiKey.ExemplarType, 0xF38748F8, 0x11111111),
            patchFile = Path.of("patch.dat"),
            sourcePropertyId =
              if itemKind == PatchedItemKind.Building then Sc4SubmenuProperties.BuildingSubmenus
              else Sc4SubmenuProperties.ItemSubmenuParentId,
            sourceOrder = MenuEntrySourceOrder.Unspecified
          )
        ),
        Vector.empty
      )
    )

  private def draftWithAssignments(targets: TgiKey*): MenuEditDraft =
    MenuEditDraft(
      MenuAssignmentIndex(
        targets.zipWithIndex.map { case (target, index) =>
          MenuEntryAssignment(
            parentId = "menu",
            itemKind = PatchedItemKind.Building,
            buttonClass = None,
            target = PatchTargetReference(target.gid, target.iid),
            patchTgi = TgiKey(TgiKey.ExemplarType, 0xF38748F8, 0x11111111 + index),
            patchFile = Path.of("patch.dat"),
            sourcePropertyId = Sc4SubmenuProperties.BuildingSubmenus,
            sourceOrder = MenuEntrySourceOrder.Unspecified
          )
        }.toVector,
        Vector.empty
      )
    )

  private def occurrence(tgi: TgiKey, entryOrdinal: Int): TgiOccurrence =
    TgiOccurrence(
      tgi = tgi,
      kind = ResourceKind.Exemplar,
      file = pluginFile,
      packageOrdinal = 0,
      entryOrdinal = entryOrdinal
    )

  private def vanillaEntry(target: TgiKey, label: String): VanillaMenuEntry =
    VanillaMenuEntry(
      parentId = "menu",
      itemKind = PatchedItemKind.Building,
      placement = VanillaMenuPlacement("menu", "Menu", VanillaMenuPlacementSource.ItemSubmenu, "menu"),
      targetTgi = target,
      sourcePath = pluginFile.relativePath,
      sourceFile = pluginFile.relativePath,
      sourceState = PluginFileState.Enabled,
      sourcePropertyId = Sc4SubmenuProperties.ItemSubmenu,
      displayProperties = displayProperties(label),
      entryOrdinal = 1
    )

  private def displaySnapshot(target: TgiKey, label: String, extra: Map[Int, DbpfPropertyValue] = Map.empty): ExemplarPropertySnapshot =
    ExemplarPropertySnapshot(
      entryTgi = target,
      isCohort = false,
      parent = TgiKey.DbdfDirectory,
      properties = displayProperties(label) ++ extra,
      entryOrdinal = 0
    )

  private def displayProperties(label: String): Map[Int, DbpfPropertyValue] =
    Map(Sc4SubmenuProperties.ExemplarName -> DbpfPropertyValue.Single(label))

  private def pluginFile: PluginFile =
    PluginFile(
      path = Path.of("plugin.dat"),
      relativePath = Path.of("plugin.dat"),
      kind = PluginFileKind.Dat,
      state = PluginFileState.Enabled,
      sizeBytes = 1L,
      modifiedMillis = 2L
    )

  private def emptyCore: CoreAnalysisCache =
    CoreAnalysisCache(
      index = DbpfPackageIndexResult(Vector.empty, Vector.empty),
      tgiIndex = TgiIndex.Empty,
      coreSnapshots = CoreSnapshotMetadata(Vector.empty, Vector.empty),
      vanillaEntries = VanillaMenuEntryIndex(Vector.empty, Vector.empty, Vector.empty, Vector.empty),
      nativeBuildingOrdering = NativeBuildingOrdering.Empty,
      nativeFloraOrdering = NativeFloraOrdering.Empty
    )

  private def emptyPlugin: PluginVanillaAnalysis =
    PluginVanillaAnalysis(
      pluginIndex = DbpfPackageIndexResult(Vector.empty, Vector.empty),
      pluginTgiIndexSource = TgiIndexSource.eager(TgiIndex.Empty),
      tgiIndex = TgiIndex.Empty,
      vanillaEntries = VanillaMenuEntryIndex(Vector.empty, Vector.empty, Vector.empty, Vector.empty),
      lotBindingIndex = CatalogLotBindingIndex.Empty,
      floraCycleIndex = FloraCycleIndex.Empty,
      nativeBuildingOrdering = NativeBuildingOrdering.Empty,
      nativeFloraOrdering = NativeFloraOrdering.Empty,
      directoryStats = PluginDirectoryCacheStats(0, 0, 0, 0, 0, 0),
      exemplarStats = PluginExemplarMetadataCacheStats(0, 0, 0, 0, 0),
      diagnostics = Vector.empty,
      elapsed = Duration.Zero
    )
end TargetAnalysisBuilderSuite

package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.{AppConfig, AppPaths}
import ch.jevans.sc4menu.dbpf.{DbpfPackageIndexResult, TgiIndex}
import ch.jevans.sc4menu.managed.{
  ManagedGeneratedEntryAlias,
  ManagedMenuProject,
  ManagedProjectLoad,
  ManagedProjectStore
}
import ch.jevans.sc4menu.menu.{
  ButtonIconResolution,
  ButtonResourceResolution,
  CoreMenuIconResolution,
  EntryDisplayKey,
  GeneratedEntryAlias,
  GeneratedEntryAliasSpec,
  MenuAssignmentIndex,
  MenuEditDraft,
  MenuEntryRef,
  MenuExportPlan,
  MenuTopology,
  PatchTargetReference,
  PatchedItemKind
}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.scan.PluginScanResult
import ch.jevans.sc4menu.workspace.{MenuBuilderSnapshot, PluginMenuMetadataSource}

import java.nio.file.{Files, Path}
import scala.concurrent.duration.Duration

private[ui] object ExportPreviewTestInputs:
  val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222), Some(8))

  def request(scope: ExportPreviewRefreshScope): ExportPreviewRefreshInput =
    val root = Files.createTempDirectory(AppPaths.baseDirectory, "preview-planner-")
    val config = AppConfig.Default.copy(pluginsFolder = root.resolve("plugins"), outputFolder = root.resolve("output"))
    val emptyIndex = DbpfPackageIndexResult(Vector.empty, Vector.empty)
    val emptyScan = PluginScanResult(Vector.empty, Vector.empty)
    val snapshot = MenuBuilderSnapshot(
      config, emptyScan, emptyScan, emptyIndex, CoreMenuIconResolution(Map.empty, Map.empty, Vector.empty), emptyScan,
      PluginMenuMetadataSource.lazyFromStartupGraph(Vector.empty, false, 0, Vector.empty),
      emptyIndex, TgiIndex.Empty, Vector.empty, ButtonResourceResolution(Vector.empty, Vector.empty),
      ButtonIconResolution(Vector.empty, Vector.empty), MenuAssignmentIndex.Empty, None,
      MenuTopology.fromFacts(Vector.empty), Duration.Zero
    )
    val load = ManagedProjectLoad(ManagedMenuProject.empty("planner").withDefaultExportSet(), ManagedProjectStore.defaultPath(config.outputFolder), true, Vector.empty)
    val alias = GeneratedEntryAlias(TgiKey(TgiKey.ExemplarType, 0x11111111, 0x33333333), GeneratedEntryAliasSpec(entry, root.resolve("source.dat"), 0xAAAA0001, None, "alias"))
    val draft = MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", entry)
    val previewEntry = MenuExportPlan.fromDraft(draft).targets.head.key.entry
    ExportPreviewRefreshInput(
      1L, snapshot, draft, Some(load), config.outputFolder,
      config.pluginsFolder, Path.of("generated.dat"), None, Vector.empty, Vector.empty,
      Vector(ManagedGeneratedEntryAlias("alias", alias)), Map(previewEntry -> "draft label"), Map(previewEntry -> "alias label"),
      Map(previewEntry -> "resolved label"), Map(EntryDisplayKey(entry.itemKind, entry.targetTgi) -> "analysis label"), 3, scope
    )

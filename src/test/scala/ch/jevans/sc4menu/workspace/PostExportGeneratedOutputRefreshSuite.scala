package ch.jevans.sc4menu.workspace

import ch.jevans.sc4menu.cache.{PluginDirectoryCacheStats, PluginExemplarMetadataCacheStats, PluginManifestCache}
import ch.jevans.sc4menu.config.AppConfig
import ch.jevans.sc4menu.dbpf.{DbpfIndex, DbpfPackageIndex, DbpfPackageIndexResult, DbpfPropertyValue, ExemplarPropertySnapshot, TgiIndex}
import ch.jevans.sc4menu.menu.{
  ButtonIconResolution,
  ButtonResourceResolution,
  CoreMenuIconResolution,
  FloraCycleIndex,
  MenuAssignmentIndex,
  MenuEditDraft,
  MenuEntryRef,
  MenuExportPlan,
  MenuExportWriteOptions,
  MenuExportWriteScope,
  MenuExportWriter,
  MenuTopology,
  PatchTargetReference,
  PatchedItemKind,
  SubmenuPackageFacts,
  SubmenuPackageRole
}
import ch.jevans.sc4menu.model.{Hex, Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.scan.PluginScanResult
import ch.jevans.sc4menu.testing.PluginScannerForTest
import ch.jevans.sc4menu.workspace.{
  MenuBuilderSnapshot,
  PluginMenuMetadataAnalysis,
  PluginMenuMetadataSource,
  PostExportGeneratedOutputRefresh
}

import java.nio.file.{Files, Path}
import scala.concurrent.duration.Duration
import scala.jdk.CollectionConverters.*

class PostExportGeneratedOutputRefreshSuite extends munit.FunSuite:
  test("adds the generated output file and assignment to the loaded snapshot") {
    val root = Files.createTempDirectory("sc4-post-export-refresh")
    val output = root.resolve("899-submenus").resolve("zz_sc4-menu-builder").resolve("sc4-menu-builder-patches.dat")
    val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222), Some(8))
    writeManagedOutput(output, MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", entry))

    val refreshed = refresh(snapshot(root), output)

    assertEquals(refreshed.snapshot.pluginsScan.files.map(_.relativePath), Vector(root.relativize(output)))
    assertEquals(refreshed.snapshot.assignmentIndex.assignmentsForParent("0xAAAA0001").map(_.target), Vector(entry.target))
    assertEquals(refreshed.menuFactIncluded, true)
  }

  test("replaces stale generated output facts instead of accumulating them") {
    val root = Files.createTempDirectory("sc4-post-export-refresh")
    val output = root.resolve("899-submenus").resolve("zz_sc4-menu-builder").resolve("sc4-menu-builder-patches.dat")
    val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222), Some(8))
    writeManagedOutput(output, MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", entry))
    val cache = isolatedManifestCache()
    val first = refresh(snapshot(root), output, cache).snapshot

    writeManagedOutput(output, MenuEditDraft(MenuAssignmentIndex.Empty).add("0xBBBB0002", entry))
    val second = refresh(first, output, cache).snapshot

    assertEquals(second.assignmentIndex.assignmentsForParent("0xAAAA0001"), Vector.empty)
    assertEquals(second.assignmentIndex.assignmentsForParent("0xBBBB0002").map(_.target), Vector(entry.target))
    assertEquals(second.submenuFacts.size, 1)
    assertEquals(second.submenuIndex.packages.size, 1)
  }

  test("empty managed output removes stale generated output facts") {
    val root = Files.createTempDirectory("sc4-post-export-refresh")
    val output = root.resolve("899-submenus").resolve("zz_sc4-menu-builder").resolve("sc4-menu-builder-patches.dat")
    val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222), Some(8))
    writeManagedOutput(output, MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", entry))
    val cache = isolatedManifestCache()
    val first = refresh(snapshot(root), output, cache).snapshot

    writeManagedPlan(output, MenuExportPlan(Vector.empty, Vector.empty))
    val cleared = refresh(first, output, cache)

    assertEquals(cleared.snapshot.assignmentIndex.assignments, Vector.empty)
    assertEquals(cleared.snapshot.submenuFacts, Vector.empty)
    assertEquals(cleared.snapshot.submenuIndex.packages, Vector.empty)
    assertEquals(cleared.menuFactIncluded, false)
  }

  test("post-export delta refresh keeps later installed patch assignments effective") {
    val root = Files.createTempDirectory("sc4-post-export-refresh")
    val output = root.resolve("899-submenus").resolve("zz_sc4-menu-builder").resolve("sc4-menu-builder-patches.dat")
    val target = PatchTargetReference(0xe83e0437, 0x5f83000b)
    val entry = MenuEntryRef(PatchedItemKind.Network, target, Some(2))
    val laterFact =
      patchFact(
        root,
        "899-submenus/z_Synthetic Submenus/patches/submenu-simfox.treepack-vol02.dat",
        target,
        parentId = "0xAE352D86"
      )
    writeManagedOutput(output, MenuEditDraft(MenuAssignmentIndex.Empty).add("0x10423A6D", entry))

    val refreshed = refresh(snapshot(root).copy(submenuFacts = Vector(laterFact)), output).snapshot

    assertEquals(
      refreshed.submenuFacts.map(_.packageIndex.file.relativePath.toString),
      Vector(root.relativize(output).toString, laterFact.packageIndex.file.relativePath.toString)
    )
    assertEquals(refreshed.assignmentIndex.assignmentsForParent("0x10423A6D"), Vector.empty)
    assertEquals(refreshed.assignmentIndex.assignmentsForParent("0xAE352D86").map(_.target), Vector(target))
  }

  test("post-export delta preserves directory metadata for fast manifest validation") {
    val root = Files.createTempDirectory("sc4-post-export-refresh")
    val output = root.resolve("899-submenus").resolve("zz_sc4-menu-builder").resolve("sc4-menu-builder-patches.dat")
    val initialScan = PluginScannerForTest.scanLike(root)
    val entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222), Some(8))
    writeManagedOutput(output, MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", entry))
    val cache = PluginManifestCache(Files.createTempDirectory("sc4-post-export-manifest-cache"))

    val refreshed =
      PostExportGeneratedOutputRefresh
        .tryApply(snapshot(root, initialScan), output, cache)
        .fold(reason => fail(reason), identity)

    val relativeDirectories = refreshed.snapshot.pluginsScan.directories.map(_.relativePath).toSet
    assert(relativeDirectories.contains(root.relativize(root)), s"directories=$relativeDirectories")
    assert(relativeDirectories.contains(Path.of("899-submenus")))
    assert(relativeDirectories.contains(Path.of("899-submenus").resolve("zz_sc4-menu-builder")))
    assert(cache.fastValidate(root, refreshed.snapshot.pluginsScan).isVerified)
    assertEquals(cache.load(root, includeDisabled = true).result.map(_.directories), Some(refreshed.snapshot.pluginsScan.directories))
  }

  test("rejects generated output outside the configured Plugins folder") {
    val root = Files.createTempDirectory("sc4-post-export-refresh")
    val outside = Files.createTempDirectory("sc4-post-export-refresh-outside").resolve("patches.dat")
    writeManagedPlan(outside, MenuExportPlan(Vector.empty, Vector.empty))

    val result = PostExportGeneratedOutputRefresh.tryApply(snapshot(root), outside)

    assert(result.left.exists(_.contains("outside the configured Plugins folder")))
  }

  private def isolatedManifestCache(): PluginManifestCache =
    PluginManifestCache(Files.createTempDirectory("sc4-post-export-manifest-cache"))

  private def refresh(
      current: MenuBuilderSnapshot,
      output: Path,
      cache: PluginManifestCache = isolatedManifestCache()
  ) =
    PostExportGeneratedOutputRefresh
      .tryApply(current, output, cache)
      .fold(reason => fail(reason), identity)

  private def writeManagedOutput(output: Path, draft: MenuEditDraft): Unit =
    writeManagedPlan(output, MenuExportPlan.fromDraft(draft))

  private def writeManagedPlan(output: Path, plan: MenuExportPlan): Unit =
    Files.createDirectories(output.getParent)
    MenuExportWriter
      .write(plan, output, MenuExportWriteOptions(scope = MenuExportWriteScope.ManagedOutput))
      .fold(failure => fail(failure.messages.mkString("; ")), _ => ())

  test("queued captured delta cannot replace newer full-scan manifest inventory") {
    val root = Files.createTempDirectory("sc4-post-export-manifest-admission")
    val cacheRoot = Files.createTempDirectory("sc4-post-export-manifest-profile")
    val cache = PluginManifestCache(cacheRoot)
    val request = cache.prepareSave(root, includeDisabled = true)
    try
      val output = root.resolve("generated.dat")
      writeManagedPlan(output, MenuExportPlan(Vector.empty, Vector.empty))
      val captured = snapshot(root)
      val queued = () => request.run(writer => PostExportGeneratedOutputRefresh.tryApply(captured, output, writer))
      Files.write(root.resolve("newer.dat"), Array[Byte](1))
      val newer = PluginScannerForTest.scanLike(root)
      assertEquals(cache.save(root, captured.config.includeDisabledFiles, newer.files, newer.directories), Right(()))
      val path = cache.pathFor(root, captured.config.includeDisabledFiles)
      val bytes = Files.readAllBytes(path).toVector
      val result = queued().toOption.get
      assertEquals(Files.readAllBytes(path).toVector, bytes, "Queued delta replaced newer full-scan inventory")
      assertEquals(cache.load(root, captured.config.includeDisabledFiles).result.get.files, newer.files)
      assert(result.manifestSaveMessage.exists(_.contains("superseded")))
      assertEquals(result.snapshot.pluginsScan.files.map(_.relativePath), Vector(Path.of("generated.dat")))
    finally
      request.abandonQueued()
      for owned <- Vector(root, cacheRoot) do
        val stream = Files.walk(owned)
        try stream.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists)
        finally stream.close()
  }

  test("prepared delta rejects a foreign profile before output IO or manifest publication") {
    val root = Files.createTempDirectory("sc4-post-export-foreign-profile")
    val cacheRoot = Files.createTempDirectory("sc4-post-export-foreign-cache")
    val cache = PluginManifestCache(cacheRoot)
    try
      val current = snapshot(root)
      for (profileRoot, mode) <- Vector((root.resolve("other"), true), (root, false)) do
        val request = cache.prepareSave(profileRoot, mode)
        try
          val result = request.run(writer =>
            PostExportGeneratedOutputRefresh.tryApply(current, root.resolve("missing.dat"), writer))
          assertEquals(result, Left("Generated output manifest admission belongs to different Plugins settings"))
          assert(!Files.exists(cache.pathFor(profileRoot, mode)))
        finally request.abandonQueued()
    finally
      for owned <- Vector(root, cacheRoot) do
        val stream = Files.walk(owned)
        try stream.iterator().asScala.toVector.reverse.foreach(Files.deleteIfExists)
        finally stream.close()
  }

  private def snapshot(
      root: Path,
      pluginsScan: PluginScanResult = PluginScanResult(Vector.empty, Vector.empty)
  ): MenuBuilderSnapshot =
    val emptyIndex = DbpfPackageIndexResult(Vector.empty, Vector.empty)
    val emptyScan = PluginScanResult(Vector.empty, Vector.empty)
    val metadata = PluginMenuMetadataAnalysis(
      pluginIndex = emptyIndex,
      pluginTgiIndex = TgiIndex.Empty,
      packageSnapshots = Vector.empty,
      menuPackageIndex = emptyIndex,
      menuTgiIndex = TgiIndex.Empty,
      submenuFacts = Vector.empty,
      floraCycleIndex = FloraCycleIndex.Empty,
      directoryStats = PluginDirectoryCacheStats(0, 0, 0, 0, 0, 0),
      exemplarStats = PluginExemplarMetadataCacheStats(0, 0, 0, 0, 0),
      diagnostics = Vector.empty,
      elapsed = Duration.Zero
    )
    MenuBuilderSnapshot(
      AppConfig.Default.copy(
        pluginsFolder = root,
        outputFolder = root.resolve("899-submenus").resolve("zz_sc4-menu-builder"),
        gameDataFolder = Some(root),
        localeDatFile = Some(root.resolve("SimCityLocale.dat")),
        canonicalTreeSourceFolder = None
      ),
      emptyScan,
      emptyScan,
      emptyIndex,
      CoreMenuIconResolution(Map.empty, Map.empty, Vector.empty),
      pluginsScan,
      PluginMenuMetadataSource.eager(metadata),
      emptyIndex,
      TgiIndex.Empty,
      Vector.empty,
      ButtonResourceResolution(Vector.empty, Vector.empty),
      ButtonIconResolution(Vector.empty, Vector.empty),
      MenuAssignmentIndex.Empty,
      None,
      MenuTopology.fromFacts(Vector.empty),
      Duration.Zero
    )

  private def patchFact(root: Path, relativePath: String, target: PatchTargetReference, parentId: String): SubmenuPackageFacts =
    val relative = Path.of(relativePath)
    SubmenuPackageFacts(
      packageIndex = DbpfPackageIndex(
        ch.jevans.sc4menu.scan.PluginFile(
          root.resolve(relative),
          relative,
          ch.jevans.sc4menu.scan.PluginFileKind.Dat,
          ch.jevans.sc4menu.scan.PluginFileState.Enabled,
          0,
          0
        ),
        DbpfIndex(Vector.empty)
      ),
      exemplarSnapshots = Vector(
        ExemplarPropertySnapshot(
          entryTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 0x7ccdc6c5),
          isCohort = true,
          parent = TgiKey.DbdfDirectory,
          properties = Map(
            Sc4SubmenuProperties.ExemplarPatchTargets -> DbpfPropertyValue.Multi(Vector(Hex.u32(target.groupId), Hex.u32(target.instanceId))),
            Sc4SubmenuProperties.ItemSubmenuParentId -> DbpfPropertyValue.Single(parentId),
            Sc4SubmenuProperties.ItemButtonClass -> DbpfPropertyValue.Single("0x00000002")
          )
        )
      ),
      role = SubmenuPackageRole.ExemplarPatch,
      diagnostics = Vector.empty
    )
end PostExportGeneratedOutputRefreshSuite

package ch.jevans.sc4menu.integration

import ch.jevans.sc4menu.cache.{PluginDirectoryCache, PluginExemplarMetadataCache, PluginMenuMetadataBundleCache}
import ch.jevans.sc4menu.dbpf.{DbpfIndexReader, DbpfPropertyValue, ExemplarProperties}
import ch.jevans.sc4menu.managed.{ManagedMenuProject, ManagedProjectHealth, ManagedProjectHealthState, ManagedProjectLoad, ManagedProjectStore}
import ch.jevans.sc4menu.menu.{
  MenuAssignmentIndex,
  MenuEditDraft,
  MenuEntryRef,
  MenuExportPlan,
  MenuExportWriteOptions,
  MenuExportWriter,
  PatchTargetReference,
  PatchedItemKind
}
import ch.jevans.sc4menu.model.{ExemplarTypes, ItemButtonClass, ResourceKind, Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.perf.{SyntheticPerformanceFixture, SyntheticPerformanceFixtureOptions}
import ch.jevans.sc4menu.scan.PluginScanner
import ch.jevans.sc4menu.workspace.PluginMenuMetadataAnalysis

import java.nio.file.{Files, Path}
import java.time.Instant
import scala.jdk.CollectionConverters.*

class ReleaseCorrectnessLifecycleSuite extends munit.FunSuite:
  test("synthetic cold cache through stale and rebuilt managed output remains semantically consistent") {
    val root = Files.createTempDirectory("sc4-release-correctness-lifecycle")
    try
      val fixture =
        SyntheticPerformanceFixture
          .create(
            SyntheticPerformanceFixtureOptions(
              root = root.resolve("fixture"),
              packageCount = 2,
              entriesPerPackage = 3,
              menuCount = 2,
              includeMessyCases = true
            )
          )
          .fold(fail(_), identity)

      val initialScan = PluginScanner().scan(fixture.pluginsFolder, includeDisabled = true)
      assertEquals(initialScan.files.count(_.state.toString == "Disabled"), fixture.disabledPackages)
      assert(initialScan.files.exists(_.relativePath.toString.endsWith("synthetic-corrupt.dat")))

      val initialCaches = cacheSet(root.resolve("initial-cache"))
      val cold = analyze(initialScan.files, initialCaches)
      val warm = analyze(initialScan.files, initialCaches)
      assert(cold.diagnostics.nonEmpty)
      assert(cold.directoryStats.parsedFiles > 0)
      assert(cold.exemplarStats.parsedPackages > 0)
      assertEquals(warm.directoryStats.parsedFiles, 0)
      assertEquals(warm.exemplarStats.parsedPackages, 0)
      assertEquals(normalizedMetadata(warm), normalizedMetadata(cold))

      val buildingTgi =
        cold.packageSnapshots.iterator
          .flatMap(_._2)
          .find(snapshot => ExemplarProperties.containsU32(snapshot, Sc4SubmenuProperties.ExemplarType, ExemplarTypes.Building))
          .map(_.entryTgi)
          .getOrElse(fail("expected a synthetic building exemplar"))
      val parentIds = cold.submenuFacts.flatMap(_.submenuButtons.flatMap(_.buttonId)).distinct.take(2)
      assertEquals(parentIds.size, 2)
      val entry =
        MenuEntryRef(
          PatchedItemKind.Building,
          PatchTargetReference(buildingTgi.gid, buildingTgi.iid),
          Some(ItemButtonClass.BuildingUnhiddenInSubmenu.id)
        )
      val initialBase = MenuAssignmentIndex.fromFacts(cold.submenuFacts)
      val firstDraft = MenuEditDraft(initialBase).add(parentIds.head, entry)
      val firstProject =
        ManagedMenuProject
          .fromDraft("synthetic-release-project", firstDraft, sessionId = "first", timestamp = Instant.EPOCH)
          .withDefaultExportSet(outputFileName = ManagedMenuProject.DefaultOutputFileName)
      val projectPath = ManagedProjectStore.defaultPath(fixture.outputFolder)
      ManagedProjectStore.save(firstProject, projectPath).fold(fail(_), _ => ())
      val firstLoad = loadProject(projectPath)
      assertEquals(firstLoad.project.toDraft(initialBase).operations, firstDraft.operations)

      val output = fixture.outputFolder.resolve(ManagedMenuProject.DefaultOutputFileName)
      val firstPlan = MenuExportPlan.fromDraft(firstLoad.project.toDraft(initialBase))
      writeManagedOutput(firstPlan, output)

      val writtenScan = PluginScanner().scan(fixture.pluginsFolder, includeDisabled = true)
      val writtenMetadata = analyze(writtenScan.files, cacheSet(root.resolve("written-cache")))
      val writtenBase = MenuAssignmentIndex.fromFacts(writtenMetadata.submenuFacts)
      assert(writtenBase.assignmentsForParent(parentIds.head).exists(_.targetTgi == buildingTgi))
      val currentPlan = MenuExportPlan.fromDraft(firstLoad.project.toDraft(writtenBase))
      assertEquals(currentPlan.changedTargets, Vector.empty)
      val currentHealth = health(firstLoad, writtenBase, currentPlan, fixture)
      assertEquals(currentHealth.state, ManagedProjectHealthState.Current)

      val secondDraft = MenuEditDraft(writtenBase).move(parentIds.head, parentIds(1), entry)
      val secondProject =
        ManagedMenuProject
          .fromDraft(firstProject.projectId, secondDraft, sessionId = "second", timestamp = Instant.EPOCH.plusSeconds(1))
          .withDefaultExportSet(outputFileName = ManagedMenuProject.DefaultOutputFileName)
      ManagedProjectStore.save(secondProject, projectPath).fold(fail(_), _ => ())
      val secondLoad = loadProject(projectPath)
      val stalePlan = MenuExportPlan.fromDraft(secondLoad.project.toDraft(writtenBase))
      assert(stalePlan.changedTargets.nonEmpty)
      val staleHealth = health(secondLoad, writtenBase, stalePlan, fixture)
      assertEquals(staleHealth.state, ManagedProjectHealthState.OutputStale)

      writeManagedOutput(stalePlan, output)
      val rebuiltScan = PluginScanner().scan(fixture.pluginsFolder, includeDisabled = true)
      val rebuiltMetadata = analyze(rebuiltScan.files, cacheSet(root.resolve("rebuilt-cache")))
      val rebuiltBase = MenuAssignmentIndex.fromFacts(rebuiltMetadata.submenuFacts)
      assert(!rebuiltBase.assignmentsForParent(parentIds.head).exists(_.targetTgi == buildingTgi))
      assert(rebuiltBase.assignmentsForParent(parentIds(1)).exists(_.targetTgi == buildingTgi))
      val rebuiltPlan = MenuExportPlan.fromDraft(secondLoad.project.toDraft(rebuiltBase))
      assertEquals(rebuiltPlan.changedTargets, Vector.empty)
      val rebuiltHealth = health(secondLoad, rebuiltBase, rebuiltPlan, fixture)
      assertEquals(rebuiltHealth.state, ManagedProjectHealthState.Current)

      val outputIndex = DbpfIndexReader.readIndex(output).fold(diagnostic => fail(diagnostic.message), identity)
      assertEquals(outputIndex.count(ResourceKind.Cohort), 1)
    finally deleteRecursively(root)
  }

  private final case class CacheSet(
      directory: PluginDirectoryCache,
      exemplar: PluginExemplarMetadataCache,
      bundle: PluginMenuMetadataBundleCache
  )

  private final case class NormalizedMetadata(
      packages: Vector[(String, Vector[(String, String)])],
      snapshots: Vector[(String, Boolean, String, Vector[(Int, String)])],
      buttons: Vector[(String, Option[String], Option[String])],
      patches: Vector[(String, Vector[(String, String)], Vector[(String, String, Int)])]
  )

  private def cacheSet(root: Path): CacheSet =
    CacheSet(
      PluginDirectoryCache(root.resolve("directory"), parallelism = 2),
      PluginExemplarMetadataCache(root.resolve("exemplars"), parallelism = 2),
      PluginMenuMetadataBundleCache(root.resolve("bundle.bin"))
    )

  private def analyze(files: Vector[ch.jevans.sc4menu.scan.PluginFile], caches: CacheSet): PluginMenuMetadataAnalysis =
    PluginMenuMetadataAnalysis.build(
      pluginFiles = files,
      includeDisabled = true,
      parallelism = 2,
      directoryCache = Some(caches.directory),
      exemplarCache = Some(caches.exemplar),
      metadataBundleCache = Some(caches.bundle)
    )

  private def normalizedMetadata(value: PluginMenuMetadataAnalysis): NormalizedMetadata =
    val packages = value.pluginIndex.packages.map(packageIndex =>
      packageIndex.file.relativePath.toString -> packageIndex.index.entries.map(entry => entry.tgi.display -> entry.kind.toString)
    )
    val snapshots = value.packageSnapshots.flatMap(_._2).map(snapshot =>
      (
        snapshot.entryTgi.display,
        snapshot.isCohort,
        snapshot.parent.display,
        snapshot.properties.toVector.sortBy(_._1).map { case (id, property) => id -> normalizedProperty(property) }
      )
    )
    val buttons = value.submenuFacts.flatMap(_.submenuButtons).map(button => (button.entryTgi.display, button.buttonId, button.parentId))
    val patches = value.submenuFacts.flatMap(_.patchCohorts).map(patch =>
      (
        patch.entryTgi.display,
        patch.targetPairs,
        patch.assignments.map(assignment => (assignment.parentId, assignment.itemKind.toString, assignment.sourcePropertyId))
      )
    )
    NormalizedMetadata(packages, snapshots, buttons, patches)

  private def normalizedProperty(property: DbpfPropertyValue): String =
    property match
      case DbpfPropertyValue.Single(value) => s"single:$value"
      case DbpfPropertyValue.Multi(values) => s"multi:${values.mkString(",")}"

  private def loadProject(path: Path): ManagedProjectLoad =
    ManagedProjectLoad(
      ManagedProjectStore.load(path).fold(fail(_), identity),
      path,
      existed = true,
      diagnostics = Vector.empty
    )

  private def writeManagedOutput(plan: MenuExportPlan, output: Path): Unit =
    MenuExportWriter
      .write(
        plan,
        output,
        options = MenuExportWriteOptions(scope = ch.jevans.sc4menu.menu.MenuExportWriteScope.ManagedOutput)
      )
      .fold(failure => fail(failure.messages.mkString("; ")), _ => ())

  private def health(
      load: ManagedProjectLoad,
      base: MenuAssignmentIndex,
      plan: MenuExportPlan,
      fixture: SyntheticPerformanceFixture
  ): ManagedProjectHealth =
    ManagedProjectHealth.evaluate(
      Some(load),
      base,
      plan,
      fixture.outputFolder,
      fixture.pluginsFolder
    )

  private def deleteRecursively(path: Path): Unit =
    if Files.exists(path) then
      Files
        .walk(path)
        .iterator()
        .asScala
        .toVector
        .sortBy(_.getNameCount)
        .reverse
        .foreach(Files.deleteIfExists)
end ReleaseCorrectnessLifecycleSuite

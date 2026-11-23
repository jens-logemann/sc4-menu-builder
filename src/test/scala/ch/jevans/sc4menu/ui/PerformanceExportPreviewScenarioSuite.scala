package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.dbpf.{TgiLookup, TgiOccurrence}
import ch.jevans.sc4menu.managed.{ManagedMenuChange, ManagedMenuOperation, ManagedMenuProject, ManagedProjectLoad}
import ch.jevans.sc4menu.menu.{GeneratedEntryAlias, GeneratedEntryAliasSpec, LocatedSubmenuButton, MenuAssignmentIndex, MenuEditDraft, MenuEntryRef, PatchTargetReference, PatchedItemKind}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.perf.PerformanceRecorder
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState, PluginScanResult}
import ch.jevans.sc4menu.workspace.PluginMenuMetadataSource
import java.nio.file.{Files, Path}
import scala.collection.mutable.ArrayBuffer
import scala.jdk.CollectionConverters.*
import PerformanceScenarioTestSnapshot.snapshot

class PerformanceExportPreviewScenarioSuite extends munit.FunSuite:
  test("no aliases keeps cache peek narrow and deep analysis after automatic Health") {
    withFixture { root =>
      val current = snapshot(root)
      val core = TargetAnalysisBuilder.buildCoreAnalysis(current)
      val plugin = TargetAnalysisBuilder.buildPluginAnalysis(current, core)
      val recorder = PerformanceRecorder("export")
      val calls = ArrayBuffer.empty[String]
      val shared = new PerformanceExportPreviewScenario.Shared:
        def generatedLocatedButtons(load: ManagedProjectLoad): Vector[LocatedSubmenuButton] =
          calls += "generated"
          assertEquals(recorder.report.spans, Vector.empty)
          Vector.empty
        def coreAnalysis(): CoreAnalysisCache = fail("graph/core load for no aliases")
        def currentPluginAnalysis() = { calls += "peek"; None }
        def pluginAnalysis() =
          calls += "deep"
          assertEquals(recorder.report.spans.last.label, "automatic managed output health")
          plugin
      val project = ManagedMenuProject.empty("export")
      PerformanceExportPreviewScenario.run(current, load(root, project), MenuEditDraft(MenuAssignmentIndex.Empty), recorder, shared)
      assertEquals(calls.toVector, Vector("generated", "peek", "deep"))
      assertEquals(recorder.report.spans.take(6).map(_.label), Vector("entry export plan", "button export plan",
        "automatic output Health alias source lookup", "automatic managed output health", "managed output health", "export preview model"))
      val details = recorder.report.events.last.details.toMap
      assertEquals(details("automaticAliasLookup"), "not-required")
      assertEquals(details("automaticHealthDeferred"), "false")
      assertEquals(details("aliasSources"), "0")
      assertEquals(recorder.report.events.last.label, "export preview result")
    }
  }

  test("automatic aliases use current analysis without forcing graph then retain targeted prefetch") {
    withFixture { root =>
      val eager = snapshot(root)
      val current = eager.copy(menuMetadataSource = PluginMenuMetadataSource.lazyFromStartupGraph(Vector.empty, true, 0, Vector.empty))
      val core = TargetAnalysisBuilder.buildCoreAnalysis(eager)
      val lookup = new RecordingLookup
      val plugin = TargetAnalysisBuilder.buildPluginAnalysis(eager, core).copy(tgiIndex = lookup)
      val recorder = PerformanceRecorder("export alias")
      val calls = ArrayBuffer.empty[String]
      val shared = new PerformanceExportPreviewScenario.Shared:
        def generatedLocatedButtons(load: ManagedProjectLoad): Vector[LocatedSubmenuButton] = Vector.empty
        def coreAnalysis(): CoreAnalysisCache = fail("graph/core load despite cached analysis")
        def currentPluginAnalysis() = { calls += "peek"; Some(plugin) }
        def pluginAnalysis() =
          calls += "deep"
          assertEquals(recorder.report.spans.last.label, "automatic managed output health")
          plugin
      PerformanceExportPreviewScenario.run(current, load(root, aliasProject(root)), MenuEditDraft(MenuAssignmentIndex.Empty), recorder, shared)
      assertEquals(calls.toVector, Vector("peek", "peek", "deep"))
      val details = recorder.report.events.last.details.toMap
      assertEquals(details("automaticAliasLookup"), "current-plugin-analysis")
      assertEquals(details("automaticHealthDeferred"), "false")
      assertEquals(details("aliasSources"), "1")
      assert(lookup.prefetched.size >= 3)
      assert(lookup.prefetched.forall(_ == Set(sourceTgi)))
      assert(!current.menuMetadataSource.isLoaded)
    }
  }

  test("missing narrow graph defers automatic Health before explicit deep analysis") {
    withFixture { root =>
      val eager = snapshot(root)
      val marker = PluginFile(root.resolve("unique-missing.dat"), Path.of("unique-missing.dat"),
        PluginFileKind.Dat, PluginFileState.Enabled, 1, 1)
      val current = eager.copy(pluginsScan = PluginScanResult(Vector(marker), Vector.empty),
        menuMetadataSource = PluginMenuMetadataSource.lazyFromStartupGraph(Vector(marker), true, 1, Vector.empty))
      val core = TargetAnalysisBuilder.buildCoreAnalysis(eager)
      val plugin = TargetAnalysisBuilder.buildPluginAnalysis(eager, core)
      val recorder = PerformanceRecorder("export deferred")
      val calls = ArrayBuffer.empty[String]
      val shared = new PerformanceExportPreviewScenario.Shared:
        def generatedLocatedButtons(load: ManagedProjectLoad): Vector[LocatedSubmenuButton] = Vector.empty
        def coreAnalysis(): CoreAnalysisCache =
          calls += "core"
          assertEquals(recorder.report.spans.last.label, "button export plan")
          core
        def currentPluginAnalysis() = { calls += "peek"; None }
        def pluginAnalysis() =
          calls += "deep"
          assertEquals(recorder.report.spans.last.label, "automatic managed output health")
          plugin
      PerformanceExportPreviewScenario.run(current, load(root, aliasProject(root)), MenuEditDraft(MenuAssignmentIndex.Empty), recorder, shared)
      assertEquals(calls.toVector, Vector("peek", "core", "deep"))
      val details = recorder.report.events.last.details.toMap
      assertEquals(details("automaticAliasLookup"), "deferred")
      assertEquals(details("automaticHealthDeferred"), "true")
      assertEquals(details("aliasUnresolvedSources"), "1")
      assert(!current.menuMetadataSource.isLoaded)
    }
  }

  private val sourceTgi = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
  private def aliasProject(root: Path): ManagedMenuProject =
    val alias = GeneratedEntryAlias(TgiKey(TgiKey.ExemplarType, 0x11111111, 0x55555555),
      GeneratedEntryAliasSpec(MenuEntryRef(PatchedItemKind.Flora, PatchTargetReference(sourceTgi.gid, sourceTgi.iid), None),
        root.resolve("unavailable.dat"), 0xAAAA0001, None, "fixture alias"))
    ManagedMenuProject.empty("export").copy(changes = Vector(ManagedMenuChange("alias", ManagedMenuOperation.CreateEntryAlias(alias))))

  private def load(root: Path, project: ManagedMenuProject): ManagedProjectLoad =
    ManagedProjectLoad(project, root.resolve("project.properties"), false, Vector.empty)

  private final class RecordingLookup extends TgiLookup:
    val prefetched = ArrayBuffer.empty[Set[TgiKey]]
    def occurrences(tgi: TgiKey): Vector[TgiOccurrence] = Vector.empty
    override def prefetch(tgis: Set[TgiKey]): Unit = prefetched += tgis

  private def withFixture(body: Path => Unit): Unit =
    val root = Files.createTempDirectory("export-preview-scenario-")
    try body(root)
    finally
      val stream = Files.walk(root)
      try stream.iterator().asScala.toVector.sortBy(_.getNameCount).reverse.foreach(Files.delete(_))
      finally stream.close()

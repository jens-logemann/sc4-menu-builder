package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.{ManagedDisplayResourceEdits, ManagedMenuProject, ManagedProjectLoad}
import ch.jevans.sc4menu.menu.{LocatedSubmenuButton, MenuAssignmentIndex, MenuEditDraft, MenuEntryAssignment, MenuEntryRef, PatchTargetReference, PatchedItemKind}
import ch.jevans.sc4menu.model.{Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.perf.PerformanceRecorder
import java.nio.file.{Files, Path}
import scala.collection.mutable.ArrayBuffer
import scala.jdk.CollectionConverters.*
import PerformanceScenarioTestSnapshot.snapshot

class PerformanceResourceEditPreviewScenarioSuite extends munit.FunSuite:
  private val target = PatchTargetReference(0x11111111, 0x22222222)
  private val entry = MenuEntryRef(PatchedItemKind.Building, target, Some(8))

  test("missing target records skipped result after lazy fallback without shared work") {
    withFixture { root =>
      val current = snapshot(root)
      val recorder = PerformanceRecorder("resource")
      val shared = new PerformanceResourceEditPreviewScenario.Shared:
        def generatedLocatedButtons(load: ManagedProjectLoad): Vector[LocatedSubmenuButton] = fail("generated lookup on skipped target")
        def parentLabel(parentId: String): String = fail("label on skipped target")
      PerformanceResourceEditPreviewScenario.run(current, load(root), MenuEditDraft(MenuAssignmentIndex.Empty), recorder, shared)
      assertEquals(recorder.report.spans.map(_.label), Vector("resource edit fallback entry export plan"))
      assertEquals(recorder.report.events.map(_.label), Vector("resource edit preview result"))
      assertEquals(recorder.report.events.head.details.toMap, Map("status" -> "Skipped", "reason" -> "no menu entry target available"))
    }
  }

  test("direct assignment skips fallback and keeps resource edit transient") {
    withFixture { root =>
      val assignment = MenuEntryAssignment("0xAAAA0001", entry.itemKind, entry.buttonClass, target,
        TgiKey(TgiKey.CohortType, 0x33333333, 0x44444444), Path.of("source.dat"), Sc4SubmenuProperties.ItemSubmenuParentId)
      val current = snapshot(root).copy(assignmentIndex = MenuAssignmentIndex(Vector(assignment), Vector.empty))
      verifyTarget(root, current, MenuEditDraft(current.assignmentIndex), fallback = false)
    }
  }

  test("fallback draft target keeps fallback timing before synthetic edit") {
    withFixture { root =>
      val current = snapshot(root)
      verifyTarget(root, current, MenuEditDraft(MenuAssignmentIndex.Empty).add("0xAAAA0001", entry), fallback = true)
    }
  }

  private def verifyTarget(root: Path, current: ch.jevans.sc4menu.workspace.MenuBuilderSnapshot,
      draft: MenuEditDraft, fallback: Boolean): Unit =
    val original = load(root)
    val recorder = PerformanceRecorder("resource")
    val calls = ArrayBuffer.empty[String]
    val shared = new PerformanceResourceEditPreviewScenario.Shared:
      def generatedLocatedButtons(edited: ManagedProjectLoad): Vector[LocatedSubmenuButton] =
        calls += "generated"
        assertEquals(recorder.report.spans.last.label, "resource edit managed project to draft")
        assertEquals(ManagedDisplayResourceEdits.fromProject(edited.project).size, 1)
        assertEquals(edited.path, original.path)
        Vector.empty
      def parentLabel(parentId: String): String =
        calls += "parent"
        assertEquals(recorder.report.spans.last.label, "resource edit export intent resolver")
        parentId
    PerformanceResourceEditPreviewScenario.run(current, original, draft, recorder, shared)
    val expected = Vector("resource edit managed project to draft", "resource edit entry export plan",
      "resource edit button export plan", "resource edit unmanaged baseline", "resource edit preview health",
      "resource edit export intent resolver", "resource edit export preview model")
    assertEquals(recorder.report.spans.map(_.label),
      (if fallback then Vector("resource edit fallback entry export plan") else Vector.empty) ++ expected)
    assertEquals(calls.headOption, Some("generated"))
    assertEquals(recorder.report.events.map(_.label), Vector("resource edit preview result"))
    val details = recorder.report.events.head.details.toMap
    assertEquals(details.keySet, Set("target", "entryTargets", "entryChanged", "resourceEdits", "health", "healthIssues", "previewRows"))
    assertEquals(details("target"), target.exemplarTgi.display)
    assertEquals(details("resourceEdits"), "1")
    assertEquals(original.project, ManagedMenuProject.empty("resource"))
    assert(!Files.exists(original.path))
    val stream = Files.list(root)
    try assertEquals(stream.iterator().asScala.toVector, Vector.empty)
    finally stream.close()

  private def load(root: Path): ManagedProjectLoad =
    ManagedProjectLoad(ManagedMenuProject.empty("resource"), root.resolve("project.properties"), false, Vector.empty)

  private def withFixture(body: Path => Unit): Unit =
    val root = Files.createTempDirectory("resource-preview-scenario-")
    try body(root)
    finally
      val stream = Files.walk(root)
      try stream.iterator().asScala.toVector.sortBy(_.getNameCount).reverse.foreach(Files.delete(_))
      finally stream.close()

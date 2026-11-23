package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.testing.SyntheticPng
import ch.jevans.sc4menu.dbpf.{DbpfIndexReader, ExemplarProperties}
import ch.jevans.sc4menu.managed.{
  ManagedButtonRemovalDisposition,
  ManagedChangeKind,
  ManagedChangeRemoval,
  ManagedChangeScope,
  ManagedDisplayResourceEdits,
  ManagedGeneratedMenuButtons,
  ManagedMenuChange,
  ManagedMenuOperation,
  ManagedMenuProject,
  ManagedOutputPlanProjection,
  ManagedProjectHealth,
  ManagedProjectHealthIssue,
  ManagedProjectHealthState,
  ManagedProjectLoad,
  ManagedProjectSession,
  ManagedProjectStore
}
import ch.jevans.sc4menu.model.{ItemButtonClass, ResourceKind, Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.resource.{
  DisplayResourceBinding,
  DisplayResourceEdit,
  DisplayResourceOwnerKind,
  DisplayResourcePlan,
  DisplayResourceTarget,
  DisplayTextField
}
import ch.jevans.sc4menu.testing.{SyntheticManagedWorkflowFixture, SyntheticManagedWorkflowSnapshot}

import java.nio.file.{Files, Path}
import java.time.Instant
import scala.jdk.CollectionConverters.*

class SyntheticManagedWorkflowMatrixSuite extends munit.FunSuite:
  test("implicit building copy, source removal, and reorder survive write, rescan, and reload") {
    withFixture("implicit") { fixture =>
      val initial = fixture.snapshot("implicit-initial")
      val source = activeVanilla(initial, fixture.implicitBuildingTgi)
      assertEquals(source.placement.source, VanillaMenuPlacementSource.OccupantGroups)
      val entry = entryRef(source.targetTgi, source.itemKind)
      val targetParent = fixture.parentIds.find(_ != source.parentId).getOrElse(fail("expected a second parent"))
      val draft =
        MenuEditDraft(initial.assignments)
          .copyPreservingSource(source.parentId, targetParent, entry)
          .remove(source.parentId, entry)
          .reorder(targetParent, Vector(entry), Set(entry), Vector(-401))
      val project = ManagedMenuProject.fromDraft("implicit-workflow", draft, "implicit-session", Instant.EPOCH)
      val load = persistAndReload(fixture, project)
      assertEquals(load.project.changes.map(_.operation.kind).toSet, Set(ManagedChangeKind.Copy, ManagedChangeKind.Remove, ManagedChangeKind.Reorder))

      val pending = plans(fixture, initial, load)
      assertEquals(pending.entryPlan.changedTargets.size, 1)
      assertEquals(pending.entryPlan.changedTargets.head.desiredParents, Vector(targetParent))
      assertEquals(pending.entryPlan.changedTargets.head.orderHints.map(_.order), Vector(-401))
      val output = writeManaged(fixture, pending)
      assert(DbpfIndexReader.readIndex(output).fold(diagnostic => fail(diagnostic.message), identity).count(ResourceKind.Cohort) >= 1)

      val rescanned = fixture.snapshot("implicit-rescanned")
      val satisfied = plans(fixture, rescanned, load)
      assertEquals(satisfied.entryPlan.changedTargets, Vector.empty)
      assert(rescanned.assignments.assignmentsForParent(targetParent).exists(_.targetTgi == entry.targetTgi))
      assert(!rescanned.assignments.assignmentsForParent(source.parentId).exists(_.targetTgi == entry.targetTgi))
      assertEquals(health(fixture, rescanned, load, satisfied).state, ManagedProjectHealthState.Current)
    }
  }

  test("direct DLL parent entry move replaces the implicit source and becomes Current") {
    withFixture("direct-dll") { fixture =>
      val initial = fixture.snapshot("direct-initial")
      val source = activeVanilla(initial, fixture.directDllEntryTgi)
      assertEquals(source.placement.source, VanillaMenuPlacementSource.ItemSubmenuParentId)
      assertEquals(source.sourcePropertyId, Sc4SubmenuProperties.ItemSubmenuParentId)
      val targetParent = fixture.parentIds.find(_ != source.parentId).getOrElse(fail("expected a second parent"))
      val entry = entryRef(source.targetTgi, source.itemKind, Some(ItemButtonClass.BuildingUnhiddenInSubmenu.id))
      val project =
        ManagedMenuProject.fromDraft(
          "direct-dll-workflow",
          MenuEditDraft(initial.assignments).move(source.parentId, targetParent, entry),
          "direct-session",
          Instant.EPOCH
        )
      val load = persistAndReload(fixture, project)
      val pending = plans(fixture, initial, load)
      assertEquals(pending.entryPlan.changedTargets.head.key.sourcePropertyId, Sc4SubmenuProperties.BuildingSubmenus)
      assertEquals(pending.entryPlan.changedTargets.head.removedParents, Vector(source.parentId))
      assertEquals(pending.entryPlan.changedTargets.head.addedParents, Vector(targetParent))
      writeManaged(fixture, pending)

      val rescanned = fixture.snapshot("direct-rescanned")
      val satisfied = plans(fixture, rescanned, load)
      assertEquals(satisfied.entryPlan.changedTargets, Vector.empty)
      assert(rescanned.assignments.assignmentsForParent(targetParent).exists(_.targetTgi == entry.targetTgi))
      assertEquals(health(fixture, rescanned, load, satisfied).state, ManagedProjectHealthState.Current)
    }
  }

  test("direct DLL parent entry copy preserves its source and adds the managed target") {
    withFixture("direct-dll-copy") { fixture =>
      val initial = fixture.snapshot("direct-copy-initial")
      val source = activeVanilla(initial, fixture.directDllEntryTgi)
      assertEquals(source.placement.source, VanillaMenuPlacementSource.ItemSubmenuParentId)
      val targetParent = fixture.parentIds.find(_ != source.parentId).getOrElse(fail("expected a second parent"))
      val entry = entryRef(source.targetTgi, source.itemKind, Some(ItemButtonClass.BuildingUnhiddenInSubmenu.id))
      val project =
        ManagedMenuProject.fromDraft(
          "direct-dll-copy-workflow",
          MenuEditDraft(initial.assignments).copyPreservingSource(source.parentId, targetParent, entry),
          "direct-copy-session",
          Instant.EPOCH
        )
      val load = persistAndReload(fixture, project)
      val pending = plans(fixture, initial, load)
      assertEquals(pending.entryPlan.changedTargets.head.addedParents, Vector(targetParent))
      assertEquals(pending.entryPlan.changedTargets.head.removedParents, Vector.empty)
      writeManaged(fixture, pending)

      val rescanned = fixture.snapshot("direct-copy-rescanned")
      val satisfied = plans(fixture, rescanned, load)
      assertEquals(satisfied.entryPlan.changedTargets, Vector.empty)
      assert(rescanned.assignments.assignmentsForParent(source.parentId).exists(_.targetTgi == entry.targetTgi))
      assert(rescanned.assignments.assignmentsForParent(targetParent).exists(_.targetTgi == entry.targetTgi))
      assertEquals(health(fixture, rescanned, load, satisfied).state, ManagedProjectHealthState.Current)
    }
  }

  test("third-party explicit patch move then changed copy-remove-reorder intent transitions Current, stale, Current") {
    withFixture("explicit") { fixture =>
      val initial = fixture.snapshot("explicit-initial")
      val original = initial.assignments.assignments.find(_.targetTgi == fixture.explicitPatchTargetTgi).getOrElse(fail("expected explicit patch"))
      val entry = MenuEntryRef(original.itemKind, original.target, original.buttonClass)
      val movedParent = fixture.parentIds.find(_ != original.parentId).getOrElse(fail("expected move target"))
      val movedProject =
        ManagedMenuProject.fromDraft(
          "explicit-workflow",
          MenuEditDraft(initial.assignments).move(original.parentId, movedParent, entry),
          "explicit-move",
          Instant.EPOCH
        )
      val movedLoad = persistAndReload(fixture, movedProject)
      writeManaged(fixture, plans(fixture, initial, movedLoad))

      val currentSnapshot = fixture.snapshot("explicit-current")
      val currentPlans = plans(fixture, currentSnapshot, movedLoad)
      assertEquals(currentPlans.entryPlan.changedTargets, Vector.empty)
      assertEquals(health(fixture, currentSnapshot, movedLoad, currentPlans).state, ManagedProjectHealthState.Current)

      val finalParent = fixture.parentIds.find(parent => parent != original.parentId && parent != movedParent).getOrElse(fail("expected third parent"))
      val changedDraft =
        MenuEditDraft(currentSnapshot.assignments)
          .copyPreservingSource(movedParent, finalParent, entry)
          .remove(movedParent, entry)
          .reorder(finalParent, Vector(entry), Set(entry), Vector(-777))
      val changedProject = ManagedMenuProject.fromDraft("explicit-workflow", changedDraft, "explicit-change", Instant.EPOCH.plusSeconds(1))
      val changedLoad = persistAndReload(fixture, changedProject)
      val stalePlans = plans(fixture, currentSnapshot, changedLoad)
      assertEquals(changedLoad.project.changes.map(_.operation.kind).toSet, Set(ManagedChangeKind.Copy, ManagedChangeKind.Remove, ManagedChangeKind.Reorder))
      assertEquals(health(fixture, currentSnapshot, changedLoad, stalePlans).state, ManagedProjectHealthState.OutputStale)

      writeManaged(fixture, stalePlans)
      val rebuilt = fixture.snapshot("explicit-rebuilt")
      val rebuiltPlans = plans(fixture, rebuilt, changedLoad)
      assertEquals(rebuiltPlans.entryPlan.changedTargets, Vector.empty)
      assert(rebuilt.assignments.assignmentsForParent(finalParent).exists(_.targetTgi == entry.targetTgi))
      assertEquals(health(fixture, rebuilt, changedLoad, rebuiltPlans).state, ManagedProjectHealthState.Current)
    }
  }

  test("removing an autosaved counter-move restores ownership of already-written managed output") {
    withFixture("managed-counter-move-removal") { fixture =>
      val initial = fixture.snapshot("managed-counter-initial")
      val original = initial.assignments.assignments.find(_.targetTgi == fixture.explicitPatchTargetTgi).getOrElse(fail("expected explicit patch"))
      val entry = MenuEntryRef(original.itemKind, original.target, original.buttonClass)
      val managedParent = fixture.parentIds.find(_ != original.parentId).getOrElse(fail("expected managed parent"))
      val writtenProject =
        ManagedMenuProject.fromDraft(
          "managed-counter-move-removal",
          MenuEditDraft(initial.assignments).move(original.parentId, managedParent, entry),
          "written-move",
          Instant.EPOCH
        )
      val writtenLoad = persistAndReload(fixture, writtenProject)
      writeManaged(fixture, plans(fixture, initial, writtenLoad))

      val writtenSnapshot = fixture.snapshot("managed-counter-written")
      val writtenPlans = plans(fixture, writtenSnapshot, writtenLoad)
      assertEquals(writtenPlans.entryPlan.changedTargets, Vector.empty)
      assertEquals(health(fixture, writtenSnapshot, writtenLoad, writtenPlans).state, ManagedProjectHealthState.Current)

      val session = ManagedProjectSession(() => fixture.outputFolder, sessionId = "counter-move")
      session.set(writtenLoad)
      val counterMove = MenuEditDraft(writtenSnapshot.assignments).move(managedParent, original.parentId, entry)
      val counterLoad = session.saveDraft(counterMove).fold(fail(_), identity)
      assertEquals(counterLoad.project.changes, Vector.empty)
      assert(counterLoad.project.draftOverlay.nonEmpty)
      val counterPlans = plans(fixture, writtenSnapshot, counterLoad)
      val counterHealth = health(fixture, writtenSnapshot, counterLoad, counterPlans)
      assertEquals(counterHealth.state, ManagedProjectHealthState.OutputStale)
      assert(!counterHealth.issues.exists(_.isInstanceOf[ManagedProjectHealthIssue.ExtraOutputTargets]))

      val removal = ManagedChangeRemoval(ManagedChangeScope.Entry(entry), Set(ManagedChangeKind.Move))
      val removalResult = session.removeChanges(removal, counterMove, replaceCurrentSession = true).fold(fail(_), identity)
      val restoredLoad = session.current.getOrElse(fail("expected restored project load"))
      assertEquals(removalResult.removedChanges.map(_.operation), Vector(ManagedMenuOperation.MoveAssignment(managedParent, original.parentId, entry)))
      assertEquals(restoredLoad.project.changes.map(_.operation), writtenLoad.project.changes.map(_.operation))
      assertEquals(restoredLoad.project.draftOverlay, None)

      val restoredPlans = plans(fixture, writtenSnapshot, restoredLoad)
      val restoredHealth = health(fixture, writtenSnapshot, restoredLoad, restoredPlans)
      assertEquals(restoredPlans.entryPlan.changedTargets, Vector.empty)
      assertEquals(restoredHealth.state, ManagedProjectHealthState.Current)
      assert(!restoredHealth.issues.exists(_.isInstanceOf[ManagedProjectHealthIssue.ExtraOutputTargets]))
    }
  }

  test("writing an autosaved counter-move rebuilds the unmanaged baseline without residue") {
    withFixture("managed-counter-move-write") { fixture =>
      val initial = fixture.snapshot("managed-counter-write-initial")
      val original = initial.assignments.assignments.find(_.targetTgi == fixture.explicitPatchTargetTgi).getOrElse(fail("expected explicit patch"))
      val entry = MenuEntryRef(original.itemKind, original.target, original.buttonClass)
      val managedParent = fixture.parentIds.find(_ != original.parentId).getOrElse(fail("expected managed parent"))
      val writtenProject = ManagedMenuProject.fromDraft(
        "managed-counter-move-write",
        MenuEditDraft(initial.assignments).move(original.parentId, managedParent, entry),
        "written-move",
        Instant.EPOCH
      )
      val writtenLoad = persistAndReload(fixture, writtenProject)
      writeManaged(fixture, plans(fixture, initial, writtenLoad))

      val writtenSnapshot = fixture.snapshot("managed-counter-write-written")
      val session = ManagedProjectSession(() => fixture.outputFolder, sessionId = "counter-move-write")
      session.set(writtenLoad)
      val counterMove = MenuEditDraft(writtenSnapshot.assignments).move(managedParent, original.parentId, entry)
      val counterLoad = session.saveDraft(counterMove).fold(fail(_), identity)
      val projection = ManagedOutputPlanProjection.build(
        project = counterLoad.project,
        submenuFacts = writtenSnapshot.metadata.submenuFacts,
        outputFolder = fixture.outputFolder,
        pluginsFolder = fixture.pluginsFolder,
        implicitEntries = Some(writtenSnapshot.vanillaEntries)
      )

      assertEquals(projection.entryPlan.targets, Vector.empty)
      assertEquals(projection.buttonPlan.targets, Vector.empty)
      val output = writeManaged(
        fixture,
        WorkflowPlans(projection.entryPlan, projection.buttonPlan, DisplayResourcePlan.Empty, Vector.empty)
      )
      val committedLoad = session.saveAfterExport(output, counterMove, replaceCurrentSession = true).fold(fail(_), identity)
      assertEquals(committedLoad.project.changes, Vector.empty)
      assertEquals(committedLoad.project.draftOverlay, None)

      val rebuilt = fixture.snapshot("managed-counter-write-rebuilt")
      assert(rebuilt.assignments.assignmentsForParent(original.parentId).exists(_.targetTgi == entry.targetTgi))
      assert(!rebuilt.assignments.assignmentsForParent(managedParent).exists(_.targetTgi == entry.targetTgi))
      val rebuiltPlans = plans(fixture, rebuilt, committedLoad)
      val rebuiltHealth = health(fixture, rebuilt, committedLoad, rebuiltPlans)
      assertEquals(rebuiltHealth.state, ManagedProjectHealthState.NoManagedChanges)
      assert(!rebuiltHealth.issues.exists(_.isInstanceOf[ManagedProjectHealthIssue.ExtraOutputTargets]))
    }
  }

  test("counter-move recreates a managed source after the original explicit patch disappears") {
    withFixture("managed-counter-move-missing-source") { fixture =>
      val initial = fixture.snapshot("managed-counter-missing-initial")
      val original = initial.assignments.assignments.find(_.targetTgi == fixture.explicitPatchTargetTgi).getOrElse(fail("expected explicit patch"))
      val entry = MenuEntryRef(original.itemKind, original.target, original.buttonClass)
      val managedParent = fixture.parentIds.find(_ != original.parentId).getOrElse(fail("expected managed parent"))
      val writtenProject = ManagedMenuProject.fromDraft(
        "managed-counter-move-missing-source",
        MenuEditDraft(initial.assignments).move(original.parentId, managedParent, entry),
        "written-move",
        Instant.EPOCH
      )
      val writtenLoad = persistAndReload(fixture, writtenProject)
      writeManaged(fixture, plans(fixture, initial, writtenLoad))

      val sourcePatch = fixture.pluginsFolder.resolve("430-synthetic-workflows/third-party-patch.dat")
      Files.move(sourcePatch, sourcePatch.resolveSibling("third-party-patch.dat.disabled"))
      val sourceAbsent = fixture.snapshot("managed-counter-missing-source-absent")
      assert(sourceAbsent.assignments.assignmentsForParent(managedParent).exists(_.targetTgi == entry.targetTgi))
      assert(!sourceAbsent.assignments.assignmentsForParent(original.parentId).exists(_.targetTgi == entry.targetTgi))

      val session = ManagedProjectSession(() => fixture.outputFolder, sessionId = "counter-move-missing-source")
      session.set(writtenLoad)
      val counterMove = MenuEditDraft(sourceAbsent.assignments).move(managedParent, original.parentId, entry)
      val counterLoad = session.saveDraft(counterMove).fold(fail(_), identity)
      val counterPlans = plans(fixture, sourceAbsent, counterLoad)
      val projection = counterPlans.outputProjection.getOrElse(fail("expected reversible output projection"))
      assert(projection.requiresReversibleProvenance)
      assertEquals(
        projection.entryPlan.changedTargets.find(_.key.target.exemplarTgi == entry.targetTgi).map(_.desiredParents),
        Some(Vector(original.parentId))
      )
      val pendingHealth = health(fixture, sourceAbsent, counterLoad, counterPlans)
      assertEquals(pendingHealth.state, ManagedProjectHealthState.OutputStale)
      assert(!pendingHealth.issues.exists(_.isInstanceOf[ManagedProjectHealthIssue.ExtraOutputTargets]))

      val output = writeManaged(fixture, counterPlans)
      val committedLoad = session
        .saveAfterExport(
          output,
          counterMove,
          replaceCurrentSession = true,
          preserveDraftOverlay = projection.requiresReversibleProvenance
        )
        .fold(fail(_), identity)
      assertEquals(committedLoad.project.changes, Vector.empty)
      assert(committedLoad.project.draftOverlay.nonEmpty)

      val rebuilt = fixture.snapshot("managed-counter-missing-rebuilt")
      assert(rebuilt.assignments.assignmentsForParent(original.parentId).exists(_.targetTgi == entry.targetTgi))
      assert(!rebuilt.assignments.assignmentsForParent(managedParent).exists(_.targetTgi == entry.targetTgi))
      val rebuiltPlans = plans(fixture, rebuilt, committedLoad)
      val rebuiltHealth = health(fixture, rebuilt, committedLoad, rebuiltPlans)
      assertEquals(rebuiltPlans.entryPlan.changedTargets, Vector.empty)
      assertEquals(rebuiltHealth.state, ManagedProjectHealthState.Current)
      assert(!rebuiltHealth.issues.exists(_.isInstanceOf[ManagedProjectHealthIssue.ExtraOutputTargets]))
    }
  }

  test("removing a move adopted from genuinely unowned generated output leaves rebuildable residue until write") {
    withFixture("stale-move-removal") { fixture =>
      val initial = fixture.snapshot("stale-move-initial")
      val original = initial.assignments.assignments.find(_.targetTgi == fixture.explicitPatchTargetTgi).getOrElse(fail("expected explicit patch"))
      val entry = MenuEntryRef(original.itemKind, original.target, original.buttonClass)
      val residueParent = fixture.parentIds.find(_ != original.parentId).getOrElse(fail("expected residue parent"))
      val stagedParent = fixture.parentIds.find(parent => parent != original.parentId && parent != residueParent).getOrElse(fail("expected staged parent"))

      val writtenProject =
        ManagedMenuProject.fromDraft(
          "stale-move-removal",
          MenuEditDraft(initial.assignments).move(original.parentId, residueParent, entry),
          "written-move",
          Instant.EPOCH
        )
      val writtenLoad = persistAndReload(fixture, writtenProject)
      writeManaged(fixture, plans(fixture, initial, writtenLoad))

      val residueSnapshot = fixture.snapshot("stale-move-residue")
      val writtenPlans = plans(fixture, residueSnapshot, writtenLoad)
      assertEquals(writtenPlans.entryPlan.changedTargets, Vector.empty)
      assertEquals(health(fixture, residueSnapshot, writtenLoad, writtenPlans).state, ManagedProjectHealthState.Current)

      val unownedProject =
        ManagedMenuProject
          .empty("stale-move-removal")
          .withDefaultExportSet(outputFileName = ManagedMenuProject.DefaultOutputFileName)
      val unownedLoad = persistAndReload(fixture, unownedProject)
      val unownedPlans = plans(fixture, residueSnapshot, unownedLoad)
      val unownedHealth = health(fixture, residueSnapshot, unownedLoad, unownedPlans)
      assertEquals(
        unownedHealth.issues.collect { case issue @ ManagedProjectHealthIssue.ExtraOutputTargets(_) => issue },
        Vector(ManagedProjectHealthIssue.ExtraOutputTargets(1))
      )

      val stagedDraft = MenuEditDraft(residueSnapshot.assignments).move(residueParent, stagedParent, entry)
      val stagedProject = ManagedMenuProject.fromDraft("stale-move-removal", stagedDraft, "staged-move", Instant.EPOCH.plusSeconds(1))
      val stagedLoad = persistAndReload(fixture, stagedProject)
      val stagedPlans = plans(fixture, residueSnapshot, stagedLoad)
      val stagedHealth = health(fixture, residueSnapshot, stagedLoad, stagedPlans)
      assertEquals(stagedPlans.entryPlan.changedTargets.map(_.desiredParents), Vector(Vector(stagedParent)))
      assert(!stagedHealth.issues.exists(_.isInstanceOf[ManagedProjectHealthIssue.ExtraOutputTargets]))

      val session = ManagedProjectSession(() => fixture.outputFolder, sessionId = "staged-move")
      session.set(stagedLoad)
      val removal = ManagedChangeRemoval(ManagedChangeScope.Entry(entry), Set(ManagedChangeKind.Move))
      val removalResult = session.removeChanges(removal, stagedDraft, replaceCurrentSession = false).fold(fail(_), identity)
      val removedLoad = session.current.getOrElse(fail("expected removed project load"))
      assertEquals(removalResult.removedChanges.map(_.operation.kind), Vector(ManagedChangeKind.Move))
      assertEquals(removedLoad.project.changes, Vector.empty)

      val removedPlans = plans(fixture, residueSnapshot, removedLoad)
      val removedHealth = health(fixture, residueSnapshot, removedLoad, removedPlans)
      assertEquals(removedPlans.entryPlan.changedTargets, Vector.empty)
      assertEquals(removedHealth.pendingTargetCount, 0)
      assertEquals(removedHealth.state, ManagedProjectHealthState.OutputStale)
      assertEquals(
        removedHealth.issues.collect { case issue @ ManagedProjectHealthIssue.ExtraOutputTargets(_) => issue },
        Vector(ManagedProjectHealthIssue.ExtraOutputTargets(1))
      )
      assert(removedHealth.canRebuildOutput)

      val output = writeManaged(fixture, removedPlans)
      val cleanSnapshot = fixture.snapshot("stale-move-clean")
      val cleanPlans = plans(fixture, cleanSnapshot, removedLoad)
      assertEquals(DbpfIndexReader.readIndex(output).fold(diagnostic => fail(diagnostic.message), identity).entries, Vector.empty)
      assertEquals(health(fixture, cleanSnapshot, removedLoad, cleanPlans).state, ManagedProjectHealthState.NoManagedChanges)
    }
  }

  test("entry display name and icon edit persists, writes exact resources, rescans, and becomes Current") {
    withFixture("entry-display") { fixture =>
      val initial = fixture.snapshot("display-initial")
      val source = displayResourceSource(initial)
      val binding = displayBinding(source)
      val editedName = "Synthetic Building Edited"
      val editedIcon = SyntheticPng.bytes(176, 44, 0xff2f8f6f).toVector
      val project =
        ManagedMenuProject
          .empty("display-workflow")
          .withDisplayResourceEdit(
            DisplayResourceTarget(DisplayResourceOwnerKind.Entry, source.targetTgi, Some("Synthetic Building")),
            binding,
            Vector(
              DisplayResourceEdit.Text(DisplayTextField.Name, editedName),
              DisplayResourceEdit.IconPng(editedIcon)
            ),
            "display-session",
            Instant.EPOCH
          )
      val load = persistAndReload(fixture, project)
      val pending = plans(fixture, initial, load)
      assertEquals(pending.resourcePlan.ltexts.map(_.text), Vector(editedName))
      assertEquals(pending.resourcePlan.pngs.map(_.bytes.toVector), Vector(editedIcon))
      val output = writeManaged(fixture, pending)
      val texts = DbpfIndexReader.readLTexts(output, binding.nameKey.toSet).fold(diagnostic => fail(diagnostic.message), identity)
      assertEquals(texts.map(_.text), Vector(editedName))

      val rescanned = fixture.snapshot("display-rescanned")
      val satisfied = plans(fixture, rescanned, load)
      assertEquals(satisfied.entryPlan.changedTargets, Vector.empty)
      assertEquals(health(fixture, rescanned, load, satisfied).state, ManagedProjectHealthState.Current)
    }
  }

  test("generated button create, move, display edit, and removal survive complete managed lifecycles") {
    withFixture("generated-button") { fixture =>
      val initial = fixture.snapshot("button-initial")
      val sourceParent = fixture.parentIds.head
      val targetParent = fixture.parentIds(1)
      val button =
        GeneratedMenuButton.allocate(
          GeneratedMenuButtonSpec(
            name = "Synthetic Managed Button",
            description = "Created by the synthetic workflow matrix",
            parentId = parseU32(sourceParent),
            itemOrder = -900,
            iconPng = SyntheticPng.bytes(GeneratedMenuButton.IconStripWidth, GeneratedMenuButton.IconStripHeight, 0xff315f9f).toVector,
            seed = Some("synthetic-managed-workflow-button")
          ),
          GeneratedMenuButtonReservations()
        )
      val buttonRef = MenuButtonRef(button.entryTgi)
      val buttonDraft = MenuEditDraft(initial.assignments).moveButton(sourceParent, targetParent, buttonRef)
      val buttonBinding =
        DisplayResourceBinding(
          button.entryTgi,
          nameKey = Some(button.nameTgi),
          descriptionKey = Some(button.descriptionTgi),
          iconInstanceId = Some(button.id)
        )
      val editedName = "Synthetic Managed Button Edited"
      val editedIcon = SyntheticPng.bytes(176, 44, 0xff9f4f5f).toVector
      val project =
        ManagedMenuProject
          .fromDraft("button-workflow", buttonDraft, "button-move", Instant.EPOCH)
          .withGeneratedButton(button, "button-create", Instant.EPOCH)
          .withDisplayResourceEdit(
            DisplayResourceTarget(DisplayResourceOwnerKind.MenuButton, button.entryTgi, Some(button.spec.name)),
            buttonBinding,
            Vector(DisplayResourceEdit.Text(DisplayTextField.Name, editedName), DisplayResourceEdit.IconPng(editedIcon)),
            "button-edit",
            Instant.EPOCH.plusSeconds(1)
          )
      val load = persistAndReload(fixture, project)
      val pending = plans(fixture, initial, load)
      assertEquals(pending.generatedButtons.map(_.entryTgi), Vector(button.entryTgi))
      assertEquals(pending.buttonPlan.changedTargets.map(_.desiredParentId), Vector(Some(targetParent)))
      assert(pending.resourcePlan.ltexts.exists(_.text == editedName))
      val output = writeManaged(fixture, pending)
      val outputIndex = DbpfIndexReader.readIndex(output).fold(diagnostic => fail(diagnostic.message), identity)
      assertEquals(outputIndex.count(ResourceKind.Exemplar), 1)
      assert(outputIndex.count(ResourceKind.LText) >= 3)
      assert(outputIndex.count(ResourceKind.PngImage) >= 2)

      val rescanned = fixture.snapshot("button-rescanned")
      val satisfied = plans(fixture, rescanned, load)
      assertEquals(satisfied.buttonPlan.changedTargets, Vector.empty)
      assert(rescanned.topology.childrenOf(targetParent).exists(_.definition.entryTgi == button.entryTgi))
      assertEquals(health(fixture, rescanned, load, satisfied).state, ManagedProjectHealthState.Current)

      val removedProject =
        load.project
          .removeCreatedButton(buttonRef, ManagedButtonRemovalDisposition.RemoveContainedChanges, Instant.EPOCH.plusSeconds(2))
          .project
      val removedLoad = persistAndReload(fixture, removedProject)
      assertEquals(removedLoad.project.changes, Vector.empty)
      val removalPlans = plans(fixture, rescanned, removedLoad)
      writeManaged(fixture, removalPlans)
      val removedSnapshot = fixture.snapshot("button-removed")
      val cleanPlans = plans(fixture, removedSnapshot, removedLoad)
      assertEquals(DbpfIndexReader.readIndex(output).fold(diagnostic => fail(diagnostic.message), identity).entries, Vector.empty)
      assert(!removedSnapshot.topology.buttons.exists(_.definition.entryTgi == button.entryTgi))
      assertEquals(health(fixture, removedSnapshot, removedLoad, cleanPlans).state, ManagedProjectHealthState.NoManagedChanges)
    }
  }

  test("invalid relationship and resource combinations fail closed") {
    withFixture("guards") { fixture =>
      val snapshot = fixture.snapshot("guards-initial")
      val implicitSource = activeVanilla(snapshot, fixture.implicitBuildingTgi)
      val implicitEntry = entryRef(implicitSource.targetTgi, implicitSource.itemKind)
      val implicitBase = MenuExportBaseState.fromIndexAndImplicitEntries(snapshot.assignments, snapshot.vanillaEntries)
      val removalPlan = MenuExportPlan.fromDraft(MenuEditDraft(snapshot.assignments).remove(implicitSource.parentId, implicitEntry), implicitBase)
      val removalIssues = MenuExportWriter.validate(removalPlan, MenuExportWriteOptions(scope = MenuExportWriteScope.ManagedOutput))
      assert(removalIssues.exists(_.isInstanceOf[MenuExportWriteIssue.ClearAllParentsUnsupported]))

      val floraEntry = MenuEntryRef(PatchedItemKind.Flora, PatchTargetReference(0x6f200001, 0x7f200001))
      val floraDraft = MenuEditDraft(MenuAssignmentIndex.Empty).copyPreservingSource(fixture.parentIds.head, fixture.parentIds(1), floraEntry)
      val floraIssues = MenuExportWriter.validate(MenuExportPlan.fromDraft(floraDraft), MenuExportWriteOptions(scope = MenuExportWriteScope.ManagedOutput))
      assert(floraIssues.exists(_.isInstanceOf[MenuExportWriteIssue.FloraCycleExpansionRequired]))

      assert(snapshot.vanillaEntries.blockedEntries.exists(_.targetTgi == fixture.blockedBuildingTgi))
      assert(!snapshot.vanillaEntries.entries.exists(_.targetTgi == fixture.blockedBuildingTgi))
      val unresolved = PatchTargetResolver.resolveAssignments(snapshot.assignments.assignments, snapshot.metadata.pluginTgiIndex)
      assert(unresolved.targets.exists(target => target.targetTgi == fixture.notInstalledTargetTgi && target.isNotInstalled))
      assert(unresolved.cleanupCandidates.exists(_.targetTgi == fixture.notInstalledTargetTgi))

      val firstResourceTarget = displayResourceSource(snapshot)
      val sharedNameKey = displayBinding(firstResourceTarget).nameKey.getOrElse(fail("expected name key"))
      val secondTarget = snapshot.vanillaEntries.entries.find(_.targetTgi != firstResourceTarget.targetTgi).getOrElse(fail("expected second target"))
      def conflictChange(id: String, target: TgiKey, text: String): ManagedMenuChange =
        ManagedMenuChange(
          id,
          ManagedMenuOperation.EditDisplayResources(
            DisplayResourceTarget(DisplayResourceOwnerKind.Entry, target, Some(id)),
            DisplayResourceBinding(target, nameKey = Some(sharedNameKey)),
            Vector(DisplayResourceEdit.Text(DisplayTextField.Name, text))
          )
        )
      val conflictProject =
        ManagedMenuProject(
          ManagedMenuProject.SchemaVersion,
          "conflict-workflow",
          Vector(
            conflictChange("first", firstResourceTarget.targetTgi, "First value"),
            conflictChange("second", secondTarget.targetTgi, "Second value")
          ),
          Vector.empty
        ).withDefaultExportSet()
      val conflictLoad = persistAndReload(fixture, conflictProject)
      val conflictPlans = plans(fixture, snapshot, conflictLoad)
      assertEquals(conflictPlans.resourcePlan.conflicts.size, 1)
      val output = fixture.outputFolder.resolve(ManagedMenuProject.DefaultOutputFileName)
      Files.writeString(output, "preserve me")
      val failure =
        MenuExportWriter
          .write(
            conflictPlans.entryPlan,
            output,
            MenuExportWriteOptions(scope = MenuExportWriteScope.ManagedOutput),
            resourcePlan = conflictPlans.resourcePlan
          )
          .left
          .getOrElse(fail("expected resource conflict to block output"))
      assert(failure.issues.exists(_.isInstanceOf[MenuExportWriteIssue.ConflictingDisplayResource]))
      assertEquals(Files.readString(output), "preserve me")
      val conflictHealth = health(fixture, snapshot, conflictLoad, conflictPlans)
      assertEquals(conflictHealth.state, ManagedProjectHealthState.NeedsAttention)
      assert(conflictHealth.issues.exists(_.isInstanceOf[ManagedProjectHealthIssue.ConflictingDisplayResources]))
    }
  }

  private final case class WorkflowPlans(
      entryPlan: MenuExportPlan,
      buttonPlan: MenuButtonExportPlan,
      resourcePlan: DisplayResourcePlan,
      generatedButtons: Vector[GeneratedMenuButton],
      outputProjection: Option[ManagedOutputPlanProjection] = None
  ):
    def outputEntryPlan: MenuExportPlan = outputProjection.map(_.entryPlan).getOrElse(entryPlan)
    def outputButtonPlan: MenuButtonExportPlan = outputProjection.map(_.buttonPlan).getOrElse(buttonPlan)

  private def plans(
      fixture: SyntheticManagedWorkflowFixture,
      snapshot: SyntheticManagedWorkflowSnapshot,
      load: ManagedProjectLoad
  ): WorkflowPlans =
    val draft = load.project.toReversibleDraft(snapshot.assignments)
    val baseState = MenuExportBaseState.fromIndexAndImplicitEntries(snapshot.assignments, snapshot.vanillaEntries)
    val generated = ManagedGeneratedMenuButtons.fromProject(load.project)
    val outputRelative = fixture.pluginsFolder.relativize(fixture.outputFolder.resolve(ManagedMenuProject.DefaultOutputFileName))
    val entryPlan = MenuExportPlan.fromDraft(draft, baseState)
    val buttonPlan = MenuButtonExportPlan.fromDraft(snapshot.topology, draft, generated.map(_.located(outputRelative)))
    val outputProjection = load.project.draftOverlay.map(_ =>
      ManagedOutputPlanProjection.build(
        project = load.project,
        submenuFacts = snapshot.metadata.submenuFacts,
        outputFolder = fixture.outputFolder,
        pluginsFolder = fixture.pluginsFolder,
        implicitEntries = Some(snapshot.vanillaEntries),
        extraButtons = generated.map(_.located(outputRelative)),
        displayEntryPlan = Some(entryPlan),
        displayButtonPlan = Some(buttonPlan),
        floraCycleIndex = Some(snapshot.metadata.floraCycleIndex)
      )
    )
    WorkflowPlans(
      entryPlan = entryPlan,
      buttonPlan = buttonPlan,
      resourcePlan = ManagedDisplayResourceEdits.toPlan(ManagedDisplayResourceEdits.fromProject(load.project)),
      generatedButtons = generated.map(_.button),
      outputProjection = outputProjection
    )

  private def writeManaged(fixture: SyntheticManagedWorkflowFixture, plans: WorkflowPlans): Path =
    val output = fixture.outputFolder.resolve(ManagedMenuProject.DefaultOutputFileName)
    MenuExportWriter
      .write(
        plans.outputEntryPlan,
        output,
        MenuExportWriteOptions(
          floraCycleIndex = Some(FloraCycleIndex.Empty),
          scope = MenuExportWriteScope.ManagedOutput
        ),
        resourcePlan = plans.resourcePlan,
        buttonPlan = plans.outputButtonPlan,
        generatedButtons = plans.generatedButtons
      )
      .fold(failure => fail(failure.messages.mkString("; ")), _ => ())
    DbpfIndexReader.readIndex(output).fold(diagnostic => fail(diagnostic.message), _ => ())
    output

  private def health(
      fixture: SyntheticManagedWorkflowFixture,
      snapshot: SyntheticManagedWorkflowSnapshot,
      load: ManagedProjectLoad,
      plans: WorkflowPlans
  ): ManagedProjectHealth =
    ManagedProjectHealth.evaluate(
      Some(load),
      snapshot.assignments,
      plans.entryPlan,
      fixture.outputFolder,
      fixture.pluginsFolder,
      floraCycleIndex = Some(snapshot.metadata.floraCycleIndex),
      resourceIndex = Some(snapshot.metadata.pluginTgiIndex),
      buttonPlan = plans.buttonPlan,
      managedOutputPlan = plans.outputProjection.map(_.entryPlan),
      managedOutputButtonPlan = plans.outputProjection.map(_.buttonPlan),
      explainedRetiredKeys = plans.outputProjection.map(_.explainedRetiredKeys).getOrElse(Set.empty)
    )

  private def persistAndReload(
      fixture: SyntheticManagedWorkflowFixture,
      project: ManagedMenuProject
  ): ManagedProjectLoad =
    val path = ManagedProjectStore.defaultPath(fixture.outputFolder)
    ManagedProjectStore.save(project, path).fold(fail(_), _ => ())
    ManagedProjectLoad(
      ManagedProjectStore.load(path).fold(fail(_), identity),
      path,
      existed = true,
      diagnostics = Vector.empty
    )

  private def activeVanilla(snapshot: SyntheticManagedWorkflowSnapshot, target: TgiKey): VanillaMenuEntry =
    snapshot.vanillaEntries.entries.find(_.targetTgi == target).getOrElse(fail(s"expected active vanilla entry ${target.display}"))

  private def displayResourceSource(snapshot: SyntheticManagedWorkflowSnapshot): VanillaMenuEntry =
    snapshot.vanillaEntries.entries
      .find(entry => displayBinding(entry).nameKey.nonEmpty && displayBinding(entry).iconInstanceId.nonEmpty)
      .getOrElse(fail("expected a synthetic entry with existing name and icon bindings"))

  private def entryRef(target: TgiKey, kind: PatchedItemKind, buttonClass: Option[Int] = None): MenuEntryRef =
    MenuEntryRef(kind, PatchTargetReference(target.gid, target.iid), buttonClass)

  private def displayBinding(entry: VanillaMenuEntry): DisplayResourceBinding =
    def values(propertyId: Int): Vector[Int] =
      entry.displayProperties.get(propertyId).toVector.flatMap(ExemplarProperties.values).flatMap(ExemplarProperties.parseU32)
    def textKey(propertyId: Int): Option[TgiKey] =
      values(propertyId) match
        case Vector(tid, gid, iid, _*) => Some(TgiKey(tid, gid, iid))
        case _                         => None
    DisplayResourceBinding(
      targetTgi = entry.targetTgi,
      nameKey = textKey(Sc4SubmenuProperties.UserVisibleNameKey),
      descriptionKey = textKey(Sc4SubmenuProperties.ItemDescriptionKey),
      iconInstanceId = values(Sc4SubmenuProperties.ItemIcon).headOption
    )

  private def parseU32(value: String): Int =
    ch.jevans.sc4menu.model.Hex.parseU32(value).fold(fail(_), identity)

  private def withFixture(name: String)(test: SyntheticManagedWorkflowFixture => Unit): Unit =
    val root = Files.createTempDirectory(s"sc4-managed-workflow-$name")
    try
      val fixture = SyntheticManagedWorkflowFixture.create(root.resolve("fixture")).fold(fail(_), identity)
      test(fixture)
    finally deleteRecursively(root)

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
end SyntheticManagedWorkflowMatrixSuite

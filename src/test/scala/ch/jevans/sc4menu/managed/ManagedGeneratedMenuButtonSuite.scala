package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.testing.SyntheticPng

import ch.jevans.sc4menu.dbpf.{DbpfIndexReader, DbpfPackageWriter, DbpfWritableEntry}
import ch.jevans.sc4menu.managed.{
  ManagedChangeMetadata,
  ManagedExportSet,
  ManagedGeneratedMenuButtons,
  ManagedMenuChange,
  ManagedMenuOperation,
  ManagedMenuProject,
  ManagedProjectHealth,
  ManagedProjectHealthIssue,
  ManagedProjectHealthState,
  ManagedProjectLoad,
  ManagedProjectStore
}
import ch.jevans.sc4menu.menu.{GeneratedMenuButton, GeneratedMenuButtonReservations, GeneratedMenuButtonSpec, MenuAssignmentIndex, MenuExportPlan, MenuExportWriteScope, MenuExportWriter}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.ui.ExportPreviewModel

import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

class ManagedGeneratedMenuButtonSuite extends munit.FunSuite:
  test("managed project store round-trips generated submenu button creation") {
    val root = Files.createTempDirectory("sc4-managed-generated-button")
    val path = root.resolve(ManagedProjectStore.FileName)
    try
      val button = generatedButton("Created Button")
      val project = projectWith(button, outputFileName = "generated.dat")

      assertEquals(ManagedProjectStore.save(project, path), Right(()))
      val loaded = ManagedProjectStore.load(path).fold(fail(_), identity)

      assertEquals(loaded.schemaVersion, ManagedMenuProject.SchemaVersion)
      assertEquals(ManagedGeneratedMenuButtons.fromProject(loaded).map(_.button), Vector(button))
    finally
      Files.deleteIfExists(path)
      Files.deleteIfExists(root)
  }

  test("DBPF writer includes generated button exemplar, text, and icon output") {
    val output = Files.createTempDirectory("sc4-managed-generated-button").resolve("generated.dat")
    val button = generatedButton("Created Button")

    val result =
      MenuExportWriter
        .write(
          emptyPlan,
          output,
          options = ch.jevans.sc4menu.menu.MenuExportWriteOptions(scope = MenuExportWriteScope.ManagedOutput),
          generatedButtons = Vector(button)
        )
        .fold(failure => fail(failure.messages.mkString("; ")), identity)

    assertEquals(result.resourceCount, 3)
    assertEquals(result.generatedButtonCount, 1)
    assertEquals(result.generatedAliasCount, 0)
    val index = DbpfIndexReader.readIndex(output).fold(diagnostic => fail(diagnostic.message), identity)
    assertEquals(index.entries.map(_.tgi).toSet, GeneratedMenuButton.generatedTgis(button.id).toSet)
  }

  test("DBPF writer rejects malformed generated button PNG data without replacing output") {
    val root = Files.createTempDirectory("sc4-managed-generated-button")
    val output = root.resolve("generated.dat")
    try
      Files.writeString(output, "existing output")
      val base = generatedButton("Broken Button")
      val button = base.copy(spec = base.spec.copy(iconPng = Vector(1, 2, 3)))

      val failure =
        MenuExportWriter
          .write(
            emptyPlan,
            output,
            options = ch.jevans.sc4menu.menu.MenuExportWriteOptions(scope = MenuExportWriteScope.ManagedOutput),
            generatedButtons = Vector(button)
          )
          .left
          .getOrElse(fail("expected invalid generated button icon to block output"))

      assert(failure.issues.exists(_.isInstanceOf[ch.jevans.sc4menu.menu.MenuExportWriteIssue.InvalidGeneratedButtonIcon]))
      assertEquals(Files.readString(output), "existing output")
    finally deleteRecursively(root)
  }

  test("DBPF writer rejects decoded generated button PNGs with noncanonical dimensions") {
    val button = generatedButton("Small Button")
    val invalid = button.copy(spec = button.spec.copy(iconPng = SyntheticPng.bytes(1, 1).toVector))

    val issues =
      MenuExportWriter.validate(
        emptyPlan,
        options = ch.jevans.sc4menu.menu.MenuExportWriteOptions(scope = MenuExportWriteScope.ManagedOutput),
        generatedButtons = Vector(invalid)
      )

    assert(issues.exists(_.message.contains("expected a 176x44 SC4 icon strip, found 1x1")))
  }

  test("health reports invalid persisted generated button icons as needs attention") {
    val root = Files.createTempDirectory("sc4-managed-generated-button")
    val outputFolder = root.resolve("output")
    val pluginsFolder = root.resolve("plugins")
    Files.createDirectories(outputFolder)
    Files.createDirectories(pluginsFolder)
    try
      val button = generatedButton("Broken Button")
      val invalid = button.copy(spec = button.spec.copy(iconPng = SyntheticPng.bytes(1, 1).toVector))
      val project = projectWith(invalid, outputFileName = "generated.dat")

      val health = ManagedProjectHealth.evaluatePreviewOnly(
        Some(ManagedProjectLoad(project, outputFolder.resolve(ManagedProjectStore.FileName), existed = true, diagnostics = Vector.empty)),
        emptyPlan,
        outputFolder
      )

      assertEquals(health.state, ManagedProjectHealthState.NeedsAttention)
      assert(health.issues.exists(_.isInstanceOf[ManagedProjectHealthIssue.InvalidGeneratedButtonIcon]))
      assert(!health.canRebuildOutput)
    finally deleteRecursively(root)
  }

  test("health treats generated button output as current when all owned resources match") {
    val root = Files.createTempDirectory("sc4-managed-generated-button")
    val outputFolder = root.resolve("output")
    val pluginsFolder = root.resolve("plugins")
    Files.createDirectories(outputFolder)
    Files.createDirectories(pluginsFolder)
    try
      val button = generatedButton("Created Button")
      val project = projectWith(button, outputFileName = "generated.dat")
      val output = outputFolder.resolve("generated.dat")
      DbpfPackageWriter.write(output, button.writableEntries).fold(fail(_), _ => ())

      val health = ManagedProjectHealth.evaluate(
        Some(ManagedProjectLoad(project, outputFolder.resolve(ManagedProjectStore.FileName), existed = true, diagnostics = Vector.empty)),
        MenuAssignmentIndex.Empty,
        emptyPlan,
        outputFolder,
        pluginsFolder
      )

      assertEquals(health.state, ManagedProjectHealthState.Current)
      assertEquals(health.generatedButtonFindings.staleButtons, 0)
      assertEquals(health.resourceFindings.extraResources, 0)
    finally
      deleteRecursively(root)
  }

  test("health reports stale generated button output when owned resources differ") {
    val root = Files.createTempDirectory("sc4-managed-generated-button")
    val outputFolder = root.resolve("output")
    val pluginsFolder = root.resolve("plugins")
    Files.createDirectories(outputFolder)
    Files.createDirectories(pluginsFolder)
    try
      val button = generatedButton("Created Button")
      val staleButton = button.copy(spec = button.spec.copy(name = "Old Button"))
      val project = projectWith(button, outputFileName = "generated.dat")
      DbpfPackageWriter.write(outputFolder.resolve("generated.dat"), staleButton.writableEntries).fold(fail(_), _ => ())

      val health = ManagedProjectHealth.evaluate(
        Some(ManagedProjectLoad(project, outputFolder.resolve(ManagedProjectStore.FileName), existed = true, diagnostics = Vector.empty)),
        MenuAssignmentIndex.Empty,
        emptyPlan,
        outputFolder,
        pluginsFolder
      )

      assertEquals(health.state, ManagedProjectHealthState.OutputStale)
      assertEquals(health.generatedButtonFindings.staleChangeIds, Set("button"))
      assertEquals(health.generatedButtonFindings.staleButtons, 1)
    finally
      deleteRecursively(root)
  }

  test("health reports stale generated button output when exemplar parent is not blank") {
    val root = Files.createTempDirectory("sc4-managed-generated-button")
    val outputFolder = root.resolve("output")
    val pluginsFolder = root.resolve("plugins")
    Files.createDirectories(outputFolder)
    Files.createDirectories(pluginsFolder)
    try
      val button = generatedButton("Created Button")
      val project = projectWith(button, outputFileName = "generated.dat")
      DbpfPackageWriter
        .write(outputFolder.resolve("generated.dat"), withGeneratedButtonParent(button, TgiKey.DbdfDirectory))
        .fold(fail(_), _ => ())

      val health = ManagedProjectHealth.evaluate(
        Some(ManagedProjectLoad(project, outputFolder.resolve(ManagedProjectStore.FileName), existed = true, diagnostics = Vector.empty)),
        MenuAssignmentIndex.Empty,
        emptyPlan,
        outputFolder,
        pluginsFolder
      )

      assertEquals(health.state, ManagedProjectHealthState.OutputStale)
      assertEquals(health.generatedButtonFindings.staleChangeIds, Set("button"))
      assertEquals(health.generatedButtonFindings.staleButtons, 1)
    finally
      deleteRecursively(root)
  }

  test("health reports generated buttons left outside the managed plan") {
    val root = Files.createTempDirectory("sc4-managed-generated-button")
    val outputFolder = root.resolve("output")
    val pluginsFolder = root.resolve("plugins")
    Files.createDirectories(outputFolder)
    Files.createDirectories(pluginsFolder)
    try
      val button = generatedButton("Removed Button")
      val output = outputFolder.resolve(ManagedMenuProject.DefaultOutputFileName)
      DbpfPackageWriter.write(output, button.writableEntries).fold(fail(_), _ => ())
      val project = ManagedMenuProject.empty("project")

      val health = ManagedProjectHealth.evaluate(
        Some(ManagedProjectLoad(project, outputFolder.resolve(ManagedProjectStore.FileName), existed = true, diagnostics = Vector.empty)),
        MenuAssignmentIndex.Empty,
        emptyPlan,
        outputFolder,
        pluginsFolder
      )

      assertEquals(health.state, ManagedProjectHealthState.OutputStale)
      assertEquals(health.generatedButtonFindings.extraButtons, 1)
    finally
      deleteRecursively(root)
  }

  test("export preview shows generated button creation as pending until output health is satisfied") {
    val root = Files.createTempDirectory("sc4-managed-generated-button")
    val outputFolder = root.resolve("output")
    val pluginsFolder = root.resolve("plugins")
    Files.createDirectories(outputFolder)
    Files.createDirectories(pluginsFolder)
    try
      val button = generatedButton("Created Button")
      val project = projectWith(button, outputFileName = "generated.dat")
      val missingHealth = ManagedProjectHealth.evaluate(
        Some(ManagedProjectLoad(project, outputFolder.resolve(ManagedProjectStore.FileName), existed = true, diagnostics = Vector.empty)),
        MenuAssignmentIndex.Empty,
        emptyPlan,
        outputFolder,
        pluginsFolder
      )

      val preview =
        ExportPreviewModel.fromPlan(
          emptyPlan,
          _ => "entry",
          _ => "Parent Menu",
          generatedButtons = ManagedGeneratedMenuButtons.fromProject(project),
          managedHealth = missingHealth
        )

      assertEquals(preview.generatedButtonRows.map(_.intentLabel).toList, List("Create Submenu Button"))
      assertEquals(preview.generatedButtonRows.map(_.stateLabel).toList, List("Pending"))
      assertEquals(preview.stats.changedTargets, 1)
    finally
      deleteRecursively(root)
  }

  private def projectWith(button: GeneratedMenuButton, outputFileName: String): ManagedMenuProject =
    ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector(
        ManagedMenuChange(
          "button",
          ManagedMenuOperation.CreateButton(button),
          metadata = ManagedChangeMetadata.Legacy
        )
      ),
      exportSets = Vector(
        ManagedExportSet(
          ManagedMenuProject.DefaultExportSetId,
          ManagedMenuProject.DefaultExportSetLabel,
          outputFileName,
          Vector("button")
        )
      )
    )

  private def emptyPlan: MenuExportPlan =
    MenuExportPlan(Vector.empty, Vector.empty)

  private def generatedButton(name: String): GeneratedMenuButton =
    GeneratedMenuButton.allocate(
      GeneratedMenuButtonSpec(
        name = name,
        description = "Generated from a unit test",
        parentId = 0x12345678,
        itemOrder = -48,
        iconPng = SyntheticPng.bytes(GeneratedMenuButton.IconStripWidth, GeneratedMenuButton.IconStripHeight).toVector,
        seed = Some(name)
      ),
      GeneratedMenuButtonReservations()
    )

  private def withGeneratedButtonParent(button: GeneratedMenuButton, parent: TgiKey): Vector[DbpfWritableEntry] =
    button.writableEntries.map {
      case DbpfWritableEntry.Exemplar(resource) if resource.entryTgi == button.entryTgi =>
        DbpfWritableEntry.Exemplar(resource.copy(parent = parent))
      case other =>
        other
    }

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
end ManagedGeneratedMenuButtonSuite

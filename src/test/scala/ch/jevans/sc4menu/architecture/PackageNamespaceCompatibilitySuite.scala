package ch.jevans.sc4menu.architecture

import ch.jevans.sc4menu.config.{AppConfigStore, UiWindowBounds}
import ch.jevans.sc4menu.managed.{
  ManagedChangeMetadata,
  ManagedEntryLocationReview,
  ManagedExportSet,
  ManagedMenuOperation,
  ManagedMenuProject,
  ManagedProjectStore
}
import ch.jevans.sc4menu.menu.{MenuEntryRef, MenuReorderOrigin, PatchTargetReference, PatchedItemKind}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.resource.{
  DisplayResourceBinding,
  DisplayResourceEdit,
  DisplayResourceOwnerKind,
  DisplayResourceTarget,
  DisplayTextField
}

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.time.Instant
import scala.jdk.CollectionConverters.*

class PackageNamespaceCompatibilitySuite extends munit.FunSuite:
  test("loads the source-controlled pre-rename settings fixture without rewriting it") {
    val path = fixturePath("pre-rename-settings.properties")
    val originalBytes = Files.readAllBytes(path).toVector

    val loaded = AppConfigStore.load(path)

    assertEquals(loaded.existed, true)
    assertEquals(loaded.diagnostics, Vector.empty)
    assertEquals(loaded.config.pluginsFolder, Path.of("/synthetic/Plugins"))
    assertEquals(loaded.config.gameDataFolder, Some(Path.of("/synthetic/SimCity 4")))
    assertEquals(
      loaded.config.localeDatFile,
      Some(Path.of("/synthetic/SimCity 4/English/SimCityLocale.dat"))
    )
    assertEquals(loaded.config.outputFolder, Path.of("/synthetic/Plugins/zz_sc4-menu-builder"))
    assertEquals(loaded.config.canonicalTreeSourceFolder, Some(Path.of("/synthetic/canonical-tree")))
    assertEquals(loaded.config.buttonOverlaySourceFolder, Some(Path.of("/synthetic/button-overlays")))
    assertEquals(loaded.config.uiLanguageTag, "de")
    assertEquals(loaded.config.treeFilters.hideNodesWithoutInstalledEntries, true)
    assertEquals(loaded.config.treeFilters.showManagedOnly, true)
    assertEquals(loaded.config.entryFilters.showOverridden, true)
    assertEquals(loaded.config.entryFilters.showNeedsLocationReviewOnly, true)
    assertEquals(loaded.config.iconBuilder.menuButtonOverlayLabel, Some("Menu 02 Overlay"))
    assertEquals(loaded.config.ui.window.bounds, Some(UiWindowBounds(40, 60, 1440, 900)))
    assertEquals(loaded.config.ui.window.maximized, false)
    assertEquals(loaded.config.ui.selectedMainTab, Some("Export"))
    assertEquals(loaded.config.ui.entryScopes.thisMenu.searchText, "seasonal flora")
    assertEquals(loaded.config.ui.entryScopes.thisMenu.filters.filterBySelectedMenu, true)
    assertEquals(loaded.config.ui.entryScopes.thisMenu.filters.showRelatedFlora, true)
    assertEquals(loaded.config.ui.entryScopes.allEntries.searchText, "civic hall")
    assertEquals(loaded.config.ui.entryScopes.allEntries.filters.filterBySelectedMenu, false)
    assertEquals(loaded.config.ui.entryScopes.allEntries.filters.showNotInstalled, true)
    assertEquals(loaded.config.ui.expandedTreeParentIds, Some(Set("0x7D5438B3", "0xAE352D86")))
    assertEquals(loaded.config.ui.dismissedHelpTopics, Set("entries", "welcome"))
    assertEquals(Files.readAllBytes(path).toVector, originalBytes)
  }

  test("loads the source-controlled schema-current managed project fixture without migration") {
    val path = fixturePath("pre-rename-managed-project.properties")
    val originalBytes = Files.readAllBytes(path).toVector

    val project = ManagedProjectStore.load(path).fold(error => fail(error), identity)

    val building = menuEntry(PatchedItemKind.Building, 0x13572468, 0x24681357, 8)
    val firstFlora = menuEntry(PatchedItemKind.Flora, 0xE83E0437, 0x19620270, 4)
    val secondFlora = menuEntry(PatchedItemKind.Flora, 0xE83E0437, 0x5F83000C, 4)
    val resourceTargetTgi = TgiKey(TgiKey.ExemplarType, 0x13572468, 0x24681357)
    val resourceTarget = DisplayResourceTarget(
      DisplayResourceOwnerKind.Entry,
      resourceTargetTgi,
      Some("Synthetic Civic Hall")
    )
    val resourceBinding = DisplayResourceBinding(
      targetTgi = resourceTargetTgi,
      nameKey = Some(TgiKey(TgiKey.LTextType, 0x13572468, 0x10000001)),
      descriptionKey = Some(TgiKey(TgiKey.LTextType, 0x13572468, 0x10000002)),
      iconInstanceId = Some(0x10000003)
    )

    assertEquals(project.schemaVersion, ManagedMenuProject.SchemaVersion)
    assertEquals(project.projectId, "synthetic-pre-rename-project")
    assertEquals(project.changes.map(_.id), Vector("move-civic", "reorder-flora", "edit-civic-text"))
    assertEquals(
      project.changes.map(_.metadata),
      Vector(
        ManagedChangeMetadata(
          Instant.parse("2026-07-01T08:00:00Z"),
          Instant.parse("2026-07-01T08:05:00Z"),
          "synthetic-session"
        ),
        ManagedChangeMetadata(
          Instant.parse("2026-07-01T08:10:00Z"),
          Instant.parse("2026-07-01T08:12:00Z"),
          "synthetic-session"
        ),
        ManagedChangeMetadata(
          Instant.parse("2026-07-01T08:15:00Z"),
          Instant.parse("2026-07-01T08:16:00Z"),
          "synthetic-session"
        )
      )
    )
    assertEquals(
      project.changes.map(_.operation),
      Vector(
        ManagedMenuOperation.MoveAssignment("0x7D5438B3", "0xAE352D86", building),
        ManagedMenuOperation.Reorder(
          "0xAE352D86",
          Vector(firstFlora, secondFlora),
          Set(secondFlora),
          Vector(-96, -95),
          MenuReorderOrigin.Explicit
        ),
        ManagedMenuOperation.EditDisplayResources(
          resourceTarget,
          resourceBinding,
          Vector(
            DisplayResourceEdit.Text(DisplayTextField.Name, "Synthetic Civic Hall"),
            DisplayResourceEdit.Text(DisplayTextField.Description, "A synthetic compatibility fixture.")
          )
        )
      )
    )
    assertEquals(
      project.exportSets,
      Vector(
        ManagedExportSet(
          id = ManagedMenuProject.DefaultExportSetId,
          label = "Managed changes",
          outputFileName = "sc4-menu-builder-patches.dat",
          changeIds = Vector("move-civic", "reorder-flora", "edit-civic-text")
        )
      )
    )
    assertEquals(
      project.locationReviews,
      Vector(
        ManagedEntryLocationReview(
          "0xAE352D86",
          building,
          Instant.parse("2026-07-01T08:20:00Z"),
          "synthetic-session"
        )
      )
    )
    assertEquals(Files.readAllBytes(path).toVector, originalBytes)
  }

  test("application sources stay within the application namespace and source root") {
    val root = Path.of(System.getProperty("user.dir")).toAbsolutePath.normalize()
    val sourceRoots = Vector("src/main/scala", "src/main/java", "src/test/scala").map(root.resolve)
    val expectedPackage = "ch.jevans.sc4menu"
    val expectedPath = Path.of("ch", "jevans", "sc4menu")
    val failures = sourceRoots.flatMap { sourceRoot =>
      listPaths(sourceRoot).filter(path => Files.isRegularFile(path) &&
        (path.toString.endsWith(".scala") || path.toString.endsWith(".java"))).flatMap { path =>
        val declaration = Files.readAllLines(path, StandardCharsets.UTF_8).asScala
          .find(_.trim.startsWith("package ")).map(_.trim.stripPrefix("package ").stripSuffix(";").trim)
        val validPackage = declaration.exists(value => value == expectedPackage || value.startsWith(expectedPackage + "."))
        Option.when(!validPackage || !sourceRoot.relativize(path).startsWith(expectedPath))(
          s"${root.relativize(path)} has an inconsistent application package/path")
      }
    }
    assertEquals(failures, Vector.empty)
  }

  private def fixturePath(fileName: String): Path =
    val resourceName = s"/ch/jevans/sc4menu/compat/$fileName"
    Option(getClass.getResource(resourceName)) match
      case Some(url) => Path.of(url.toURI)
      case None      => fail(s"Missing test fixture $resourceName")

  private def menuEntry(kind: PatchedItemKind, groupId: Int, instanceId: Int, buttonClass: Int): MenuEntryRef =
    MenuEntryRef(kind, PatchTargetReference(groupId, instanceId), Some(buttonClass))

  private def listPaths(path: Path): Vector[Path] =
    if !Files.exists(path) then Vector.empty
    else if Files.isRegularFile(path) then Vector(path)
    else
      val stream = Files.walk(path)
      try stream.iterator().asScala.toVector
      finally stream.close()

end PackageNamespaceCompatibilitySuite

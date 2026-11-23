package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.dbpf.{DbpfEntryRef, DbpfIndex, DbpfPackageIndex}
import ch.jevans.sc4menu.menu.{GeneratedMenuButton, MenuExportTgiReservations}
import ch.jevans.sc4menu.model.{GeneratedPatchIds, ResourceKind, TgiKey}
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState}

import java.nio.file.{Files, Path}

class MenuExportTgiReservationsSuite extends munit.FunSuite:
  test("reserves only generated-output namespaces and excludes the output package") {
    val root = Files.createTempDirectory("sc4-export-reservations")
    val output = root.resolve("sc4-menu-builder-patches.dat")
    val source = root.resolve("source.dat")

    val generatedPatch = TgiKey(TgiKey.CohortType, GeneratedPatchIds.ExemplarPatchGroupId, 0x1000)
    val generatedText = TgiKey(TgiKey.LTextType, GeneratedPatchIds.GeneratedResourceGroupId, 0x1001)
    val generatedButton = TgiKey(TgiKey.ExemplarType, GeneratedMenuButton.ExemplarGroupId, 0x1002)
    val generatedButtonText = TgiKey(TgiKey.LTextType, GeneratedMenuButton.NameLTextGroupId, 0x1002)
    val lotIcon = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 0x1003)
    val unrelatedBuilding = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val outputOnly = TgiKey(TgiKey.CohortType, GeneratedPatchIds.ExemplarPatchGroupId, 0x2000)

    val reservations =
      MenuExportTgiReservations.fromPackages(
        Vector(
          packageIndex(source, Vector(generatedPatch, generatedText, generatedButton, generatedButtonText, lotIcon, unrelatedBuilding)),
          packageIndex(output, Vector(outputOnly))
        ),
        output
      )

    assertEquals(reservations, Set(generatedPatch, generatedText, generatedButton, generatedButtonText, lotIcon))
  }

  test("recognizes generated button description LTEXTs as reservations") {
    val description = TgiKey(TgiKey.LTextType, GeneratedMenuButton.DescriptionLTextGroupId, 0x3000)

    assert(MenuExportTgiReservations.isGeneratedOutputReservation(description))
  }

  private def packageIndex(path: Path, tgis: Vector[TgiKey]): DbpfPackageIndex =
    DbpfPackageIndex(
      PluginFile(
        path = path,
        relativePath = path.getFileName,
        kind = PluginFileKind.Dat,
        state = PluginFileState.Enabled,
        sizeBytes = 0L,
        modifiedMillis = 0L
      ),
      DbpfIndex(tgis.map(tgi => DbpfEntryRef(tgi, ResourceKind.fromTgi(tgi), "")))
    )

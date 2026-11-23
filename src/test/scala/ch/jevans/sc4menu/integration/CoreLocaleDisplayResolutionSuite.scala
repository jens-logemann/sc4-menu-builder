package ch.jevans.sc4menu.integration

import ch.jevans.sc4menu.testing.LocalTestPaths

import ch.jevans.sc4menu.dbpf.{DbpfPackageIndexer, TgiIndex}
import ch.jevans.sc4menu.menu.{EntryDisplayKey, EntryDisplayResolver, PatchedItemKind, VanillaMenuEntryIndexer}
import ch.jevans.sc4menu.model.{Hex, TopLevelMenuIds}
import ch.jevans.sc4menu.scan.CoreGameScanner

import java.nio.file.Files

class CoreLocaleDisplayResolutionSuite extends munit.FunSuite:
  test("resolves a vanilla Fire core building name through SimCityLocale.dat when local files are available") {
    val gameData = LocalTestPaths.gameDataFolder
    val localeDat = LocalTestPaths.localeDatFile

    if !Files.exists(gameData) || !Files.exists(localeDat) then
      println(s"Skipping local SC4 core-data integration test; missing $gameData or $localeDat")
    else
      val scanner = CoreGameScanner()
      val coreFiles = scanner.scan(Some(gameData)).files
      val localeFiles = scanner.scanLocale(Some(localeDat)).files
      val fireParentId = Hex.u32(TopLevelMenuIds.Fire)

      val resolved =
        coreFiles.view
          .flatMap { coreFile =>
            val index = DbpfPackageIndexer(parallelism = 2).index(Vector(coreFile) ++ localeFiles, includeDisabled = true)
            val tgiIndex = TgiIndex.fromPackages(index.packages)
            val vanilla = VanillaMenuEntryIndexer(parallelism = 2).index(index.packages, tgiIndex)
            vanilla.entriesForParent(fireParentId).headOption.map { entry =>
              val displays = EntryDisplayResolver.resolveVanilla(Vector(entry), tgiIndex)
              entry -> displays.displayForKey(EntryDisplayKey(entry.itemKind, entry.targetTgi))
            }
          }
          .headOption

      assert(resolved.nonEmpty, "Expected at least one vanilla Fire entry in the local core DAT files.")
      val (entry, display) = resolved.get
      assertEquals(entry.itemKind, PatchedItemKind.Building)
      assert(
        display.name.exists(_.toLowerCase(java.util.Locale.ROOT).contains("fire")),
        s"Expected locale-backed Fire name, got '${display.label}' for ${entry.targetTgi.display}"
      )
      assert(
        !display.label.startsWith("CV"),
        s"Expected resolved LTEXT name instead of exemplar name, got '${display.label}'"
      )
  }
end CoreLocaleDisplayResolutionSuite

package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.dbpf.{TgiIndex, TgiOccurrence}
import ch.jevans.sc4menu.model.{ResourceKind, TgiKey}
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState}
import ch.jevans.sc4menu.ui.GeneratedEntryAliasSourceLookup

import java.nio.file.{Files, Path}

class GeneratedEntryAliasSourceLookupSuite extends munit.FunSuite:
  private val target = TgiKey(TgiKey.ExemplarType, 0xE83E0437, 0xAF438700)

  test("continues to plugin metadata index when the visible row source path is unusable") {
    val pluginFile = tempFile("grfe-broadleaf", ".dat")
    var loadedPluginLookups = 0

    val result =
      GeneratedEntryAliasSourceLookup.sourceFile(
        targetTgi = target,
        sourceRowPath = Some(Path.of("180-flora/girafe.flora-separator.1.sc4pac/Grfe_broadleaf_trees.dat")),
        metadataLookup = Some(index(pluginFile)),
        currentLookup = None,
        coreLookup = () => Some(TgiIndex.Empty),
        loadPluginLookup = () =>
          loadedPluginLookups += 1
          Some(TgiIndex.Empty)
      )

    assertEquals(result.path, Some(pluginFile.toAbsolutePath.normalize()))
    assertEquals(loadedPluginLookups, 0)
    assert(result.attempts.exists(attempt => attempt.source == "source-row" && !attempt.usable))
    assert(result.attempts.exists(attempt => attempt.source == "plugin-metadata-index" && attempt.usable))
  }

  test("prefers an already usable source-row path") {
    val rowFile = tempFile("row-source", ".dat")
    val metadataFile = tempFile("metadata-source", ".dat")

    val result =
      GeneratedEntryAliasSourceLookup.sourceFile(
        targetTgi = target,
        sourceRowPath = Some(rowFile),
        metadataLookup = Some(index(metadataFile)),
        currentLookup = None,
        coreLookup = () => Some(TgiIndex.Empty),
        loadPluginLookup = () => Some(TgiIndex.Empty)
      )

    assertEquals(result.path, Some(rowFile.toAbsolutePath.normalize()))
    assert(!result.attempts.exists(_.source == "plugin-metadata-index"))
  }

  test("falls back to core index before forcing plugin analysis load") {
    val coreFile = tempFile("core-source", ".dat")
    var loadedPluginLookups = 0

    val result =
      GeneratedEntryAliasSourceLookup.sourceFile(
        targetTgi = target,
        sourceRowPath = None,
        metadataLookup = Some(TgiIndex.Empty),
        currentLookup = None,
        coreLookup = () => Some(index(coreFile)),
        loadPluginLookup = () =>
          loadedPluginLookups += 1
          Some(TgiIndex.Empty)
      )

    assertEquals(result.path, Some(coreFile.toAbsolutePath.normalize()))
    assertEquals(loadedPluginLookups, 0)
  }

  test("loads plugin analysis only after cheaper sources miss") {
    val loadedFile = tempFile("loaded-plugin-source", ".dat")
    var loadedPluginLookups = 0

    val result =
      GeneratedEntryAliasSourceLookup.sourceFile(
        targetTgi = target,
        sourceRowPath = None,
        metadataLookup = Some(TgiIndex.Empty),
        currentLookup = None,
        coreLookup = () => Some(TgiIndex.Empty),
        loadPluginLookup = () =>
          loadedPluginLookups += 1
          Some(index(loadedFile))
      )

    assertEquals(result.path, Some(loadedFile.toAbsolutePath.normalize()))
    assertEquals(loadedPluginLookups, 1)
  }

  private def index(path: Path): TgiIndex =
    TgiIndex(
      Map(
        target -> Vector(
          TgiOccurrence(
            tgi = target,
            kind = ResourceKind.Exemplar,
            file = PluginFile(
              path = path,
              relativePath = path.getFileName,
              kind = PluginFileKind.Dat,
              state = PluginFileState.Enabled,
              sizeBytes = 1L,
              modifiedMillis = 1L
            ),
            packageOrdinal = 0,
            entryOrdinal = 0
          )
        )
      )
    )

  private def tempFile(prefix: String, suffix: String): Path =
    val path = Files.createTempFile(prefix, suffix)
    path.toFile.deleteOnExit()
    path
end GeneratedEntryAliasSourceLookupSuite

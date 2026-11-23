package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.testing.LocalTestPaths

import ch.jevans.sc4menu.dbpf.{
  DbpfEntryRef,
  DbpfIndex,
  DbpfIndexReader,
  DbpfLTextResource,
  DbpfExemplarResource,
  DbpfPackageIndex,
  DbpfPackageWriter,
  DbpfPngResource,
  DbpfPropertyValue,
  DbpfWritableEntry,
  DbpfWritableProperty,
  ExemplarPropertySnapshot,
  TgiIndex,
  TgiLookup,
  TgiOccurrence
}
import ch.jevans.sc4menu.cache.{EntryDisplayNameFact, EntryDisplayNameSearchStore, EntryDisplayResourceStore}
import io.github.memo33.scdbpf.compat.strategy.throwExceptions
import io.github.memo33.scdbpf.{BufferedEntry, DbpfFile, LText, Tgi}
import ch.jevans.sc4menu.menu.{
  CatalogLotBindingIndex,
  EntryBlockedReason,
  EntryDisplayKey,
  EntryDisplayResolveOptions,
  EntryDisplayResourceCache,
  EntryDisplayResolver,
  MenuEntryAssignment,
  PatchTargetReference,
  PatchedItemKind,
  VanillaMenuEntry,
  VanillaMenuPlacement,
  VanillaMenuPlacementSource,
  VanillaMenuEntryIndexer
}
import ch.jevans.sc4menu.model.{ExemplarTypes, Hex, ResourceKind, Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.resource.DisplayResourceBinding
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState}

import java.nio.file.{Files, Path}
import java.util.concurrent.CancellationException

class EntryDisplayResolverSuite extends munit.FunSuite:
  test("honors cancellation before display resolution work starts") {
    val keys =
      (0 until 300).toVector.map(index =>
        EntryDisplayKey(PatchedItemKind.Building, TgiKey(TgiKey.ExemplarType, 0x11111111, index))
      )

    intercept[CancellationException] {
      EntryDisplayResolver.resolveKeysWithTimings(
        keys,
        TgiIndex.Empty,
        CatalogLotBindingIndex.Empty,
        EntryDisplayResourceCache(),
        Map.empty,
        EntryDisplayResolveOptions.Full,
        () => throw new CancellationException("cancelled")
      )
    }
  }

  test("groups missing fallback exemplar snapshot reads by package") {
    val root = Files.createTempDirectory("sc4-entry-display-fallback-snapshots")
    val path = root.resolve("entries.dat")
    val firstTarget = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val secondTarget = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x33333333)
    DbpfPackageWriter
      .write(
        path,
        Vector(
          DbpfWritableEntry.Exemplar(
            DbpfExemplarResource(
              firstTarget,
              parent = TgiKey.DbdfDirectory,
              isCohort = false,
              properties = Vector(DbpfWritableProperty.StringSingle(Sc4SubmenuProperties.ItemName, "First fallback"))
            )
          ),
          DbpfWritableEntry.Exemplar(
            DbpfExemplarResource(
              secondTarget,
              parent = TgiKey.DbdfDirectory,
              isCohort = false,
              properties = Vector(DbpfWritableProperty.StringSingle(Sc4SubmenuProperties.ItemName, "Second fallback"))
            )
          )
        )
      )
      .fold(fail(_), _ => ())
    val index = DbpfIndexReader.readIndex(path).fold(diagnostic => fail(diagnostic.message), identity)
    val tgiIndex = TgiIndex.fromPackages(Vector(DbpfPackageIndex(pluginFile(root, path), index)))
    val result =
      EntryDisplayResolver.resolveKeysWithTimings(
        Vector(
          EntryDisplayKey(PatchedItemKind.Building, firstTarget),
          EntryDisplayKey(PatchedItemKind.Building, secondTarget)
        ),
        tgiIndex,
        CatalogLotBindingIndex.Empty,
        EntryDisplayResourceCache(),
        knownSnapshots = Map.empty,
        options = EntryDisplayResolveOptions.NamesOnly
      )

    assertEquals(result.resolution.displayForKey(EntryDisplayKey(PatchedItemKind.Building, firstTarget)).label, "First fallback")
    assertEquals(result.resolution.displayForKey(EntryDisplayKey(PatchedItemKind.Building, secondTarget)).label, "Second fallback")
    assertEquals(spanDetail(result.phaseTimings, "entry display: input snapshots", "fallbackTargets"), Some("2"))
    assertEquals(spanDetail(result.phaseTimings, "entry display: input snapshots", "fallbackFiles"), Some("1"))
  }

  test("preserves not installed assignments without inventing labels") {
    val assignment = MenuEntryAssignment(
      parentId = "0x0825D627",
      itemKind = PatchedItemKind.Building,
      buttonClass = Some(8),
      target = PatchTargetReference(0x11111111, 0x22222222),
      patchTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 1),
      patchFile = Path.of("patch.dat"),
      sourcePropertyId = Sc4SubmenuProperties.BuildingSubmenus
    )

    val result = EntryDisplayResolver.resolve(Vector(assignment), TgiIndex.Empty)
    val display = result.displayFor(assignment)

    assertEquals(display.key, EntryDisplayKey(PatchedItemKind.Building, assignment.targetTgi))
    assertEquals(display.installed, false)
    assertEquals(display.label, assignment.targetTgi.display)
    assertEquals(display.description, None)
    assertEquals(display.icon, None)
  }

  test("captures editable display-resource bindings from exemplar properties") {
    val target = TgiKey(TgiKey.ExemplarType, 0x4a5e093c, 0xaf447720)
    val path = Path.of("binding.dat")
    val packageIndex =
      DbpfPackageIndex(
        PluginFile(path, path, PluginFileKind.Dat, PluginFileState.Enabled, sizeBytes = 1L, modifiedMillis = 1L),
        DbpfIndex(Vector(DbpfEntryRef(target, ResourceKind.Exemplar, target.display)))
      )
    val entry = VanillaMenuEntry(
      parentId = "0x0825D627",
      itemKind = PatchedItemKind.Building,
      placement = VanillaMenuPlacement(
        menuId = "0x0825D627",
        menuLabel = "Fire",
        source = VanillaMenuPlacementSource.ItemSubmenu,
        sourceValue = "0x0825D627"
      ),
      targetTgi = target,
      sourcePath = path,
      sourceFile = path,
      sourceState = PluginFileState.Enabled,
      sourcePropertyId = Sc4SubmenuProperties.ItemSubmenu,
      displayProperties = Map(
        Sc4SubmenuProperties.UserVisibleNameKey -> DbpfPropertyValue.Multi(
          Vector("0x02026960", "0x4A5E093C", "0xAF447720")
        ),
        Sc4SubmenuProperties.ItemDescriptionKey -> DbpfPropertyValue.Multi(
          Vector("0x2026960B", "0x4A5E093C", "0xAF447721")
        ),
        Sc4SubmenuProperties.ItemIcon -> DbpfPropertyValue.Single("0x12345678")
      ),
      entryOrdinal = 0
    )

    val display = EntryDisplayResolver.resolveVanilla(Vector(entry), TgiIndex.fromPackages(Vector(packageIndex))).displayForKey(
      EntryDisplayKey(PatchedItemKind.Building, target)
    )

    assertEquals(
      display.binding,
      DisplayResourceBinding(
        targetTgi = target,
        nameKey = Some(TgiKey(TgiKey.LTextType, 0x4a5e093c, 0xaf447720)),
        descriptionKey = Some(TgiKey(TgiKey.LTextType, 0x4a5e093c, 0xaf447721)),
        iconInstanceId = Some(0x12345678)
      )
    )
  }

  test("keeps active vanilla display properties before overwritten duplicates") {
    val root = Files.createTempDirectory("sc4-entry-display-active-vanilla")
    val path = root.resolve("entries.dat")
    Files.write(path, Array[Byte](0))
    val target = TgiKey(TgiKey.ExemplarType, 0x8a3858d8, 0x03c30000)
    val packageIndex =
      DbpfPackageIndex(
        pluginFile(root, path),
        DbpfIndex(Vector(DbpfEntryRef(target, ResourceKind.Exemplar, target.display)))
      )
    val active =
      vanillaEntryWithIcon(target, 0, path).copy(
        displayProperties = Map(
          Sc4SubmenuProperties.ItemName -> DbpfPropertyValue.Single("Active Village Hall"),
          Sc4SubmenuProperties.ItemOrder -> DbpfPropertyValue.Single("0x000001D6"),
          Sc4SubmenuProperties.PlopCost -> DbpfPropertyValue.Single("4250")
        ),
        entryOrdinal = 2
      )
    val overwritten =
      vanillaEntryWithIcon(target, 0, path).copy(
        displayProperties = Map(
          Sc4SubmenuProperties.ItemName -> DbpfPropertyValue.Single("Overwritten Village Hall"),
          Sc4SubmenuProperties.ItemOrder -> DbpfPropertyValue.Single("0x00000168"),
          Sc4SubmenuProperties.PlopCost -> DbpfPropertyValue.Single("0")
        ),
        entryOrdinal = 1
      )

    val display =
      EntryDisplayResolver
        .resolveVanilla(Vector(active, overwritten), TgiIndex.fromPackages(Vector(packageIndex)))
        .displayForKey(EntryDisplayKey(PatchedItemKind.Building, target))

    assertEquals(display.label, "Active Village Hall")
    assertEquals(display.itemOrder, Some(0x000001d6))
    assertEquals(display.plopCost, Some(4250L))
  }

  test("prefetches display icons by package instead of reading one icon at a time") {
    val root = Files.createTempDirectory("sc4-entry-display-icons")
    val path = root.resolve("icons.dat")
    val firstTarget = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val secondTarget = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x33333333)
    val firstIcon = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 0xaaaabbbb)
    val secondIcon = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 0xccccdddd)
    DbpfPackageWriter
      .write(
        path,
        Vector(
          DbpfWritableEntry.Png(DbpfPngResource(firstIcon, Array[Byte](1, 2, 3))),
          DbpfWritableEntry.Png(DbpfPngResource(secondIcon, Array[Byte](4, 5, 6)))
        )
      )
      .fold(fail(_), _ => ())
    val file =
      PluginFile(
        path,
        root.relativize(path),
        PluginFileKind.Dat,
        PluginFileState.Enabled,
        Files.size(path),
        Files.getLastModifiedTime(path).toMillis
      )
    val packageIndex =
      DbpfPackageIndex(
        file,
        DbpfIndex(
          Vector(
            DbpfEntryRef(firstTarget, ResourceKind.Exemplar, firstTarget.display),
            DbpfEntryRef(secondTarget, ResourceKind.Exemplar, secondTarget.display),
            DbpfEntryRef(firstIcon, ResourceKind.PngImage, firstIcon.display),
            DbpfEntryRef(secondIcon, ResourceKind.PngImage, secondIcon.display)
          )
        )
      )
    val entries =
      Vector(
        vanillaEntryWithIcon(firstTarget, 0xaaaabbbb, path),
        vanillaEntryWithIcon(secondTarget, 0xccccdddd, path)
      )
    val cache = EntryDisplayResourceCache()

    val result = EntryDisplayResolver.resolveVanilla(entries, TgiIndex.fromPackages(Vector(packageIndex)), CatalogLotBindingIndex.Empty, cache)
    val displays = entries.map(entry => result.displayForKey(EntryDisplayKey(entry.itemKind, entry.targetTgi)))

    assertEquals(displays.flatMap(_.icon.map(_.entryTgi)).toSet, Set(firstIcon, secondIcon))
    assertEquals(cache.stats.targetedImageReads, 1L)
    assertEquals(cache.stats.targetedImageHits, 0L)
  }

  test("text-only display resolution preserves text and skips icon resource work") {
    val root = Files.createTempDirectory("sc4-entry-display-text-only")
    val path = root.resolve("text-only.dat")
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val icon = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 0xaaaabbbb)
    val nameKey = TgiKey(TgiKey.LTextType, 0x11111111, 0x77777777)
    DbpfPackageWriter
      .write(
        path,
        Vector(
          DbpfWritableEntry.LText(DbpfLTextResource(nameKey, "Visible Name")),
          DbpfWritableEntry.Png(DbpfPngResource(icon, Array[Byte](1, 2, 3)))
        )
      )
      .fold(fail(_), _ => ())
    val file =
      PluginFile(
        path,
        root.relativize(path),
        PluginFileKind.Dat,
        PluginFileState.Enabled,
        Files.size(path),
        Files.getLastModifiedTime(path).toMillis
      )
    val packageIndex =
      DbpfPackageIndex(
        file,
        DbpfIndex(
          Vector(
            DbpfEntryRef(target, ResourceKind.Exemplar, target.display),
            DbpfEntryRef(nameKey, ResourceKind.LText, nameKey.display),
            DbpfEntryRef(icon, ResourceKind.PngImage, icon.display)
          )
        )
      )
    val lookup = new RecordingTgiLookup(TgiIndex.fromPackages(Vector(packageIndex)))
    val entry =
      vanillaEntryWithIcon(target, icon.iid, path).copy(
        displayProperties = Map(
          Sc4SubmenuProperties.UserVisibleNameKey -> DbpfPropertyValue.Multi(
            Vector(Hex.u32(nameKey.tid), Hex.u32(nameKey.gid), Hex.u32(nameKey.iid))
          ),
          Sc4SubmenuProperties.ItemIcon -> DbpfPropertyValue.Single(Hex.u32(icon.iid))
        )
      )
    val cache = EntryDisplayResourceCache()

    val result =
      EntryDisplayResolver.resolveVanillaWithTimings(
        Vector(entry),
        lookup,
        CatalogLotBindingIndex.Empty,
        cache,
        EntryDisplayResolveOptions.TextOnly
      ).resolution
    val display = result.displayForKey(EntryDisplayKey(entry.itemKind, entry.targetTgi))

    assertEquals(display.label, "Visible Name")
    assertEquals(display.icon, None)
    assertEquals(cache.stats.targetedTextAndImageReads, 1L)
    assertEquals(cache.stats.targetedImageReads, 0L)
    assertEquals(cache.stats.imageReads, 0L)
    assertEquals(lookup.sameInstanceCalls, 0)
    assertEquals(lookup.sameInstanceBatchSizes, Vector.empty)
  }

  test("uses persistent final display-name facts without rereading LTEXT resources") {
    val root = Files.createTempDirectory("sc4-entry-display-name-facts")
    val path = root.resolve("resources.dat")
    Files.write(path, Array[Byte](1, 2, 3))
    val file = pluginFile(root, path)
    val storeRoot = root.resolve("display-resource-cache")
    val nameIndexPath = root.resolve("display-name-index.bin")
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val nameKey = TgiKey(TgiKey.LTextType, 0x11111111, 0x33333333)
    val entry = vanillaEntryWithNameKey(target, nameKey, path)
    val packageIndex =
      DbpfPackageIndex(
        file,
        DbpfIndex(
          Vector(
            DbpfEntryRef(target, ResourceKind.Exemplar, target.display),
            DbpfEntryRef(nameKey, ResourceKind.LText, nameKey.display)
          )
        )
      )
    val displayKey = EntryDisplayKey(entry.itemKind, target)
    EntryDisplayNameSearchStore(Vector(file), nameIndexPath)
      .saveFull(Vector(EntryDisplayNameFact(displayKey, Some("Cached Final Name"))))
      .fold(fail(_), _ => ())
    val cache =
      EntryDisplayResourceCache(
        Some(EntryDisplayResourceStore(Vector(file), storeRoot)),
        Some(EntryDisplayNameSearchStore(Vector(file), nameIndexPath))
      )

    val result =
      EntryDisplayResolver.resolveVanillaWithTimings(
        Vector(entry),
        TgiIndex.fromPackages(Vector(packageIndex)),
        CatalogLotBindingIndex.Empty,
        cache,
        EntryDisplayResolveOptions.NamesOnly
      ).resolution

    assertEquals(result.displayForKey(displayKey).label, "Cached Final Name")
    assertEquals(cache.stats.targetedTextAndImageReads, 0L)
    assertEquals(cache.stats.targetedLTextReads, 0L)
    assertEquals(result.diagnostics, Vector.empty)
  }

  test("icon-image-only display resolution skips name and description text resources") {
    val root = Files.createTempDirectory("sc4-entry-display-icon-images-only")
    val path = root.resolve("icon-images-only.dat")
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val icon = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 0xaaaabbbb)
    val nameKey = TgiKey(TgiKey.LTextType, 0x11111111, 0x77777777)
    val descriptionKey = TgiKey(TgiKey.LTextType, 0x11111111, 0x88888888)
    DbpfPackageWriter
      .write(
        path,
        Vector(
          DbpfWritableEntry.LText(DbpfLTextResource(nameKey, "Visible Name")),
          DbpfWritableEntry.LText(DbpfLTextResource(descriptionKey, "Visible Description")),
          DbpfWritableEntry.Png(DbpfPngResource(icon, Array[Byte](1, 2, 3)))
        )
      )
      .fold(fail(_), _ => ())
    val file = pluginFile(root, path)
    val packageIndex =
      DbpfPackageIndex(
        file,
        DbpfIndex(
          Vector(
            DbpfEntryRef(target, ResourceKind.Exemplar, target.display),
            DbpfEntryRef(nameKey, ResourceKind.LText, nameKey.display),
            DbpfEntryRef(descriptionKey, ResourceKind.LText, descriptionKey.display),
            DbpfEntryRef(icon, ResourceKind.PngImage, icon.display)
          )
        )
      )
    val entry =
      vanillaEntryWithIcon(target, icon.iid, path).copy(
        displayProperties = Map(
          Sc4SubmenuProperties.UserVisibleNameKey -> DbpfPropertyValue.Multi(
            Vector(Hex.u32(nameKey.tid), Hex.u32(nameKey.gid), Hex.u32(nameKey.iid))
          ),
          Sc4SubmenuProperties.ItemDescriptionKey -> DbpfPropertyValue.Multi(
            Vector(Hex.u32(descriptionKey.tid), Hex.u32(descriptionKey.gid), Hex.u32(descriptionKey.iid))
          ),
          Sc4SubmenuProperties.ItemIcon -> DbpfPropertyValue.Single(Hex.u32(icon.iid))
        )
      )
    val cache = EntryDisplayResourceCache()

    val build =
      EntryDisplayResolver.resolveVanillaWithTimings(
        Vector(entry),
        TgiIndex.fromPackages(Vector(packageIndex)),
        CatalogLotBindingIndex.Empty,
        cache,
        EntryDisplayResolveOptions.IconImagesOnly
      )
    val display = build.resolution.displayForKey(EntryDisplayKey(entry.itemKind, entry.targetTgi))
    val textPrefetchSpan = build.phaseTimings.find(_.label == "entry display: text/image prefetch").get

    assertEquals(display.name, None)
    assertEquals(display.description, None)
    assertEquals(display.icon.map(_.entryTgi), Some(icon))
    assertEquals(textPrefetchSpan.details.toMap.get("texts"), Some("0"))
    assertEquals(textPrefetchSpan.details.toMap.get("images"), Some("1"))
    assertEquals(cache.stats.targetedLTextReads, 0L)
    assertEquals(cache.stats.targetedImageReads, 1L)
  }

  test("names-only display resolution skips description LTEXT reads") {
    val root = Files.createTempDirectory("sc4-entry-display-names-only")
    val path = root.resolve("names-only.dat")
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val nameKey = TgiKey(TgiKey.LTextType, 0x11111111, 0x77777777)
    val descriptionKey = TgiKey(TgiKey.LTextType, 0x11111111, 0x88888888)
    DbpfPackageWriter
      .write(
        path,
        Vector(
          DbpfWritableEntry.LText(DbpfLTextResource(nameKey, "Visible Name")),
          DbpfWritableEntry.LText(DbpfLTextResource(descriptionKey, "Visible Description"))
        )
      )
      .fold(fail(_), _ => ())
    val file = pluginFile(root, path)
    val packageIndex =
      DbpfPackageIndex(
        file,
        DbpfIndex(
          Vector(
            DbpfEntryRef(target, ResourceKind.Exemplar, target.display),
            DbpfEntryRef(nameKey, ResourceKind.LText, nameKey.display),
            DbpfEntryRef(descriptionKey, ResourceKind.LText, descriptionKey.display)
          )
        )
      )
    val entry =
      vanillaEntryWithIcon(target, 0, path).copy(
        displayProperties = Map(
          Sc4SubmenuProperties.UserVisibleNameKey -> DbpfPropertyValue.Multi(
            Vector(Hex.u32(nameKey.tid), Hex.u32(nameKey.gid), Hex.u32(nameKey.iid))
          ),
          Sc4SubmenuProperties.ItemDescriptionKey -> DbpfPropertyValue.Multi(
            Vector(Hex.u32(descriptionKey.tid), Hex.u32(descriptionKey.gid), Hex.u32(descriptionKey.iid))
          ),
          Sc4SubmenuProperties.ItemDescription -> DbpfPropertyValue.Single("Inline Description")
        )
      )
    val cache = EntryDisplayResourceCache()

    val build =
      EntryDisplayResolver.resolveVanillaWithTimings(
        Vector(entry),
        TgiIndex.fromPackages(Vector(packageIndex)),
        CatalogLotBindingIndex.Empty,
        cache,
        EntryDisplayResolveOptions.NamesOnly
      )
    val display = build.resolution.displayForKey(EntryDisplayKey(entry.itemKind, entry.targetTgi))
    val textPrefetchSpan = build.phaseTimings.find(_.label == "entry display: text/image prefetch").get

    assertEquals(display.label, "Visible Name")
    assertEquals(display.description, None)
    assertEquals(display.binding.descriptionKey, Some(descriptionKey))
    assertEquals(textPrefetchSpan.details.toMap.get("texts"), Some("1"))
    assertEquals(cache.stats.targetedTextAndImageReads, 1L)
  }

  test("skips fallback package text reads when the TGI index proves the resource is elsewhere") {
    val root = Files.createTempDirectory("sc4-entry-display-text-targets")
    val targetPath = root.resolve("target.dat")
    val textPath = root.resolve("text.dat")
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val nameKey = TgiKey(TgiKey.LTextType, 0x11111111, 0x77777777)
    val unrelatedKey = TgiKey(TgiKey.LTextType, 0x11111111, 0x88888888)
    DbpfPackageWriter
      .write(targetPath, Vector(DbpfWritableEntry.LText(DbpfLTextResource(unrelatedKey, "Unrelated"))))
      .fold(fail(_), _ => ())
    DbpfPackageWriter
      .write(textPath, Vector(DbpfWritableEntry.LText(DbpfLTextResource(nameKey, "External Name"))))
      .fold(fail(_), _ => ())
    val targetFile = pluginFile(root, targetPath)
    val textFile = pluginFile(root, textPath)
    val targetPackage =
      DbpfPackageIndex(targetFile, DbpfIndex(Vector(DbpfEntryRef(target, ResourceKind.Exemplar, target.display))))
    val textPackage =
      DbpfPackageIndex(textFile, DbpfIndex(Vector(DbpfEntryRef(nameKey, ResourceKind.LText, nameKey.display))))
    val entry = vanillaEntryWithNameKey(target, nameKey, targetPath)
    val cache = EntryDisplayResourceCache()

    val result =
      EntryDisplayResolver.resolveVanillaWithTimings(
        Vector(entry),
        TgiIndex.fromPackages(Vector(targetPackage, textPackage)),
        CatalogLotBindingIndex.Empty,
        cache,
        EntryDisplayResolveOptions.TextOnly
      ).resolution
    val display = result.displayForKey(EntryDisplayKey(entry.itemKind, entry.targetTgi))

    assertEquals(display.label, "External Name")
    assertEquals(cache.stats.ltextReads, 0L)
    assertEquals(cache.stats.targetedTextAndImageReads, 1L)
    assertEquals(cache.stats.targetedLTextReads, 1L)
  }

  test("resolves localized sibling LTEXT groups when the exact declared group is absent") {
    val root = Files.createTempDirectory("sc4-entry-display-localized-ltext")
    val targetPath = root.resolve("target.dat")
    val textPath = root.resolve("localized-text.dat")
    Files.write(targetPath, Array[Byte](1, 2, 3))
    val target = TgiKey(TgiKey.ExemplarType, 0x8a3858d8, 0x036f0000)
    val declaredNameKey = TgiKey(TgiKey.LTextType, 0x0a554ae0, 0xcade334d)
    val englishNameKey = TgiKey(TgiKey.LTextType, 0x0a554ae1, 0xcade334d)
    DbpfPackageWriter
      .write(textPath, Vector(DbpfWritableEntry.LText(DbpfLTextResource(englishNameKey, "Air Force Base"))))
      .fold(fail(_), _ => ())
    val targetPackage =
      DbpfPackageIndex(
        pluginFile(root, targetPath),
        DbpfIndex(Vector(DbpfEntryRef(target, ResourceKind.Exemplar, target.display)))
      )
    val textPackage =
      DbpfPackageIndex(
        pluginFile(root, textPath),
        DbpfIndex(Vector(DbpfEntryRef(englishNameKey, ResourceKind.LText, englishNameKey.display)))
      )
    val entry = vanillaEntryWithNameKey(target, declaredNameKey, targetPath)
    val cache = EntryDisplayResourceCache()

    val build =
      EntryDisplayResolver.resolveVanillaWithTimings(
        Vector(entry),
        TgiIndex.fromPackages(Vector(targetPackage, textPackage)),
        CatalogLotBindingIndex.Empty,
        cache,
        EntryDisplayResolveOptions.TextOnly
      )
    val result = build.resolution
    val display = result.displayForKey(EntryDisplayKey(entry.itemKind, entry.targetTgi))

    assertEquals(display.label, "Air Force Base")
    assertEquals(display.binding.nameKey, Some(declaredNameKey))
    assertEquals(spanDetail(build.phaseTimings, "entry display: resource TGI prefetch", "targets"), Some("19"))
    assertEquals(cache.stats.ltextReads, 0L)
    assertEquals(cache.stats.targetedTextAndImageReads, 1L)
  }

  test("keeps local package text precedence when the fallback package contains the LTEXT key") {
    val root = Files.createTempDirectory("sc4-entry-display-local-text")
    val targetPath = root.resolve("target.dat")
    val overridePath = root.resolve("override.dat")
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val nameKey = TgiKey(TgiKey.LTextType, 0x11111111, 0x77777777)
    DbpfPackageWriter
      .write(targetPath, Vector(DbpfWritableEntry.LText(DbpfLTextResource(nameKey, "Local Name"))))
      .fold(fail(_), _ => ())
    DbpfPackageWriter
      .write(overridePath, Vector(DbpfWritableEntry.LText(DbpfLTextResource(nameKey, "Override Name"))))
      .fold(fail(_), _ => ())
    val targetFile = pluginFile(root, targetPath)
    val overrideFile = pluginFile(root, overridePath)
    val targetPackage =
      DbpfPackageIndex(
        targetFile,
        DbpfIndex(
          Vector(
            DbpfEntryRef(target, ResourceKind.Exemplar, target.display),
            DbpfEntryRef(nameKey, ResourceKind.LText, nameKey.display)
          )
        )
      )
    val overridePackage =
      DbpfPackageIndex(overrideFile, DbpfIndex(Vector(DbpfEntryRef(nameKey, ResourceKind.LText, nameKey.display))))
    val entry = vanillaEntryWithNameKey(target, nameKey, targetPath)
    val cache = EntryDisplayResourceCache()

    val result =
      EntryDisplayResolver.resolveVanillaWithTimings(
        Vector(entry),
        TgiIndex.fromPackages(Vector(targetPackage, overridePackage)),
        CatalogLotBindingIndex.Empty,
        cache,
        EntryDisplayResolveOptions.TextOnly
      ).resolution
    val display = result.displayForKey(EntryDisplayKey(entry.itemKind, entry.targetTgi))

    assertEquals(display.label, "Local Name")
    assertEquals(cache.stats.ltextReads, 0L)
    assertEquals(cache.stats.targetedTextAndImageReads, 2L)
    assertEquals(cache.stats.targetedLTextReads, 2L)
  }

  test("uses the first same-TGI LTEXT when a non-canonical Flora name key resolves to a duplicate canonical resource") {
    val root = Files.createTempDirectory("sc4-entry-display-duplicate-ltext")
    val path = root.resolve("flora.dat")
    val target = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0xaf448900)
    val canonicalNameKey = TgiKey(TgiKey.LTextType, 0x4a5e093c, 0xaf448900)
    val nonCanonicalNameKey = TgiKey(0x02026960, canonicalNameKey.gid, canonicalNameKey.iid)
    val duplicateTgi = Tgi(canonicalNameKey.tid, canonicalNameKey.gid, canonicalNameKey.iid)
    DbpfFile.write(
      Vector(
        BufferedEntry(duplicateTgi, LText("Canary date palms evergreen."), compressed = false),
        BufferedEntry(duplicateTgi, LText("Click one or several times to make vary trees."), compressed = false)
      ),
      path.toFile
    )
    val file = pluginFile(root, path)
    val packageIndex =
      DbpfPackageIndex(
        file,
        DbpfIndex(
          Vector(
            DbpfEntryRef(target, ResourceKind.Exemplar, target.display),
            DbpfEntryRef(canonicalNameKey, ResourceKind.LText, canonicalNameKey.display)
          )
        )
      )
    val entry = vanillaEntryWithNameKey(target, nonCanonicalNameKey, path).copy(itemKind = PatchedItemKind.Flora)
    val cache = EntryDisplayResourceCache()

    val result =
      EntryDisplayResolver.resolveVanillaWithTimings(
        Vector(entry),
        TgiIndex.fromPackages(Vector(packageIndex)),
        CatalogLotBindingIndex.Empty,
        cache,
        EntryDisplayResolveOptions.TextOnly
      ).resolution
    val display = result.displayForKey(EntryDisplayKey(entry.itemKind, entry.targetTgi))

    assertEquals(display.name, Some("Canary date palms evergreen."))
    assertEquals(display.label, "Canary date palms evergreen.")
    assertEquals(cache.stats.targetedTextAndImageReads, 1L)
  }

  test("uses indexed same-instance icon resources before falling back to full image scans") {
    val root = Files.createTempDirectory("sc4-entry-display-indexed-icons")
    val path = root.resolve("icons.dat")
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val nonCanonicalIcon = TgiKey(TgiKey.PngType, 0x12345678, 0xaaaabbbb)
    DbpfPackageWriter
      .write(
        path,
        Vector(DbpfWritableEntry.Png(DbpfPngResource(nonCanonicalIcon, Array[Byte](7, 8, 9))))
      )
      .fold(fail(_), _ => ())
    val file =
      PluginFile(
        path,
        root.relativize(path),
        PluginFileKind.Dat,
        PluginFileState.Enabled,
        Files.size(path),
        Files.getLastModifiedTime(path).toMillis
      )
    val packageIndex =
      DbpfPackageIndex(
        file,
        DbpfIndex(
          Vector(
            DbpfEntryRef(target, ResourceKind.Exemplar, target.display),
            DbpfEntryRef(nonCanonicalIcon, ResourceKind.PngImage, nonCanonicalIcon.display)
          )
        )
      )
    val entry = vanillaEntryWithIcon(target, 0xaaaabbbb, path)
    val cache = EntryDisplayResourceCache()

    val result =
      EntryDisplayResolver.resolveVanilla(Vector(entry), TgiIndex.fromPackages(Vector(packageIndex)), CatalogLotBindingIndex.Empty, cache)
    val display = result.displayForKey(EntryDisplayKey(entry.itemKind, entry.targetTgi))

    assertEquals(display.icon.map(_.entryTgi), Some(nonCanonicalIcon))
    assertEquals(cache.stats.targetedImageReads, 1L)
    assertEquals(cache.stats.imageReads, 0L)
  }

  test("batches same-instance icon lookup before resource-cache prefetch") {
    val root = Files.createTempDirectory("sc4-entry-display-batched-icons")
    val path = root.resolve("icons.dat")
    val firstTarget = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val secondTarget = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x33333333)
    val firstIcon = TgiKey(TgiKey.PngType, 0x12345678, 0xaaaabbbb)
    val secondIcon = TgiKey(TgiKey.PngType, 0x12345678, 0xccccdddd)
    DbpfPackageWriter
      .write(
        path,
        Vector(
          DbpfWritableEntry.Png(DbpfPngResource(firstIcon, Array[Byte](7, 8, 9))),
          DbpfWritableEntry.Png(DbpfPngResource(secondIcon, Array[Byte](10, 11, 12)))
        )
      )
      .fold(fail(_), _ => ())
    val file =
      PluginFile(
        path,
        root.relativize(path),
        PluginFileKind.Dat,
        PluginFileState.Enabled,
        Files.size(path),
        Files.getLastModifiedTime(path).toMillis
      )
    val packageIndex =
      DbpfPackageIndex(
        file,
        DbpfIndex(
          Vector(
            DbpfEntryRef(firstTarget, ResourceKind.Exemplar, firstTarget.display),
            DbpfEntryRef(secondTarget, ResourceKind.Exemplar, secondTarget.display),
            DbpfEntryRef(firstIcon, ResourceKind.PngImage, firstIcon.display),
            DbpfEntryRef(secondIcon, ResourceKind.PngImage, secondIcon.display)
          )
        )
      )
    val lookup = new RecordingTgiLookup(TgiIndex.fromPackages(Vector(packageIndex)))
    val entries =
      Vector(
        vanillaEntryWithIcon(firstTarget, firstIcon.iid, path),
        vanillaEntryWithIcon(secondTarget, secondIcon.iid, path)
      )
    val cache = EntryDisplayResourceCache()

    val result = EntryDisplayResolver.resolveVanilla(entries, lookup, CatalogLotBindingIndex.Empty, cache)
    val displays = entries.map(entry => result.displayForKey(EntryDisplayKey(entry.itemKind, entry.targetTgi)))

    assertEquals(displays.flatMap(_.icon.map(_.entryTgi)).toSet, Set(firstIcon, secondIcon))
    assertEquals(lookup.sameInstanceCalls, 0)
    assertEquals(lookup.sameInstanceBatchSizes.headOption, Some(2))
    assertEquals(cache.stats.targetedImageReads, 1L)
    assertEquals(cache.stats.imageReads, 0L)
  }

  test("uses indexed canonical lot icons without building same-instance lookup") {
    val root = Files.createTempDirectory("sc4-entry-display-canonical-icons")
    val path = root.resolve("icons.dat")
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val canonicalIcon = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 0xaaaabbbb)
    DbpfPackageWriter
      .write(
        path,
        Vector(DbpfWritableEntry.Png(DbpfPngResource(canonicalIcon, Array[Byte](1, 3, 5))))
      )
      .fold(fail(_), _ => ())
    val file =
      PluginFile(
        path,
        root.relativize(path),
        PluginFileKind.Dat,
        PluginFileState.Enabled,
        Files.size(path),
        Files.getLastModifiedTime(path).toMillis
      )
    val packageIndex =
      DbpfPackageIndex(
        file,
        DbpfIndex(
          Vector(
            DbpfEntryRef(target, ResourceKind.Exemplar, target.display),
            DbpfEntryRef(canonicalIcon, ResourceKind.PngImage, canonicalIcon.display)
          )
        )
      )
    val lookup = new RecordingTgiLookup(TgiIndex.fromPackages(Vector(packageIndex)))
    val entry = vanillaEntryWithIcon(target, 0xaaaabbbb, path)
    val cache = EntryDisplayResourceCache()

    val result =
      EntryDisplayResolver.resolveVanilla(Vector(entry), lookup, CatalogLotBindingIndex.Empty, cache)
    val display = result.displayForKey(EntryDisplayKey(entry.itemKind, entry.targetTgi))

    assertEquals(display.icon.map(_.entryTgi), Some(canonicalIcon))
    assertEquals(lookup.sameInstanceCalls, 0)
    assertEquals(cache.stats.targetedImageReads, 1L)
    assertEquals(cache.stats.imageReads, 0L)
  }

  test("skips impossible targeted and full image scans when the TGI index has no matching icon resource") {
    val root = Files.createTempDirectory("sc4-entry-display-missing-icons")
    val path = root.resolve("icons.dat")
    val target = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val unrelatedIcon = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 0xdddddddd)
    DbpfPackageWriter
      .write(path, Vector(DbpfWritableEntry.Png(DbpfPngResource(unrelatedIcon, Array[Byte](1, 2, 3)))))
      .fold(fail(_), _ => ())
    val file =
      PluginFile(
        path,
        root.relativize(path),
        PluginFileKind.Dat,
        PluginFileState.Enabled,
        Files.size(path),
        Files.getLastModifiedTime(path).toMillis
      )
    val packageIndex =
      DbpfPackageIndex(
        file,
        DbpfIndex(
          Vector(
            DbpfEntryRef(target, ResourceKind.Exemplar, target.display),
            DbpfEntryRef(unrelatedIcon, ResourceKind.PngImage, unrelatedIcon.display)
          )
        )
      )
    val entry = vanillaEntryWithIcon(target, 0xaaaabbbb, path)
    val cache = EntryDisplayResourceCache()

    val result =
      EntryDisplayResolver.resolveVanilla(Vector(entry), TgiIndex.fromPackages(Vector(packageIndex)), CatalogLotBindingIndex.Empty, cache)
    val display = result.displayForKey(EntryDisplayKey(entry.itemKind, entry.targetTgi))

    assertEquals(display.icon, None)
    assertEquals(cache.stats.targetedImageReads, 0L)
    assertEquals(cache.stats.targetedTextAndImageReads, 0L)
    assertEquals(cache.stats.imageReads, 0L)
  }

  test("resolves Flora names when the User Visible Name Key uses a non-canonical LTEXT type") {
    val plugins = LocalTestPaths.pluginsFolder
    val sample = plugins.resolve("180-flora/girafe.alders.1.sc4pac/Grfe_alders_evergreen.dat")

    if !Files.exists(sample) then
      println(s"Skipping local Girafe Alder display-name integration test; missing $sample")
    else
      val index = DbpfIndexReader.readIndex(sample).fold(
        diagnostic => fail(s"Could not index sample file: ${diagnostic.message}"),
        value => value
      )
      val packageIndex =
        DbpfPackageIndex(
          PluginFile(
            sample,
            plugins.relativize(sample),
            PluginFileKind.Dat,
            PluginFileState.Enabled,
            Files.size(sample),
            Files.getLastModifiedTime(sample).toMillis
          ),
          index
        )
      val target = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0xaf447720)
      val assignment = MenuEntryAssignment(
        parentId = "0x9DFA56BB",
        itemKind = PatchedItemKind.Flora,
        buttonClass = Some(4),
        target = PatchTargetReference(0xe83e0437, 0xaf447720),
        patchTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 1),
        patchFile = Path.of("girafe.alders.dat"),
        sourcePropertyId = Sc4SubmenuProperties.ItemSubmenuParentId
      )

      val display = EntryDisplayResolver.resolve(Vector(assignment), TgiIndex.fromPackages(Vector(packageIndex))).displayFor(assignment)

      assertEquals(display.key, EntryDisplayKey(PatchedItemKind.Flora, target))
      assertEquals(display.name, Some("Alders evergreen."))
      assertEquals(display.label, "Alders evergreen.")
      assertEquals(display.sourceLoadOrder, Some(0 -> 0))
  }

  test("resolves building Item Name strings and linked lot size diagnostics") {
    val plugins = LocalTestPaths.pluginsFolder
    val sampleRoot = plugins.resolve("660-parks/nbvc.dirty-alleys.1.0.sc4pac")
    val samples =
      Vector(
        "NBVC_DirtyAlley1x1_1b58f0bf.SC4Lot",
        "NBVC_DirtyAlley2x1_fb598245.SC4Lot",
        "NBVC_DirtyAlley3x1_5b598519.SC4Lot",
        "NBVC_DirtyAlley3x1_Basketball_5b598cc9.SC4Lot",
        "NBVC_DirtyAlleyCorner_5b598651.SC4Lot"
      ).map(sampleRoot.resolve)

    if samples.exists(path => !Files.exists(path)) then
      println(s"Skipping local Dirty Alley display-order integration test; missing $sampleRoot")
    else
      val packages =
        samples.map { sample =>
          val index = DbpfIndexReader.readIndex(sample).fold(
            diagnostic => fail(s"Could not index sample file: ${diagnostic.message}"),
            value => value
          )
          DbpfPackageIndex(
            PluginFile(
              sample,
              plugins.relativize(sample),
              PluginFileKind.Sc4Lot,
              PluginFileState.Enabled,
              Files.size(sample),
              Files.getLastModifiedTime(sample).toMillis
            ),
            index
          )
        }
      val tgiIndex = TgiIndex.fromPackages(packages)
      val packageSnapshots =
        packages.map { packageIndex =>
          val snapshots = DbpfIndexReader.readExemplarSnapshots(packageIndex.file.path, VanillaMenuEntryIndexer.InterestingProperties).fold(
            diagnostic => fail(s"Could not read exemplar snapshots: ${diagnostic.message}"),
            value => value
          )
          packageIndex -> snapshots
        }
      val lotBindingIndex = CatalogLotBindingIndex.fromSnapshots(packageSnapshots, tgiIndex)
      val assignments =
        Vector(
          buildingAssignment("1B58F0BF"),
          buildingAssignment("FB598245"),
          buildingAssignment("5B598519"),
          buildingAssignment("5B598CC9"),
          buildingAssignment("5B598651")
        )
      val result = EntryDisplayResolver.resolve(assignments, tgiIndex, lotBindingIndex)
      val displays = assignments.map(result.displayFor)
      val labels = displays.map(_.label)

      assertEquals(
        labels.toSet,
        Set("Dirty Alley 1x1", "Dirty Alley Corner", "Dirty Alley 2x1", "Dirty Alley 3x1", "Dirty Alley Basketball")
      )
      assert(displays.forall(_.itemOrder.contains(0x00000037)))
      assertEquals(result.displayFor(assignments.last).description, Some("Dirty Alley Corner 1x1"))
      assertEquals(result.displayFor(assignments.last).catalogLotSize.map(_.sortKey), Some((1, 1, 1)))
  }

  test("resolves commercial building catalog hints for local CS$ ploppables") {
    val plugins = LocalTestPaths.pluginsFolder
    val commercial = plugins.resolve("300-commercial")
    val samples =
      Vector(
        "F4C6979D" -> commercial.resolve("dk1.convenience-stores-2.1.0.sc4pac/Small Stores 2/LM1x2_Kwik E Mart_f4c6979d.SC4Lot"),
        "F4B6B60F" -> commercial.resolve("dk1.convenience-stores.1.0.sc4pac/LM1x2_Convenience Store_f4b6b60f.SC4Lot"),
        "B4B40124" -> commercial.resolve("dk1.convenience-stores.1.0.sc4pac/LM2x2_Convenience Pump_b4b40124.SC4Lot"),
        "B65A1DFE" -> commercial.resolve("dk1.small-restaurant.1.0.sc4pac/LM1x2_TacoJohn's_b65a1dfe.SC4Lot"),
        "B65A1F4D" -> commercial.resolve("dk1.small-restaurant.1.0.sc4pac/LM1x2_Subway_b65a1f4d.SC4Lot"),
        "75FBE679" -> commercial.resolve("dk1.diners-2.1.0.sc4pac/LM2x1_LittleChef_75fbe679.SC4Lot"),
        "D65A9309" -> commercial.resolve("dk1.small-restaurant.1.0.sc4pac/LM1x2_Domino's_d65a9309.SC4Lot"),
        "766C89B0" -> commercial.resolve("dk1.deli.1.0.sc4pac/LM1x2_Deli_766c89b0.SC4Lot"),
        "D63011E1" -> commercial.resolve("dk1.retro-kroger.1.0.sc4pac/LM2x3_Kroger_d63011e1.SC4Lot"),
        "75FBADC0" -> commercial.resolve("dk1.diners-2.1.0.sc4pac/LM2x2_StudioDiner_75fbadc0.SC4Lot"),
        "93898C55" -> commercial.resolve("dk1.monroe-place.1.0.sc4pac/LM4x3_MonroePlop_93898c55.SC4Lot"),
        "F49BA2C1" -> commercial.resolve("dk1.dillards.1.0.sc4pac/LM5x4_Dillards  plop_f49ba2c1.SC4Lot"),
        "56E49A4E" -> commercial.resolve("dk1.diners-3.1.0.sc4pac/LM2x1_Rick'sCafe_56e49a4e.SC4Lot")
      )

    if samples.exists { case (_, path) => !Files.exists(path) } then
      println(s"Skipping local CS$$ ploppable display-order integration test; missing one of ${samples.map(_._2).mkString(", ")}")
    else
      val packages =
        samples.map { case (_, sample) =>
          val index = DbpfIndexReader.readIndex(sample).fold(
            diagnostic => fail(s"Could not index sample file: ${diagnostic.message}"),
            value => value
          )
          DbpfPackageIndex(
            PluginFile(
              sample,
              plugins.relativize(sample),
              PluginFileKind.Sc4Lot,
              PluginFileState.Enabled,
              Files.size(sample),
              Files.getLastModifiedTime(sample).toMillis
            ),
            index
          )
        }
      val tgiIndex = TgiIndex.fromPackages(packages)
      val packageSnapshots =
        packages.map { packageIndex =>
          val snapshots = DbpfIndexReader.readExemplarSnapshots(packageIndex.file.path, VanillaMenuEntryIndexer.InterestingProperties).fold(
            diagnostic => fail(s"Could not read exemplar snapshots: ${diagnostic.message}"),
            value => value
          )
          packageIndex -> snapshots
        }
      val lotBindingIndex = CatalogLotBindingIndex.fromSnapshots(packageSnapshots, tgiIndex)
      val assignments = samples.map { case (instanceId, _) => buildingAssignment("73156766", instanceId) }
      val result = EntryDisplayResolver.resolve(assignments, tgiIndex, lotBindingIndex)
      val displays = assignments.map(result.displayFor)
      val labels = displays.map(_.label)

      assertEquals(
        labels.toSet,
        Set(
          "Kwik E Mart",
          "Convenience Store",
          "Taco John's",
          "Subway",
          "Little Chef Diner",
          "Domino's",
          "Deli",
          "Kroger",
          "Studio Diner",
          "Monroe Place",
          "Dillards",
          "Rick's Cafe"
        )
      )
      assert(displays.forall(_.itemOrder.contains(1)))
      assertEquals(result.displayFor(assignments.head).plopCost, Some(100L))
      assertEquals(result.displayFor(assignments.head).worth, Some(103L))
      val kroger = result.displayFor(buildingAssignment("73156766", "D63011E1"))
      assertEquals(kroger.plopCost, Some(1000L))
      assertEquals(kroger.catalogLotSize.map(_.sortKey), Some((6, 2, 3)))
  }

  test("marks local zero Lot Resource Key building displays as blocked") {
    val plugins = LocalTestPaths.pluginsFolder
    val sample = plugins.resolve("300-commercial/pclark06.hotels-motels.2.1.sc4pac/Model 6 - Midcentury Art Deco/PC Masters Inn-0x6534284a-0xbf2aa679-0x5412a34c.SC4Desc")

    if !Files.exists(sample) then
      println(s"Skipping local PC Masters Inn blocker integration test; missing $sample")
    else
      val index = DbpfIndexReader.readIndex(sample).fold(
        diagnostic => fail(s"Could not index sample file: ${diagnostic.message}"),
        value => value
      )
      val packageIndex =
        DbpfPackageIndex(
          PluginFile(
            sample,
            plugins.relativize(sample),
            PluginFileKind.Sc4Desc,
            PluginFileState.Enabled,
            Files.size(sample),
            Files.getLastModifiedTime(sample).toMillis
          ),
          index
        )
      val assignment = buildingAssignment("BF2AA679", "5412A34C")
      val display = EntryDisplayResolver.resolve(Vector(assignment), TgiIndex.fromPackages(Vector(packageIndex))).displayFor(assignment)

      assertEquals(display.label, "PC Masters Inn")
      assertEquals(display.blocked, true)
  }

  test("marks building submenu patch targets without Lot Resource Key as blocked") {
    val root = Files.createTempDirectory("sc4-entry-display-missing-lot-key-blocker")
    val path = root.resolve("cam-blocker.dat")
    Files.write(path, Array[Byte](1, 2, 3))
    val target = TgiKey(TgiKey.ExemplarType, 0x07bddf1c, 0x298f0000)
    val file =
      PluginFile(
        path,
        root.relativize(path),
        PluginFileKind.Dat,
        PluginFileState.Enabled,
        Files.size(path),
        Files.getLastModifiedTime(path).toMillis
      )
    val packageIndex =
      DbpfPackageIndex(file, DbpfIndex(Vector(DbpfEntryRef(target, ResourceKind.Exemplar, target.display))))
    val snapshot =
      ExemplarPropertySnapshot(
        entryTgi = target,
        isCohort = false,
        parent = TgiKey.DbdfDirectory,
        properties = Map(
          Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.Building)),
          Sc4SubmenuProperties.ItemName -> DbpfPropertyValue.Single("CAM hidden building"),
          Sc4SubmenuProperties.UserVisible -> DbpfPropertyValue.Single("false")
        )
      )
    val key = EntryDisplayKey(PatchedItemKind.Building, target)

    val result =
      EntryDisplayResolver.resolveKeys(
        Vector(key),
        TgiIndex.fromPackages(Vector(packageIndex)),
        CatalogLotBindingIndex.Empty,
        EntryDisplayResourceCache(),
        Map(target -> snapshot)
      )
    val display = result.displayForKey(key)

    assertEquals(display.label, "CAM hidden building")
    assertEquals(display.blocked, true)
    assertEquals(display.blockedReason, Some(EntryBlockedReason.MissingLotResourceKey))
  }

  test("does not mark Conditional Building false direct building submenu replacements as blocked when a lot key exists") {
    val root = Files.createTempDirectory("sc4-entry-display-user-visible-replacement")
    val path = root.resolve("cam-replacement.dat")
    Files.write(path, Array[Byte](1, 2, 3))
    val target = TgiKey(TgiKey.ExemplarType, 0x07bddf1c, 0x8ed460e1)
    val lotResourceKey = 0x2a635ae0
    val file =
      PluginFile(
        path,
        root.relativize(path),
        PluginFileKind.Dat,
        PluginFileState.Enabled,
        Files.size(path),
        Files.getLastModifiedTime(path).toMillis
      )
    val packageIndex =
      DbpfPackageIndex(file, DbpfIndex(Vector(DbpfEntryRef(target, ResourceKind.Exemplar, target.display))))
    val snapshot =
      ExemplarPropertySnapshot(
        entryTgi = target,
        isCohort = false,
        parent = TgiKey.DbdfDirectory,
        properties = Map(
          Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.Building)),
          Sc4SubmenuProperties.ItemName -> DbpfPropertyValue.Single("CAM replacement building"),
          Sc4SubmenuProperties.UserVisible -> DbpfPropertyValue.Single("false"),
          Sc4SubmenuProperties.BuildingSubmenus -> DbpfPropertyValue.Single(Hex.u32(0xce21dbeb)),
          Sc4SubmenuProperties.LotResourceKey -> DbpfPropertyValue.Single(Hex.u32(lotResourceKey))
        )
      )
    val key = EntryDisplayKey(PatchedItemKind.Building, target)

    val result =
      EntryDisplayResolver.resolveKeys(
        Vector(key),
        TgiIndex.fromPackages(Vector(packageIndex)),
        CatalogLotBindingIndex.Unresolved,
        EntryDisplayResourceCache(),
        Map(target -> snapshot)
      )
    val display = result.displayForKey(key)

    assertEquals(display.label, "CAM replacement building")
    assertEquals(display.blocked, false)
    assertEquals(display.blockedReason, None)
  }

  private def buildingAssignment(instanceId: String): MenuEntryAssignment =
    buildingAssignment("07BDDF1C", instanceId)

  private def buildingAssignment(groupId: String, instanceId: String): MenuEntryAssignment =
    MenuEntryAssignment(
      parentId = "0xED163CF1",
      itemKind = PatchedItemKind.Building,
      buttonClass = None,
      target = PatchTargetReference(u32(groupId), u32(instanceId)),
      patchTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 1),
      patchFile = Path.of("nbvc.dirty-alleys.dat"),
      sourcePropertyId = Sc4SubmenuProperties.BuildingSubmenus
    )

  private def vanillaEntryWithIcon(target: TgiKey, iconInstance: Int, path: Path): VanillaMenuEntry =
    VanillaMenuEntry(
      parentId = "0x0825D627",
      itemKind = PatchedItemKind.Building,
      placement = VanillaMenuPlacement(
        menuId = "0x0825D627",
        menuLabel = "Fire",
        source = VanillaMenuPlacementSource.ItemSubmenu,
        sourceValue = "0x0825D627"
      ),
      targetTgi = target,
      sourcePath = path,
      sourceFile = path,
      sourceState = PluginFileState.Enabled,
      sourcePropertyId = Sc4SubmenuProperties.ItemSubmenu,
      displayProperties = Map(
        Sc4SubmenuProperties.ItemIcon -> DbpfPropertyValue.Single(Hex.u32(iconInstance)),
        Sc4SubmenuProperties.ItemName -> DbpfPropertyValue.Single(target.iid.toString)
      ),
      entryOrdinal = 0
    )

  private def vanillaEntryWithNameKey(target: TgiKey, nameKey: TgiKey, path: Path): VanillaMenuEntry =
    vanillaEntryWithIcon(target, 0, path).copy(
      displayProperties = Map(
        Sc4SubmenuProperties.UserVisibleNameKey -> DbpfPropertyValue.Multi(
          Vector(Hex.u32(nameKey.tid), Hex.u32(nameKey.gid), Hex.u32(nameKey.iid))
        )
      )
    )

  private def pluginFile(root: Path, path: Path): PluginFile =
    PluginFile(
      path,
      root.relativize(path),
      PluginFileKind.Dat,
      PluginFileState.Enabled,
      Files.size(path),
      Files.getLastModifiedTime(path).toMillis
    )

  private def u32(value: String): Int =
    Hex.parseU32(value).fold(error => fail(s"Invalid test hex value $value: $error"), identity)

  private def spanDetail(spans: Vector[ch.jevans.sc4menu.perf.PerformanceSpan], label: String, key: String): Option[String] =
    spans
      .find(_.label == label)
      .flatMap(_.details.collectFirst { case (`key`, value) => value.toString })

  private final class RecordingTgiLookup(delegate: TgiLookup) extends TgiLookup:
    var sameInstanceCalls: Int = 0
    var sameInstanceBatchSizes: Vector[Int] = Vector.empty

    override def occurrences(tgi: TgiKey): Vector[TgiOccurrence] =
      delegate.occurrences(tgi)

    override def hasImageOccurrenceIndex: Boolean =
      delegate.hasImageOccurrenceIndex

    override def effectiveOccurrence(tgi: TgiKey): Option[TgiOccurrence] =
      delegate.effectiveOccurrence(tgi)

    override def imageOccurrencesWithInstance(path: Path, instanceId: Int): Vector[TgiOccurrence] =
      sameInstanceCalls += 1
      delegate.imageOccurrencesWithInstance(path, instanceId)

    override def imageOccurrencesWithInstances(requests: Set[(Path, Int)]): Map[(Path, Int), Vector[TgiOccurrence]] =
      sameInstanceBatchSizes = sameInstanceBatchSizes :+ requests.size
      delegate.imageOccurrencesWithInstances(requests)
end EntryDisplayResolverSuite

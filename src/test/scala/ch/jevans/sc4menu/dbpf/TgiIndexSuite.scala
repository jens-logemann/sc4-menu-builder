package ch.jevans.sc4menu.dbpf

import ch.jevans.sc4menu.dbpf.{CompositeTgiLookup, DbpfEntryRef, DbpfIndex, DbpfPackageIndex, TgiIndex, TgiLookup, TgiOccurrence}
import ch.jevans.sc4menu.model.{ResourceKind, TgiKey}
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState}

import java.nio.file.Path

class TgiIndexSuite extends munit.FunSuite:
  test("keeps duplicate TGIs in load order and exposes effective occurrence") {
    val tgi = TgiKey(TgiKey.ExemplarType, 1, 2)
    val first = pkg("a.dat", DbpfEntryRef(tgi, ResourceKind.Exemplar, "first"))
    val second = pkg("z.dat", DbpfEntryRef(tgi, ResourceKind.Exemplar, "second"))

    val index = TgiIndex.fromPackages(Vector(first, second))

    assertEquals(index.occurrences(tgi).map(_.file.relativePath.toString), Vector("a.dat", "z.dat"))
    assertEquals(index.effectiveOccurrence(tgi).map(_.file.relativePath.toString), Some("z.dat"))
    assertEquals(index.duplicateTgis.size, 1)
    assertEquals(index.overrideChains.head.overwritten.map(_.file.relativePath.toString), Vector("a.dat"))
    assertEquals(index.overrideChains.head.effective.file.relativePath.toString, "z.dat")
  }

  test("keeps duplicate TGIs in entry order within the same package") {
    val tgi = TgiKey(TgiKey.ExemplarType, 1, 2)
    val other = TgiKey(TgiKey.ExemplarType, 1, 3)
    val packageIndex = pkg(
      "combined.dat",
      DbpfEntryRef(tgi, ResourceKind.Exemplar, "first"),
      DbpfEntryRef(other, ResourceKind.Exemplar, "other"),
      DbpfEntryRef(tgi, ResourceKind.Exemplar, "second")
    )

    val index = TgiIndex.fromPackages(Vector(packageIndex))

    assertEquals(index.occurrences(tgi).map(_.entryOrdinal), Vector(0, 2))
    assertEquals(index.effectiveOccurrence(tgi).map(_.entryOrdinal), Some(2))
  }

  test("prepends packages to an existing suffix index while preserving combined load order") {
    val shared = TgiKey(TgiKey.ExemplarType, 1, 2)
    val pluginOnly = TgiKey(TgiKey.ExemplarType, 1, 3)
    val core = pkg("SimCity_1.dat", DbpfEntryRef(shared, ResourceKind.Exemplar, "core"))
    val firstPlugin = pkg("Plugins/a.dat", DbpfEntryRef(pluginOnly, ResourceKind.Exemplar, "plugin-only"))
    val secondPlugin = pkg("Plugins/z.dat", DbpfEntryRef(shared, ResourceKind.Exemplar, "plugin-override"))

    val expected = TgiIndex.fromPackages(Vector(core, firstPlugin, secondPlugin))
    val suffix = TgiIndex.fromPackages(Vector(firstPlugin, secondPlugin))
    val merged = TgiIndex.prependPackages(Vector(core), suffix)

    assertEquals(merged.occurrences(shared).map(_.file.relativePath.toString), expected.occurrences(shared).map(_.file.relativePath.toString))
    assertEquals(merged.occurrences(pluginOnly).map(_.loadOrderKey), expected.occurrences(pluginOnly).map(_.loadOrderKey))
    assertEquals(merged.effectiveOccurrence(shared).map(_.file.relativePath.toString), Some("Plugins/z.dat"))
  }

  test("composite lookup preserves combined effective occurrence without materializing suffix copies") {
    val shared = TgiKey(TgiKey.ExemplarType, 1, 2)
    val coreOnly = TgiKey(TgiKey.ExemplarType, 1, 4)
    val pluginOnly = TgiKey(TgiKey.ExemplarType, 1, 3)
    val core = pkg("SimCity_1.dat", DbpfEntryRef(shared, ResourceKind.Exemplar, "core"), DbpfEntryRef(coreOnly, ResourceKind.Exemplar, "core-only"))
    val firstPlugin = pkg("Plugins/a.dat", DbpfEntryRef(pluginOnly, ResourceKind.Exemplar, "plugin-only"))
    val secondPlugin = pkg("Plugins/z.dat", DbpfEntryRef(shared, ResourceKind.Exemplar, "plugin-override"))

    val lookup = CompositeTgiLookup(
      prefix = TgiIndex.fromPackages(Vector(core)),
      suffix = TgiIndex.fromPackages(Vector(firstPlugin, secondPlugin)),
      suffixPackageOrdinalOffset = 1
    )

    assertEquals(lookup.occurrences(shared).map(_.file.relativePath.toString), Vector("SimCity_1.dat", "Plugins/z.dat"))
    assertEquals(lookup.occurrences(shared).map(_.packageOrdinal), Vector(0, 2))
    assertEquals(lookup.occurrences(pluginOnly).map(_.packageOrdinal), Vector(1))
    assertEquals(lookup.effectiveOccurrence(shared).map(_.file.relativePath.toString), Some("Plugins/z.dat"))
    assertEquals(lookup.effectiveOccurrence(coreOnly).map(_.file.relativePath.toString), Some("SimCity_1.dat"))
  }

  test("batched occurrence lookup preserves load order and empty keys") {
    val shared = TgiKey(TgiKey.ExemplarType, 1, 2)
    val onlyFirst = TgiKey(TgiKey.ExemplarType, 1, 3)
    val onlySecond = TgiKey(TgiKey.PngType, 2, 4)
    val missing = TgiKey(TgiKey.ExemplarType, 9, 9)
    val first = pkg("a.dat", DbpfEntryRef(shared, ResourceKind.Exemplar, "first"), DbpfEntryRef(onlyFirst, ResourceKind.Exemplar, "only-first"))
    val second = pkg("z.dat", DbpfEntryRef(shared, ResourceKind.Exemplar, "second"), DbpfEntryRef(onlySecond, ResourceKind.PngImage, "only-second"))

    val index = TgiIndex.fromPackages(Vector(first, second))
    val result = index.occurrencesFor(Set(shared, onlyFirst, onlySecond, missing))

    assertEquals(result(shared).map(_.file.relativePath.toString), Vector("a.dat", "z.dat"))
    assertEquals(result(onlyFirst).map(_.file.relativePath.toString), Vector("a.dat"))
    assertEquals(result(onlySecond).map(_.file.relativePath.toString), Vector("z.dat"))
    assertEquals(result(missing), Vector.empty)
  }

  test("composite batched occurrence lookup calls prefix and suffix in batches") {
    val shared = TgiKey(TgiKey.ExemplarType, 1, 2)
    val prefixOnly = TgiKey(TgiKey.ExemplarType, 1, 3)
    val suffixOnly = TgiKey(TgiKey.ExemplarType, 1, 4)
    val missing = TgiKey(TgiKey.ExemplarType, 1, 5)
    val prefix = RecordingLookup(
      Map(
        shared -> Vector(occ("core.dat", shared, packageOrdinal = 0)),
        prefixOnly -> Vector(occ("core.dat", prefixOnly, packageOrdinal = 0, entryOrdinal = 1))
      )
    )
    val suffix = RecordingLookup(
      Map(
        shared -> Vector(occ("plugins/z.dat", shared, packageOrdinal = 0)),
        suffixOnly -> Vector(occ("plugins/z.dat", suffixOnly, packageOrdinal = 0, entryOrdinal = 1))
      )
    )

    val lookup = CompositeTgiLookup(prefix, suffix, suffixPackageOrdinalOffset = 1)
    val result = lookup.occurrencesFor(Set(shared, prefixOnly, suffixOnly, missing))

    assertEquals(result(shared).map(_.file.relativePath.toString), Vector("core.dat", "plugins/z.dat"))
    assertEquals(result(shared).map(_.packageOrdinal), Vector(0, 1))
    assertEquals(result(prefixOnly).map(_.file.relativePath.toString), Vector("core.dat"))
    assertEquals(result(suffixOnly).map(_.file.relativePath.toString), Vector("plugins/z.dat"))
    assertEquals(result(suffixOnly).map(_.packageOrdinal), Vector(1))
    assertEquals(result(missing), Vector.empty)
    assertEquals(prefix.occurrencesForCalls, 1)
    assertEquals(suffix.occurrencesForCalls, 1)
    assertEquals(prefix.occurrencesCalls, 0)
    assertEquals(suffix.occurrencesCalls, 0)
  }

  test("indexes image occurrences by source file and instance ID") {
    val png = TgiKey(TgiKey.PngType, 0x12345678, 0xabcdef01)
    val fsh = TgiKey(TgiKey.FshType, 0x87654321, 0xabcdef01)
    val exemplar = TgiKey(TgiKey.ExemplarType, 0x12345678, 0xabcdef01)
    val first = pkg("a.dat", DbpfEntryRef(png, ResourceKind.PngImage, "png"))
    val second = pkg(
      "b.dat",
      DbpfEntryRef(fsh, ResourceKind.FshImage, "fsh"),
      DbpfEntryRef(exemplar, ResourceKind.Exemplar, "exemplar")
    )

    val index = TgiIndex.fromPackages(Vector(first, second))

    assertEquals(index.imageOccurrencesWithInstance(Path.of("a.dat"), 0xabcdef01).map(_.tgi), Vector(png))
    assertEquals(index.imageOccurrencesWithInstance(Path.of("b.dat"), 0xabcdef01).map(_.tgi), Vector(fsh))
    assertEquals(index.imageOccurrencesWithInstance(Path.of("b.dat"), 0x22222222), Vector.empty)
  }

  test("image occurrence lookup keeps source entry order and ignores non-image TGIs with the same instance") {
    val instance = 0xabcdef01
    val png = TgiKey(TgiKey.PngType, 0x12345678, instance)
    val exemplar = TgiKey(TgiKey.ExemplarType, 0x12345678, instance)
    val fsh = TgiKey(TgiKey.FshType, 0x87654321, instance)
    val packageIndex = pkg(
      "icons.dat",
      DbpfEntryRef(png, ResourceKind.PngImage, "png"),
      DbpfEntryRef(exemplar, ResourceKind.Exemplar, "exemplar"),
      DbpfEntryRef(fsh, ResourceKind.FshImage, "fsh")
    )

    val index = TgiIndex.fromPackages(Vector(packageIndex))

    assertEquals(index.imageOccurrencesWithInstance(Path.of("icons.dat"), instance).map(_.tgi), Vector(png, fsh))
  }

  private def pkg(name: String, entries: DbpfEntryRef*): DbpfPackageIndex =
    DbpfPackageIndex(
      file = pluginFile(name),
      index = DbpfIndex(entries.toVector)
    )

  private def occ(
      name: String,
      tgi: TgiKey,
      packageOrdinal: Int = 0,
      entryOrdinal: Int = 0,
      kind: ResourceKind = ResourceKind.Exemplar
  ): TgiOccurrence =
    TgiOccurrence(
      tgi = tgi,
      kind = kind,
      file = pluginFile(name),
      packageOrdinal = packageOrdinal,
      entryOrdinal = entryOrdinal
    )

  private def pluginFile(name: String): PluginFile =
    PluginFile(
      path = Path.of(name),
      relativePath = Path.of(name),
      kind = PluginFileKind.Dat,
      state = PluginFileState.Enabled,
      sizeBytes = 0,
      modifiedMillis = 0
    )

  private final class RecordingLookup(values: Map[TgiKey, Vector[TgiOccurrence]]) extends TgiLookup:
    var occurrencesCalls: Int = 0
    var occurrencesForCalls: Int = 0

    override def occurrences(tgi: TgiKey): Vector[TgiOccurrence] =
      occurrencesCalls += 1
      values.getOrElse(tgi, Vector.empty)

    override def occurrencesFor(tgis: Set[TgiKey]): Map[TgiKey, Vector[TgiOccurrence]] =
      occurrencesForCalls += 1
      tgis.iterator.map(tgi => tgi -> values.getOrElse(tgi, Vector.empty)).toMap

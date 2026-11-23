package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.dbpf.{DbpfEntryRef, DbpfIndex, DbpfPackageIndex, DbpfPropertyValue, ExemplarPropertySnapshot, TgiIndex}
import ch.jevans.sc4menu.menu.{NativeFloraOrdering, PatchedItemKind}
import ch.jevans.sc4menu.model.{ExemplarTypes, ResourceKind, Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState}

import java.nio.file.Path

class NativeFloraOrderingSuite extends munit.FunSuite:
  test("orders effective Flora candidates by native source bucket within each source") {
    val largePlane = flora("5F830021")
    val willow = flora("5F83000C")
    val ceder = flora("5F83000E")
    val packageIndex =
      packageWithEntries(
        "simfox.dat",
        Vector(largePlane, willow, ceder)
      )
    val snapshots =
      Vector(
        snapshot(largePlane, entryOrdinal = 0),
        snapshot(willow, entryOrdinal = 1),
        snapshot(ceder, entryOrdinal = 2)
      )
    val tgiIndex = TgiIndex.fromPackages(Vector(packageIndex))

    val ordering = NativeFloraOrdering.fromResolvedSnapshots(Vector(packageIndex -> snapshots), tgiIndex)

    assertEquals(ordering.orderKey(PatchedItemKind.Flora, willow), Some(0L))
    assertEquals(ordering.orderKey(PatchedItemKind.Flora, ceder), Some(1L))
    assertEquals(ordering.orderKey(PatchedItemKind.Flora, largePlane), Some(2L))
  }

  test("uses native bucket order before numeric TGI order") {
    val lowInstance = flora("00000001")
    val bucketZero = flora("000000C1")
    val packageIndex =
      packageWithEntries(
        "bucket.dat",
        Vector(lowInstance, bucketZero)
      )
    val snapshots =
      Vector(
        snapshot(lowInstance, entryOrdinal = 0),
        snapshot(bucketZero, entryOrdinal = 1)
      )
    val tgiIndex = TgiIndex.fromPackages(Vector(packageIndex))

    val ordering = NativeFloraOrdering.fromResolvedSnapshots(Vector(packageIndex -> snapshots), tgiIndex)

    assertEquals(ordering.orderKey(PatchedItemKind.Flora, bucketZero), Some(0L))
    assertEquals(ordering.orderKey(PatchedItemKind.Flora, lowInstance), Some(1L))
  }

  test("uses reverse insertion order for same native source bucket") {
    val earlier = flora("00000001")
    val later = flora("000000C2")
    val packageIndex =
      packageWithEntries(
        "collision.dat",
        Vector(earlier, later)
      )
    val snapshots =
      Vector(
        snapshot(earlier, entryOrdinal = 0),
        snapshot(later, entryOrdinal = 1)
      )
    val tgiIndex = TgiIndex.fromPackages(Vector(packageIndex))

    val ordering = NativeFloraOrdering.fromResolvedSnapshots(Vector(packageIndex -> snapshots), tgiIndex)

    assertEquals(ordering.orderKey(PatchedItemKind.Flora, later), Some(0L))
    assertEquals(ordering.orderKey(PatchedItemKind.Flora, earlier), Some(1L))
  }

  test("ignores overwritten Flora snapshots when building native order") {
    val target = flora("5F83000C")
    val earlier = packageWithEntries("a.dat", Vector(target))
    val later = packageWithEntries("z.dat", Vector(target))
    val snapshots = Vector(snapshot(target, entryOrdinal = 0))
    val tgiIndex = TgiIndex.fromPackages(Vector(earlier, later))

    val ordering =
      NativeFloraOrdering.fromResolvedSnapshots(
        Vector(earlier -> snapshots, later -> snapshots),
        tgiIndex
      )

    assertEquals(ordering.orderByTarget, Map(target -> 0L))
  }

  private def packageWithEntries(path: String, tgis: Vector[TgiKey]): DbpfPackageIndex =
    DbpfPackageIndex(
      PluginFile(Path.of(path), Path.of(path), PluginFileKind.Dat, PluginFileState.Enabled, 0L, 0L),
      DbpfIndex(tgis.map(tgi => DbpfEntryRef(tgi, ResourceKind.Exemplar, tgi.display)))
    )

  private def snapshot(tgi: TgiKey, entryOrdinal: Int): ExemplarPropertySnapshot =
    ExemplarPropertySnapshot(
      entryTgi = tgi,
      isCohort = false,
      parent = TgiKey.DbdfDirectory,
      properties = Map(
        Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(f"0x${ExemplarTypes.Flora}%08X")
      ),
      entryOrdinal = entryOrdinal
    )

  private def flora(iidHex: String): TgiKey =
    TgiKey(TgiKey.ExemplarType, 0xe83e0437, java.lang.Integer.parseUnsignedInt(iidHex, 16))
end NativeFloraOrderingSuite

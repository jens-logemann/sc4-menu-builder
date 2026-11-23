package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.dbpf.{DbpfEntryRef, DbpfIndex, DbpfPackageIndex, DbpfPropertyValue, ExemplarPropertySnapshot, TgiIndex}
import ch.jevans.sc4menu.menu.FloraCycleIndex
import ch.jevans.sc4menu.model.{ExemplarTypes, Hex, ResourceKind, Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState}

import java.nio.file.Path

class FloraCycleIndexSuite extends munit.FunSuite:
  test("links menu-visible flora exemplars to their click-cycle members by cluster IID") {
    val root = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x19620270)
    val member1 = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x19620271)
    val member2 = TgiKey(TgiKey.ExemplarType, 0x19620272, 0x19620272)
    val member3 = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x19620273)
    val pkg = packageIndex(Path.of("VIP_Or_Populus_Seasonal_MMP.dat"), Vector(root, member1, member2, member3))

    val index =
      FloraCycleIndex.fromSnapshots(
        Vector(
          pkg -> Vector(
            flora(root, nextIid = Some(0x19620271), visible = true, entryOrdinal = 0),
            flora(member1, nextIid = Some(0x19620272), visible = false, entryOrdinal = 1),
            flora(member2, nextIid = Some(0x19620273), visible = false, entryOrdinal = 2),
            flora(member3, nextIid = None, visible = false, entryOrdinal = 3)
          )
        ),
        TgiIndex.fromPackages(Vector(pkg))
      )

    val cycle = index.cycleFor(member2).get
    assertEquals(cycle.primary, root)
    assertEquals(cycle.members, Vector(root, member1, member2, member3))
    assertEquals(index.primaryFor(member3), Some(root))
    assertEquals(cycle.relatedTo(root), Vector(member1, member2, member3))
  }

  test("does not guess a cluster link when a target IID is ambiguous across packages") {
    val root = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x00000010)
    val candidate1 = TgiKey(TgiKey.ExemplarType, 0x22222222, 0x00000020)
    val candidate2 = TgiKey(TgiKey.ExemplarType, 0x33333333, 0x00000020)
    val rootPackage = packageIndex(Path.of("root.dat"), Vector(root))
    val package1 = packageIndex(Path.of("candidate-one.dat"), Vector(candidate1))
    val package2 = packageIndex(Path.of("candidate-two.dat"), Vector(candidate2))

    val index =
      FloraCycleIndex.fromSnapshots(
        Vector(
          rootPackage -> Vector(flora(root, nextIid = Some(0x00000020), visible = true)),
          package1 -> Vector(flora(candidate1, nextIid = None, visible = false)),
          package2 -> Vector(flora(candidate2, nextIid = None, visible = false))
        ),
        TgiIndex.fromPackages(Vector(rootPackage, package1, package2))
      )

    assertEquals(index.cycleFor(root), None)
  }

  test("does not fall back to an alias when resource IID candidates are ambiguous") {
    val root = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x00000010)
    val resourceCandidate1 = TgiKey(TgiKey.ExemplarType, 0x22222222, 0x00000020)
    val resourceCandidate2 = TgiKey(TgiKey.ExemplarType, 0x33333333, 0x00000020)
    val aliasCandidate = TgiKey(TgiKey.ExemplarType, 0x44444444, 0x00000030)
    val rootPackage = packageIndex(Path.of("root.dat"), Vector(root))
    val package1 = packageIndex(Path.of("candidate-one.dat"), Vector(resourceCandidate1))
    val package2 = packageIndex(Path.of("candidate-two.dat"), Vector(resourceCandidate2))
    val package3 = packageIndex(Path.of("alias-candidate.dat"), Vector(aliasCandidate))

    val index =
      FloraCycleIndex.fromSnapshots(
        Vector(
          rootPackage -> Vector(flora(root, nextIid = Some(0x00000020), visible = true)),
          package1 -> Vector(flora(resourceCandidate1, nextIid = None, visible = false)),
          package2 -> Vector(flora(resourceCandidate2, nextIid = None, visible = false)),
          package3 -> Vector(flora(aliasCandidate, nextIid = None, visible = false, exemplarId = Some(0x00000020)))
        ),
        TgiIndex.fromPackages(Vector(rootPackage, package1, package2, package3))
      )

    assertEquals(index.cycleFor(root), None)
  }

  test("does not guess a cluster link when a target IID is ambiguous inside one package") {
    val root = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x00000010)
    val candidate1 = TgiKey(TgiKey.ExemplarType, 0x22222222, 0x00000020)
    val candidate2 = TgiKey(TgiKey.ExemplarType, 0x33333333, 0x00000020)
    val pkg = packageIndex(Path.of("ambiguous.dat"), Vector(root, candidate1, candidate2))

    val index =
      FloraCycleIndex.fromSnapshots(
        Vector(
          pkg -> Vector(
            flora(root, nextIid = Some(0x00000020), visible = true, entryOrdinal = 0),
            flora(candidate1, nextIid = None, visible = false, entryOrdinal = 1),
            flora(candidate2, nextIid = None, visible = false, entryOrdinal = 2)
          )
        ),
        TgiIndex.fromPackages(Vector(pkg))
      )

    assertEquals(index.cycleFor(root), None)
  }

  test("links a flora cycle member by Exemplar ID when its resource IID differs") {
    val root = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x78da103d)
    val beforeMismatch = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x78da1044)
    val mismatchedResource = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x78de1045)
    val tail = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x78da1046)
    val pkg = packageIndex(Path.of("Or_TSC_MuretsAubrac_PLOP.dat"), Vector(root, beforeMismatch, mismatchedResource, tail))

    val index =
      FloraCycleIndex.fromSnapshots(
        Vector(
          pkg -> Vector(
            flora(root, nextIid = Some(0x78da1044), visible = true, entryOrdinal = 0),
            flora(beforeMismatch, nextIid = Some(0x78da1045), visible = false, entryOrdinal = 1),
            flora(
              mismatchedResource,
              nextIid = Some(0x78da1046),
              visible = false,
              entryOrdinal = 2,
              exemplarId = Some(0x78da1045)
            ),
            flora(tail, nextIid = None, visible = false, entryOrdinal = 3)
          )
        ),
        TgiIndex.fromPackages(Vector(pkg))
      )

    val cycle = index.cycleFor(tail).get
    assertEquals(cycle.primary, root)
    assertEquals(cycle.members, Vector(root, beforeMismatch, mismatchedResource, tail))
    assertEquals(index.primaryFor(mismatchedResource), Some(root))
    assertEquals(index.primaryFor(tail), Some(root))
  }

  test("prefers resource IID over Exemplar ID alias when both match a cluster link") {
    val root = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x4b7c2321)
    val beforeCollision = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x4b7c232f)
    val resourceMatch = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x4b7c2330)
    val aliasCollision = TgiKey(TgiKey.ExemplarType, 0xe83e0437, 0x4b7c2331)
    val pkg = packageIndex(Path.of("NBVC_Dolphin_100.dat"), Vector(root, beforeCollision, resourceMatch, aliasCollision))

    val index =
      FloraCycleIndex.fromSnapshots(
        Vector(
          pkg -> Vector(
            flora(root, nextIid = Some(0x4b7c232f), visible = true, entryOrdinal = 0),
            flora(beforeCollision, nextIid = Some(0x4b7c2330), visible = false, entryOrdinal = 1),
            flora(resourceMatch, nextIid = Some(0x4b7c2331), visible = false, entryOrdinal = 2),
            flora(aliasCollision, nextIid = None, visible = false, entryOrdinal = 3, exemplarId = Some(0x4b7c2330))
          )
        ),
        TgiIndex.fromPackages(Vector(pkg))
      )

    val cycle = index.cycleFor(resourceMatch).get
    assertEquals(cycle.primary, root)
    assertEquals(cycle.members, Vector(root, beforeCollision, resourceMatch, aliasCollision))
    assertEquals(index.primaryFor(aliasCollision), Some(root))
  }

  private def flora(
      tgi: TgiKey,
      nextIid: Option[Int],
      visible: Boolean,
      entryOrdinal: Int = 0,
      exemplarId: Option[Int] = None
  ): ExemplarPropertySnapshot =
    val visibleProperties =
      if visible then
        Map(
          Sc4SubmenuProperties.ItemIcon -> DbpfPropertyValue.Single(Hex.u32(tgi.iid)),
          Sc4SubmenuProperties.ItemButtonId -> DbpfPropertyValue.Single(Hex.u32(tgi.iid))
        )
      else Map.empty
    val clusterProperty =
      nextIid
        .map(iid => Map(Sc4SubmenuProperties.FloraClusterType -> DbpfPropertyValue.Single(Hex.u32(iid))))
        .getOrElse(Map.empty)
    val exemplarIdProperty =
      exemplarId
        .map(iid => Map(Sc4SubmenuProperties.ExemplarId -> DbpfPropertyValue.Single(Hex.u32(iid))))
        .getOrElse(Map.empty)

    ExemplarPropertySnapshot(
      entryTgi = tgi,
      isCohort = false,
      parent = TgiKey.DbdfDirectory,
      properties =
        Map(Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.Flora))) ++
          visibleProperties ++ clusterProperty ++ exemplarIdProperty,
      entryOrdinal = entryOrdinal
    )

  private def packageIndex(path: Path, tgis: Vector[TgiKey]): DbpfPackageIndex =
    DbpfPackageIndex(
      PluginFile(path, path, PluginFileKind.Dat, PluginFileState.Enabled, sizeBytes = 1L, modifiedMillis = 1L),
      DbpfIndex(tgis.map(tgi => DbpfEntryRef(tgi, ResourceKind.Exemplar, tgi.display)))
    )
end FloraCycleIndexSuite

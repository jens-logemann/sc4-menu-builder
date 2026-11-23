package ch.jevans.sc4menu.dbpf

import ch.jevans.sc4menu.dbpf.{
  DbpfEntryRef,
  DbpfIndex,
  DbpfPackageIndex,
  DbpfPropertyValue,
  ExemplarPropertyResolver,
  ExemplarPropertySnapshot,
  TgiIndex
}
import ch.jevans.sc4menu.model.{ExemplarTypes, Hex, ResourceKind, Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState}

import java.nio.file.Path

class ExemplarPropertyResolverSuite extends munit.FunSuite:
  test("inherits parent cohort properties and keeps child overrides") {
    val cohortTgi = TgiKey(TgiKey.CohortType, 0x11111111, 0x22222222)
    val childTgi = TgiKey(TgiKey.ExemplarType, 0x33333333, 0x44444444)
    val cohort =
      ExemplarPropertySnapshot(
        entryTgi = cohortTgi,
        isCohort = true,
        parent = TgiKey(0, 0, 0),
        properties = Map(
          Sc4SubmenuProperties.ExemplarType -> DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.Building)),
          Sc4SubmenuProperties.OccupantGroups -> DbpfPropertyValue.Multi(Vector("0x1500"))
        ),
        entryOrdinal = 0
      )
    val child =
      ExemplarPropertySnapshot(
        entryTgi = childTgi,
        isCohort = false,
        parent = cohortTgi,
        properties = Map(
          Sc4SubmenuProperties.ItemIcon -> DbpfPropertyValue.Single("0x12345678"),
          Sc4SubmenuProperties.OccupantGroups -> DbpfPropertyValue.Multi(Vector("0x1502"))
        ),
        entryOrdinal = 1
      )
    val pkg = packageIndex(Path.of("core.dat"), Vector(cohortTgi -> ResourceKind.Cohort, childTgi -> ResourceKind.Exemplar))

    val resolved = ExemplarPropertyResolver.resolve(Vector(pkg -> Vector(cohort, child)), TgiIndex.fromPackages(Vector(pkg)))
    val resolvedChild = resolved.head._2.last

    assertEquals(
      resolvedChild.property(Sc4SubmenuProperties.ExemplarType),
      Some(DbpfPropertyValue.Single(Hex.u32(ExemplarTypes.Building)))
    )
    assertEquals(
      resolvedChild.property(Sc4SubmenuProperties.OccupantGroups),
      Some(DbpfPropertyValue.Multi(Vector("0x1502")))
    )
  }

  private def packageIndex(path: Path, entries: Vector[(TgiKey, ResourceKind)]): DbpfPackageIndex =
    DbpfPackageIndex(
      PluginFile(path, path, PluginFileKind.Dat, PluginFileState.Enabled, sizeBytes = 1L, modifiedMillis = 1L),
      DbpfIndex(entries.map { case (tgi, kind) => DbpfEntryRef(tgi, kind, tgi.display) })
    )
end ExemplarPropertyResolverSuite

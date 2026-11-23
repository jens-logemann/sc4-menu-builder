package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.dbpf.{TgiIndex, TgiOccurrence}
import ch.jevans.sc4menu.menu.{PatchAssignment, PatchCohortDefinition, PatchTargetResolver, PatchedItemKind}
import ch.jevans.sc4menu.model.{ResourceKind, Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState}

import java.nio.file.Path

class PatchTargetResolverSuite extends munit.FunSuite:
  test("resolves patch target group/instance pairs against exemplar TGIs") {
    val targetTgi = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val occurrence = TgiOccurrence(
      tgi = targetTgi,
      kind = ResourceKind.Exemplar,
      file = PluginFile(Path.of("plugin.dat"), Path.of("plugin.dat"), PluginFileKind.Dat, PluginFileState.Enabled, 0, 0),
      packageOrdinal = 0,
      entryOrdinal = 0
    )
    val assignment = PatchAssignment(
      parentId = "0x0825D627",
      itemKind = PatchedItemKind.Building,
      buttonClass = Some(8),
      sourcePropertyId = Sc4SubmenuProperties.BuildingSubmenus
    )
    val patch = PatchCohortDefinition(
      entryTgi = TgiKey(TgiKey.CohortType, 0xb03697d1, 1),
      targetPairs = Vector("0x11111111" -> "0x22222222", "0x33333333" -> "0x44444444"),
      patchedProperties = Set(Sc4SubmenuProperties.BuildingSubmenus),
      itemOrder = None,
      assignments = Vector(assignment)
    )

    val resolution = PatchTargetResolver.resolve(Vector(patch), TgiIndex(Map(targetTgi -> Vector(occurrence))))

    assertEquals(resolution.targets.size, 2)
    assertEquals(resolution.installedCount, 1)
    assertEquals(resolution.notInstalledCount, 1)
    assertEquals(resolution.cleanupCandidates.size, 1)
    assertEquals(resolution.targets.head.effectiveOccurrence.map(_.file.relativePath), Some(Path.of("plugin.dat")))
    assert(resolution.cleanupCandidates.head.reason.contains("not installed"))
  }
end PatchTargetResolverSuite

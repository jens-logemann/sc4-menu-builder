package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.dbpf.DbpfPackageIndex
import ch.jevans.sc4menu.model.{GeneratedPatchIds, TgiKey}

import java.nio.file.Path

object MenuExportTgiReservations:
  def fromPackages(packages: Iterable[DbpfPackageIndex], output: Path): Set[TgiKey] =
    val outputPath = output.toAbsolutePath.normalize()
    packages.iterator
      .filterNot(pkg => pkg.file.path.toAbsolutePath.normalize() == outputPath)
      .flatMap(_.index.entries.iterator.map(_.tgi))
      .filter(isGeneratedOutputReservation)
      .toSet

  def isGeneratedOutputReservation(tgi: TgiKey): Boolean =
    tgi match
      case TgiKey(TgiKey.CohortType, GeneratedPatchIds.ExemplarPatchGroupId, _) =>
        true
      case TgiKey(TgiKey.LTextType, GeneratedPatchIds.GeneratedResourceGroupId, _) =>
        true
      case TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, _) =>
        true
      case TgiKey(TgiKey.ExemplarType, GeneratedMenuButton.ExemplarGroupId, _) =>
        true
      case TgiKey(TgiKey.LTextType, GeneratedMenuButton.NameLTextGroupId, _) =>
        true
      case TgiKey(TgiKey.LTextType, GeneratedMenuButton.DescriptionLTextGroupId, _) =>
        true
      case _ =>
        false

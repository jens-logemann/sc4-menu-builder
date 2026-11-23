package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.dbpf.{DbpfIndexReader, DbpfPackageIndex, ExemplarProperties, ExemplarPropertyResolver, ExemplarPropertySnapshot, ImageResourceSnapshot, TgiIndex}
import ch.jevans.sc4menu.model.{CoreGameMenuGroups, ExemplarTypes, Hex, ResourceKind, Sc4SubmenuProperties, TgiKey, TopLevelMenuIds}
import ch.jevans.sc4menu.scan.ScanDiagnostic

final case class CoreMenuIconResolution(
    parentIcons: Map[String, ImageResourceSnapshot],
    groupIcons: Map[String, ImageResourceSnapshot],
    diagnostics: Vector[ScanDiagnostic]
):
  def parentIcon(parentId: String): Option[ImageResourceSnapshot] =
    parentIcons.get(parentId)

  def groupIcon(label: String): Option[ImageResourceSnapshot] =
    groupIcons.get(label)

object CoreMenuIconResolver:
  private val CoreUiPngGroupId: Int = 0x00000001
  private val CoreIconGroupId: Int = 0x891b0e1a

  // Some Maxis catalog buttons use core IDs that differ from the DLL fallback menu IDs.
  private val PreferredParentIconInstances: Map[Int, Int] =
    Map(
      TopLevelMenuIds.Flora -> 0x8a9ab9f3,
      TopLevelMenuIds.Residential -> 0x14215ec7,
      TopLevelMenuIds.Commercial -> 0x14215ec1,
      TopLevelMenuIds.Industrial -> 0x14215ec3,
      TopLevelMenuIds.Road -> 0x8a3ed771
    )

  // These are the round in-game main menu button strips in SimCity_1.dat.
  private val PreferredGroupIconInstances: Map[String, Int] =
    Map(
      CoreGameMenuGroups.LandscapeTools.label -> 0x14215e21,
      CoreGameMenuGroups.ZoneTools.label -> 0x14215e22,
      CoreGameMenuGroups.TransportationTools.label -> 0x14215e23,
      CoreGameMenuGroups.UtilitiesTools.label -> 0x14215e24,
      CoreGameMenuGroups.CivicTools.label -> 0x14215e25
    )

  private val InterestingProperties: Set[Int] =
    SubmenuPackageDiscovery.InterestingProperties ++ VanillaMenuRules.InterestingProperties + Sc4SubmenuProperties.ExemplarName

  def resolve(corePackages: Vector[DbpfPackageIndex]): CoreMenuIconResolution =
    val descriptors = CoreMenuIconCatalog.ParentIconDescriptors ++ CoreMenuIconCatalog.GroupIconDescriptors
    val requested = descriptors.map(_._2.entryTgi).toSet
    val diagnostics = Vector.newBuilder[ScanDiagnostic]
    val images = Vector.newBuilder[ImageResourceSnapshot]
    corePackages.foreach { packageIndex =>
      val targets = packageIndex.index.entries.iterator.map(_.tgi).filter(requested.contains).toSet
      if targets.nonEmpty then
        DbpfIndexReader.readImageResourcesDetailed(packageIndex.file.path, targets) match
          case Right(found) =>
            images ++= found.snapshots
            diagnostics ++= found.failures.map(_.diagnostic(packageIndex.file.path))
          case Left(error)  => diagnostics += error
    }
    val byTgi = images.result().groupBy(_.entryTgi).view.mapValues(_.head).toMap
    def resolved(entries: Vector[(String, CoreMenuIconDescriptor)]): Map[String, ImageResourceSnapshot] =
      entries.flatMap { case (key, descriptor) => byTgi.get(descriptor.entryTgi).map(key -> _) }.toMap
    val parents = resolved(CoreMenuIconCatalog.ParentIconDescriptors)
    val groups = resolved(CoreMenuIconCatalog.GroupIconDescriptors)
    val directDiagnostics = diagnostics.result()
    if parents.size == CoreMenuIconCatalog.ParentIconDescriptors.size && groups.size == CoreMenuIconCatalog.GroupIconDescriptors.size then
      CoreMenuIconResolution(parents, groups, directDiagnostics)
    else
      // Preserve catalog/representative fallback for installations lacking an exact known resource.
      val fallback = resolveFromCatalog(corePackages)
      CoreMenuIconResolution(fallback.parentIcons ++ parents, fallback.groupIcons ++ groups, (directDiagnostics ++ fallback.diagnostics).distinct)

  private def resolveFromCatalog(corePackages: Vector[DbpfPackageIndex]): CoreMenuIconResolution =
    val snapshotResults =
      corePackages
        .filter(_.hasKind(ResourceKind.Exemplar))
        .map(packageIndex =>
          DbpfIndexReader
            .readExemplarSnapshotsDetailed(packageIndex.file.path, InterestingProperties)
            .map(packageIndex -> _)
        )
    val rawSnapshots = snapshotResults.collect { case Right((pkg, value)) => pkg -> value.snapshots }
    val snapshots = ExemplarPropertyResolver.resolve(rawSnapshots, TgiIndex.fromPackages(corePackages))
    val diagnostics = Vector.newBuilder[ScanDiagnostic]
    snapshotResults.collect { case Left(diagnostic) => diagnostic }.foreach(diagnostics += _)
    snapshotResults.collect { case Right((pkg, value)) => value.failures.map(_.diagnostic(pkg.file.path)) }.foreach(diagnostics ++= _)

    val catalogIcons = catalogIconInstances(snapshots)
    val vanillaEntryIcons = vanillaEntryIconInstances(snapshots)
    val targetInstances =
      PreferredParentIconInstances.values.toSet ++
        PreferredGroupIconInstances.values.toSet ++
        catalogIcons.values.flatten.toSet ++
        vanillaEntryIcons.values.flatten.toSet
    val imagesByInstance = readTargetImages(corePackages, targetInstances, diagnostics)

    val parentIcons =
      TopLevelMenuIds.Labels.keys.flatMap { parentId =>
        val candidates =
          PreferredParentIconInstances.get(parentId).toVector ++
            catalogIcons.getOrElse(parentId, Vector.empty) ++
            vanillaEntryIcons.getOrElse(parentId, Vector.empty)
        firstImage(candidates, imagesByInstance).map(image => Hex.u32(parentId) -> image)
      }.toMap

    val groupIcons =
      CoreGameMenuGroups.All.flatMap { group =>
        val preferred = PreferredGroupIconInstances.get(group.label).toVector
        val representativeParent =
          group.topLevelMenuIds.iterator
            .flatMap(id => parentIcons.get(Hex.u32(id)))
            .nextOption()
        firstImage(preferred, imagesByInstance)
          .orElse(representativeParent)
          .map(group.label -> _)
      }.toMap

    CoreMenuIconResolution(parentIcons, groupIcons, diagnostics.result())

  private def catalogIconInstances(
      packageSnapshots: Vector[(DbpfPackageIndex, Vector[ExemplarPropertySnapshot])]
  ): Map[Int, Vector[Int]] =
    packageSnapshots
      .flatMap(_._2)
      .filter(isCoreCatalogButton)
      .flatMap { snapshot =>
        for
          buttonId <- ExemplarProperties.firstU32(snapshot, Sc4SubmenuProperties.ItemButtonId)
          iconId <- ExemplarProperties.firstU32(snapshot, Sc4SubmenuProperties.ItemIcon)
        yield buttonId -> iconId
      }
      .groupBy(_._1)
      .view
      .mapValues(_.map(_._2).distinct)
      .toMap

  private def vanillaEntryIconInstances(
      packageSnapshots: Vector[(DbpfPackageIndex, Vector[ExemplarPropertySnapshot])]
  ): Map[Int, Vector[Int]] =
    packageSnapshots
      .flatMap(_._2)
      .flatMap { snapshot =>
        val icon = ExemplarProperties.firstU32(snapshot, Sc4SubmenuProperties.ItemIcon).filter(_ != 0)
        val order = ExemplarProperties.firstU32(snapshot, Sc4SubmenuProperties.ItemOrder).getOrElse(Int.MaxValue)
        icon.toVector.flatMap { iconId =>
          VanillaMenuRules.placements(snapshot).flatMap { placement =>
            Hex.parseU32(placement.menuId).toOption.map(parentId => (parentId, iconId, order, snapshot.entryOrdinal))
          }
        }
      }
      .groupBy(_._1)
      .view
      .mapValues { entries =>
        entries
          .sortBy { case (_, _, order, ordinal) => (order, ordinal) }
          .map(_._2)
          .distinct
      }
      .toMap

  private def isCoreCatalogButton(snapshot: ExemplarPropertySnapshot): Boolean =
    !snapshot.isCohort &&
      ExemplarProperties.containsU32(snapshot, Sc4SubmenuProperties.ExemplarType, ExemplarTypes.MiscCatalog) &&
      snapshot.hasProperty(Sc4SubmenuProperties.ItemButtonId) &&
      snapshot.hasProperty(Sc4SubmenuProperties.ItemIcon)

  private def readTargetImages(
      corePackages: Vector[DbpfPackageIndex],
      targetInstances: Set[Int],
      diagnostics: scala.collection.mutable.Builder[ScanDiagnostic, Vector[ScanDiagnostic]]
  ): Map[Int, Vector[ImageResourceSnapshot]] =
    val images = Vector.newBuilder[ImageResourceSnapshot]
    corePackages.foreach { packageIndex =>
      val targetTgis =
        packageIndex.index.entries
          .filter(entry => entry.kind == ResourceKind.PngImage || entry.kind == ResourceKind.FshImage)
          .filter(entry => targetInstances.contains(entry.tgi.iid))
          .map(_.tgi)
          .toSet
      DbpfIndexReader.readImageResourcesDetailed(packageIndex.file.path, targetTgis) match
        case Right(value) =>
          images ++= value.snapshots
          diagnostics ++= value.failures.map(_.diagnostic(packageIndex.file.path))
        case Left(diagnostic) => diagnostics += diagnostic
    }
    images
      .result()
      .groupBy(_.entryTgi.iid)
      .view
      .mapValues(_.sortBy(imageScore))
      .toMap

  private def firstImage(
      instances: Vector[Int],
      imagesByInstance: Map[Int, Vector[ImageResourceSnapshot]]
  ): Option[ImageResourceSnapshot] =
    instances.iterator
      .flatMap(instance => imagesByInstance.get(instance).flatMap(_.sortBy(imageScore).headOption))
      .nextOption()

  private def imageScore(image: ImageResourceSnapshot): Int =
    if image.kind == ResourceKind.PngImage && image.entryTgi.gid == CoreUiPngGroupId then 0
    else if image.kind == ResourceKind.PngImage && image.entryTgi.gid == TgiKey.LotIconPngGroup then 1
    else if image.kind == ResourceKind.FshImage && image.entryTgi.gid == CoreIconGroupId then 2
    else if image.kind == ResourceKind.PngImage then 3
    else 4

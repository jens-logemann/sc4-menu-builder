package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.dbpf.DbpfResourceSnapshots
import ch.jevans.sc4menu.dbpf.{DbpfIndexReader, DbpfPackageIndex, ExemplarProperties, ExemplarPropertySnapshot}
import ch.jevans.sc4menu.model.{ExemplarTypes, ResourceKind, Sc4SubmenuProperties}
import ch.jevans.sc4menu.scan.ScanDiagnostic


enum SubmenuPackageRole:
  case SubmenuButton
  case ExemplarPatch
  case ImageResources
  case LTextResources
  case Mixed
  case Other

final case class SubmenuPackageFacts(
    packageIndex: DbpfPackageIndex,
    exemplarSnapshots: Vector[ExemplarPropertySnapshot],
    role: SubmenuPackageRole,
    diagnostics: Vector[ScanDiagnostic]
):
  def fileName: String = packageIndex.file.path.getFileName.toString
  def hasSubmenuProperties: Boolean = exemplarSnapshots.exists(_.properties.nonEmpty)
  lazy val submenuButtons: Vector[SubmenuButtonDefinition] =
    exemplarSnapshots.flatMap(SubmenuDefinitions.button)
  lazy val patchCohorts: Vector[PatchCohortDefinition] =
    exemplarSnapshots.flatMap(SubmenuDefinitions.patchCohort)
  lazy val buttonDatComposition: Option[ButtonDatComposition] =
    SubmenuDefinitions.buttonDatComposition(packageIndex, submenuButtons)
  def submenuButtonCount: Int = submenuButtons.size
  def patchCohortCount: Int = patchCohorts.size
  def imageResourceCount: Int =
    packageIndex.count(ResourceKind.PngImage) + packageIndex.count(ResourceKind.FshImage)

object SubmenuPackageDiscovery:
  val InterestingProperties: Set[Int] =
    Set(
      Sc4SubmenuProperties.ExemplarPatchTargets,
      Sc4SubmenuProperties.ExemplarType,
      Sc4SubmenuProperties.BuildingSubmenus,
      Sc4SubmenuProperties.ItemIcon,
      Sc4SubmenuProperties.ItemOrder,
      Sc4SubmenuProperties.ItemButtonId,
      Sc4SubmenuProperties.ItemSubmenuParentId,
      Sc4SubmenuProperties.ItemButtonClass,
      Sc4SubmenuProperties.UserVisibleNameKey,
      Sc4SubmenuProperties.ItemDescriptionKey
    )

  def discover(packageIndex: DbpfPackageIndex): SubmenuPackageFacts =
    val snapshotsOrDiagnostic =
      if packageIndex.hasKind(ResourceKind.Exemplar) || packageIndex.hasKind(ResourceKind.Cohort) then
        DbpfIndexReader.readExemplarSnapshotsDetailed(packageIndex.file.path, InterestingProperties)
      else Right(DbpfResourceSnapshots(Vector.empty))

    val (snapshots, diagnostics) =
      snapshotsOrDiagnostic match
        case Right(value)      => value.snapshots -> value.failures.map(_.diagnostic(packageIndex.file.path))
        case Left(diagnostic)  => Vector.empty -> Vector(diagnostic)

    fromSnapshots(packageIndex, snapshots, diagnostics)

  def fromSnapshots(
      packageIndex: DbpfPackageIndex,
      snapshots: Vector[ExemplarPropertySnapshot],
      diagnostics: Vector[ScanDiagnostic] = Vector.empty
  ): SubmenuPackageFacts =
    SubmenuPackageFacts(
      packageIndex = packageIndex,
      exemplarSnapshots = snapshots,
      role = classify(packageIndex, snapshots),
      diagnostics = diagnostics
    )

  def classify(packageIndex: DbpfPackageIndex, snapshots: Vector[ExemplarPropertySnapshot]): SubmenuPackageRole =
    val roles = Set.newBuilder[SubmenuPackageRole]

    if snapshots.exists(isSubmenuButton) then roles += SubmenuPackageRole.SubmenuButton
    if snapshots.exists(isPatchCohort) then roles += SubmenuPackageRole.ExemplarPatch
    if packageIndex.count(ResourceKind.PngImage) + packageIndex.count(ResourceKind.FshImage) > 0 then
      roles += SubmenuPackageRole.ImageResources
    if packageIndex.count(ResourceKind.LText) > 0 then roles += SubmenuPackageRole.LTextResources

    val roleSet = roles.result()
    if roleSet.size > 1 then SubmenuPackageRole.Mixed
    else roleSet.headOption.getOrElse(SubmenuPackageRole.Other)

  def isSubmenuButton(snapshot: ExemplarPropertySnapshot): Boolean =
    ExemplarProperties.containsU32(snapshot, Sc4SubmenuProperties.ExemplarType, ExemplarTypes.MiscCatalog) &&
      ExemplarProperties.containsU32(snapshot, Sc4SubmenuProperties.ItemButtonClass, 1) &&
      snapshot.hasProperty(Sc4SubmenuProperties.ItemButtonId) &&
      snapshot.hasProperty(Sc4SubmenuProperties.ItemSubmenuParentId)

  def isPatchCohort(snapshot: ExemplarPropertySnapshot): Boolean =
    snapshot.isCohort &&
      snapshot.entryTgi.gid == 0xb03697d1 &&
      snapshot.hasProperty(Sc4SubmenuProperties.ExemplarPatchTargets)

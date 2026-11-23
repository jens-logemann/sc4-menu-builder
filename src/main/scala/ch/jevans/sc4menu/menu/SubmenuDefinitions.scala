package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.dbpf.{DbpfEntryRef, DbpfPackageIndex, ExemplarProperties, ExemplarPropertySnapshot}
import ch.jevans.sc4menu.model.{ItemButtonClass, ResourceKind, Sc4SubmenuProperties, TgiKey}

import java.nio.file.Path

final case class SubmenuButtonDefinition(
    entryTgi: TgiKey,
    buttonId: Option[String],
    parentId: Option[String],
    buttonClass: Option[String],
    order: Option[String],
    icon: Option[String],
    nameKey: Option[TgiKey],
    descriptionKey: Option[TgiKey]
):
  def displayId: String = buttonId.getOrElse(entryTgi.display)
  def itemOrderValue: Option[Int] = order.flatMap(ExemplarProperties.parseU32)

final case class PatchCohortDefinition(
    entryTgi: TgiKey,
    targetPairs: Vector[(String, String)],
    patchedProperties: Set[Int],
    itemOrder: Option[Int],
    assignments: Vector[PatchAssignment]
):
  def targetCount: Int = targetPairs.size

enum PatchedItemKind:
  case Building
  case Flora
  case Network
  case Unknown

final case class PatchAssignment(
    parentId: String,
    itemKind: PatchedItemKind,
    buttonClass: Option[Int],
    sourcePropertyId: Int
):
  def patchesSubmenuButton: Boolean =
    buttonClass.contains(ItemButtonClass.SubmenuButton.id)

final case class ButtonDatComposition(
    relativePath: Path,
    buttons: Vector[SubmenuButtonDefinition],
    ltexts: Vector[DbpfEntryRef],
    pngImages: Vector[DbpfEntryRef],
    fshImages: Vector[DbpfEntryRef],
    otherEntries: Vector[DbpfEntryRef]
):
  def entryCount: Int =
    buttons.size + ltexts.size + pngImages.size + fshImages.size + otherEntries.size

  def hasTextResources: Boolean = ltexts.nonEmpty
  def hasIconResources: Boolean = pngImages.nonEmpty || fshImages.nonEmpty
  def isCompleteButtonPackage: Boolean = buttons.nonEmpty && hasTextResources && hasIconResources

final case class ResolvedButtonText(name: Option[String], description: Option[String])

final case class ResolvedButtonDat(
    composition: ButtonDatComposition,
    textsByButtonId: Map[String, ResolvedButtonText]
):
  def textFor(button: SubmenuButtonDefinition): ResolvedButtonText =
    button.buttonId.flatMap(textsByButtonId.get).getOrElse(ResolvedButtonText(None, None))

object SubmenuDefinitions:
  def button(snapshot: ExemplarPropertySnapshot): Option[SubmenuButtonDefinition] =
    Option.when(SubmenuPackageDiscovery.isSubmenuButton(snapshot))(
      SubmenuButtonDefinition(
        entryTgi = snapshot.entryTgi,
        buttonId = ExemplarProperties.first(snapshot, Sc4SubmenuProperties.ItemButtonId),
        parentId = ExemplarProperties.first(snapshot, Sc4SubmenuProperties.ItemSubmenuParentId),
        buttonClass = ExemplarProperties.first(snapshot, Sc4SubmenuProperties.ItemButtonClass),
        order = ExemplarProperties.first(snapshot, Sc4SubmenuProperties.ItemOrder),
        icon = ExemplarProperties.first(snapshot, Sc4SubmenuProperties.ItemIcon),
        nameKey = ExemplarProperties.ltextKey(snapshot, Sc4SubmenuProperties.UserVisibleNameKey),
        descriptionKey = ExemplarProperties.ltextKey(snapshot, Sc4SubmenuProperties.ItemDescriptionKey)
      )
    )

  def patchCohort(snapshot: ExemplarPropertySnapshot): Option[PatchCohortDefinition] =
    Option.when(SubmenuPackageDiscovery.isPatchCohort(snapshot)) {
      val targets = ExemplarProperties.values(snapshot, Sc4SubmenuProperties.ExemplarPatchTargets)
        .grouped(2)
        .collect { case Vector(gid, iid) => gid -> iid }
        .toVector

      PatchCohortDefinition(
        entryTgi = snapshot.entryTgi,
        targetPairs = targets,
        patchedProperties = snapshot.properties.keySet - Sc4SubmenuProperties.ExemplarPatchTargets,
        itemOrder = ExemplarProperties.firstU32(snapshot, Sc4SubmenuProperties.ItemOrder),
        assignments = assignments(snapshot)
      )
    }

  def buttonDatComposition(
      packageIndex: DbpfPackageIndex,
      buttons: Vector[SubmenuButtonDefinition]
  ): Option[ButtonDatComposition] =
    Option.when(buttons.nonEmpty) {
      val entries = packageIndex.index.entries
      val buttonTgis = buttons.map(_.entryTgi).toSet
      val ltexts = entries.filter(_.kind == ResourceKind.LText)
      val pngImages = entries.filter(_.kind == ResourceKind.PngImage)
      val fshImages = entries.filter(_.kind == ResourceKind.FshImage)
      val knownTgis = buttonTgis ++ ltexts.map(_.tgi) ++ pngImages.map(_.tgi) ++ fshImages.map(_.tgi)

      ButtonDatComposition(
        relativePath = packageIndex.file.relativePath,
        buttons = buttons,
        ltexts = ltexts,
        pngImages = pngImages,
        fshImages = fshImages,
        otherEntries = entries.filterNot(entry => knownTgis.contains(entry.tgi))
      )
    }

  private def assignments(snapshot: ExemplarPropertySnapshot): Vector[PatchAssignment] =
    val buildingAssignments =
      ExemplarProperties.values(snapshot, Sc4SubmenuProperties.BuildingSubmenus).map { parentId =>
        PatchAssignment(
          parentId = parentId,
          itemKind = PatchedItemKind.Building,
          buttonClass = Some(ItemButtonClass.BuildingUnhiddenInSubmenu.id),
          sourcePropertyId = Sc4SubmenuProperties.BuildingSubmenus
        )
      }

    val itemButtonAssignment =
      ExemplarProperties.first(snapshot, Sc4SubmenuProperties.ItemSubmenuParentId).map { parentId =>
        val buttonClass = ExemplarProperties.firstU32(snapshot, Sc4SubmenuProperties.ItemButtonClass)
        PatchAssignment(
          parentId = parentId,
          itemKind = itemKind(buttonClass),
          buttonClass = buttonClass,
          sourcePropertyId = Sc4SubmenuProperties.ItemSubmenuParentId
        )
      }

    buildingAssignments ++ itemButtonAssignment.toVector

  private def itemKind(buttonClass: Option[Int]): PatchedItemKind =
    buttonClass match
      case Some(value) if value == ItemButtonClass.FloraItemInSubmenu.id =>
        PatchedItemKind.Flora
      case Some(value) if value == ItemButtonClass.NetworkItemInSubmenu.id =>
        PatchedItemKind.Network
      case Some(value) if value == ItemButtonClass.BuildingUnhiddenInSubmenu.id =>
        PatchedItemKind.Building
      case _ =>
        PatchedItemKind.Unknown

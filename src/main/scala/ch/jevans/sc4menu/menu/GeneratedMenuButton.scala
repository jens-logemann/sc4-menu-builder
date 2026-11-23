package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.dbpf.{DbpfExemplarResource, DbpfLTextResource, DbpfPngResource, DbpfWritableEntry, DbpfWritableProperty, PngValidation}
import ch.jevans.sc4menu.model.{ExemplarTypes, Hex, ItemButtonClass, Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.util.StableInstanceIds

final case class GeneratedMenuButtonSpec(
    name: String,
    description: String,
    parentId: Int,
    itemOrder: Int,
    iconPng: Vector[Byte],
    seed: Option[String] = None
):
  def allocationSeed: String =
    seed.map(_.trim).filter(_.nonEmpty).getOrElse(s"${Hex.u32(parentId)}|$name")

final case class GeneratedMenuButtonReservations(
    buttonIds: Set[Int] = Set.empty,
    tgis: Set[TgiKey] = Set.empty
):
  def conflictsWith(id: Int): Boolean =
    id == 0 ||
      buttonIds.contains(id) ||
      GeneratedMenuButton.generatedTgis(id).exists(tgis.contains)

final case class GeneratedMenuButton(
    id: Int,
    spec: GeneratedMenuButtonSpec
):
  def buttonIdHex: String =
    Hex.u32(id)

  def entryTgi: TgiKey =
    TgiKey(TgiKey.ExemplarType, GeneratedMenuButton.ExemplarGroupId, id)

  def nameTgi: TgiKey =
    TgiKey(TgiKey.LTextType, GeneratedMenuButton.NameLTextGroupId, id)

  def descriptionTgi: TgiKey =
    TgiKey(TgiKey.LTextType, GeneratedMenuButton.DescriptionLTextGroupId, id)

  def iconTgi: TgiKey =
    TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, id)

  def validateIconPng: Either[String, Unit] =
    PngValidation.validate(spec.iconPng.toArray).flatMap { case (width, height) =>
      Either.cond(
        width == GeneratedMenuButton.IconStripWidth && height == GeneratedMenuButton.IconStripHeight,
        (),
        s"expected a ${GeneratedMenuButton.IconStripWidth}x${GeneratedMenuButton.IconStripHeight} SC4 icon strip, found ${width}x$height"
      )
    }

  def definition: SubmenuButtonDefinition =
    SubmenuButtonDefinition(
      entryTgi = entryTgi,
      buttonId = Some(buttonIdHex),
      parentId = Some(Hex.u32(spec.parentId)),
      buttonClass = Some(Hex.u32(ItemButtonClass.SubmenuButton.id)),
      order = Some(Hex.u32(spec.itemOrder)),
      icon = Some(buttonIdHex),
      nameKey = Some(nameTgi),
      descriptionKey = Some(descriptionTgi)
    )

  def writableEntries: Vector[DbpfWritableEntry] =
    Vector(
      DbpfWritableEntry.Exemplar(exemplarResource),
      DbpfWritableEntry.LText(DbpfLTextResource(nameTgi, spec.name)),
      DbpfWritableEntry.LText(DbpfLTextResource(descriptionTgi, spec.description)),
      DbpfWritableEntry.Png(DbpfPngResource(iconTgi, spec.iconPng.toArray))
    )

  def exemplarResource: DbpfExemplarResource =
    DbpfExemplarResource(
      entryTgi = entryTgi,
      parent = TgiKey(0, 0, 0),
      isCohort = false,
      properties = Vector(
        DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ExemplarType, ExemplarTypes.MiscCatalog),
        DbpfWritableProperty.StringSingle(Sc4SubmenuProperties.ExemplarName, spec.name),
        DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ItemButtonClass, ItemButtonClass.SubmenuButton.id),
        DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ItemButtonId, id),
        DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ItemSubmenuParentId, spec.parentId),
        DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ItemOrder, spec.itemOrder),
        DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ItemIcon, id),
        DbpfWritableProperty.U32Multi(Sc4SubmenuProperties.UserVisibleNameKey, Vector(nameTgi.tid, nameTgi.gid, nameTgi.iid)),
        DbpfWritableProperty.U32Multi(Sc4SubmenuProperties.ItemDescriptionKey, Vector(descriptionTgi.tid, descriptionTgi.gid, descriptionTgi.iid))
      )
    )

object GeneratedMenuButton:
  val ExemplarGroupId: Int = 0x2a3858e4
  val NameLTextGroupId: Int = 0x123007bb
  val DescriptionLTextGroupId: Int = 0x123006aa
  val DefaultItemOrder: Int = -61184
  val IconStripWidth: Int = 176
  val IconStripHeight: Int = 44

  def defaultItemOrderForManagedSiblings(siblings: Iterable[GeneratedMenuButton]): Int =
    siblings.map(_.spec.itemOrder).reduceOption(_ max _).map(_ + 1).getOrElse(DefaultItemOrder)

  def allocate(spec: GeneratedMenuButtonSpec, reservations: GeneratedMenuButtonReservations): GeneratedMenuButton =
    Iterator
      .iterate(0)(_ + 1)
      .map(attempt => StableInstanceIds.stable(s"sc4-menu-builder-button|${spec.allocationSeed}|$attempt"))
      .find(candidate => !reservations.conflictsWith(candidate))
      .map(id => GeneratedMenuButton(id, spec))
      .getOrElse(throw IllegalStateException("Could not allocate generated submenu button ID"))

  def generatedTgis(id: Int): Vector[TgiKey] =
    Vector(
      TgiKey(TgiKey.ExemplarType, ExemplarGroupId, id),
      TgiKey(TgiKey.LTextType, NameLTextGroupId, id),
      TgiKey(TgiKey.LTextType, DescriptionLTextGroupId, id),
      TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, id)
    )

package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.dbpf.{DbpfPropertyValue, ExemplarProperties}
import ch.jevans.sc4menu.model.{Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.scan.PluginLoadOrder

import java.util.Locale

object MenuDisplayOrdering:
  type SourceLoadOrder = (Int, Int)
  type PatchSourceOrder = (Int, Int, Int, Int)
  type EntrySortKey = (Long, Long, Long, SourceLoadOrder, PatchSourceOrder, Long, Long, String)

  def entrySortKey(itemOrder: Option[Int], targetTgi: TgiKey, label: String): EntrySortKey =
    entrySortKey(itemOrder, None, None, targetTgi, label)

  def entrySortKey(
      itemKind: PatchedItemKind,
      itemOrder: Option[Int],
      plopCost: Option[Long],
      targetTgi: TgiKey,
      label: String
  ): EntrySortKey =
    entrySortKey(itemKind, itemOrder, plopCost, None, None, targetTgi, label)

  def entrySortKey(
      itemOrder: Option[Int],
      sourceLoadOrder: Option[(Int, Int)],
      patchSourceOrder: Option[MenuEntrySourceOrder],
      targetTgi: TgiKey,
      label: String
  ): EntrySortKey =
    entrySortKey(PatchedItemKind.Unknown, itemOrder, None, sourceLoadOrder, patchSourceOrder, targetTgi, label)

  def entrySortKey(
      itemKind: PatchedItemKind,
      itemOrder: Option[Int],
      plopCost: Option[Long],
      sourceLoadOrder: Option[(Int, Int)],
      patchSourceOrder: Option[MenuEntrySourceOrder],
      targetTgi: TgiKey,
      label: String
  ): EntrySortKey =
    entrySortKey(itemKind, itemOrder, plopCost, sourceLoadOrder, patchSourceOrder, None, targetTgi, label)

  def entrySortKey(
      itemKind: PatchedItemKind,
      itemOrder: Option[Int],
      plopCost: Option[Long],
      sourceLoadOrder: Option[(Int, Int)],
      patchSourceOrder: Option[MenuEntrySourceOrder],
      nativeTieOrder: Option[Long],
      targetTgi: TgiKey,
      label: String
  ): EntrySortKey =
    val fallbackSourceOrder = sourceLoadOrder.getOrElse(Int.MaxValue -> Int.MaxValue)
    val (nativeSourceOrder, nativeCandidateOrder) =
      nativeTie(itemKind, sourceLoadOrder, nativeTieOrder)
    (
      entrySortValue(itemKind, itemOrder, plopCost),
      nativeSourceOrder,
      nativeCandidateOrder,
      fallbackSourceOrder,
      patchSourceOrder.getOrElse(MenuEntrySourceOrder.Unspecified).sortKey,
      unsigned(targetTgi.iid),
      unsigned(targetTgi.gid),
      label.toLowerCase(Locale.ROOT)
    )

  def buttonSortKey(button: LocatedSubmenuButton): (Long, String, Long, String) =
    (
      itemOrderSortValue(button.definition.itemOrderValue),
      PluginLoadOrder.sortKey(button.relativePath),
      button.definition.buttonId.flatMap(ExemplarProperties.parseU32).map(unsigned).getOrElse(Long.MaxValue),
      button.definition.displayId.toLowerCase(Locale.ROOT)
    )

  def itemOrder(properties: Map[Int, DbpfPropertyValue]): Option[Int] =
    properties
      .get(Sc4SubmenuProperties.ItemOrder)
      .flatMap(ExemplarProperties.first)
      .flatMap(ExemplarProperties.parseU32)

  def plopCost(properties: Map[Int, DbpfPropertyValue]): Option[Long] =
    properties
      .get(Sc4SubmenuProperties.PlopCost)
      .flatMap(ExemplarProperties.first)
      .flatMap(ExemplarProperties.parseLong)

  def worth(properties: Map[Int, DbpfPropertyValue]): Option[Long] =
    properties
      .get(Sc4SubmenuProperties.Worth)
      .flatMap(ExemplarProperties.first)
      .flatMap(ExemplarProperties.parseLong)

  def itemOrderSortValue(value: Option[Int]): Long =
    // Native CreateCatalogItemList inserts catalog items by signed Item Order and uses 1000 when the property is missing.
    value.map(_.toLong).getOrElse(DefaultItemOrderSortValue)

  def itemOrderDisplayDefault(itemKind: PatchedItemKind): Long =
    itemKind match
      case PatchedItemKind.Building => DefaultBuildingItemOrderSortValue
      case PatchedItemKind.Flora    => DefaultFloraItemOrderSortValue
      case _                        => DefaultItemOrderSortValue

  def unsigned(value: Int): Long =
    java.lang.Integer.toUnsignedLong(value)

  private def entrySortValue(itemKind: PatchedItemKind, itemOrder: Option[Int], plopCost: Option[Long]): Long =
    itemKind match
      case PatchedItemKind.Building => buildingSortValue(itemOrder, plopCost)
      case _ => itemOrder.map(_.toLong).getOrElse(itemOrderDisplayDefault(itemKind))

  private def nativeTie(
      itemKind: PatchedItemKind,
      sourceLoadOrder: Option[(Int, Int)],
      nativeTieOrder: Option[Long]
  ): (Long, Long) =
    itemKind match
      case PatchedItemKind.Building =>
        Long.MinValue -> nativeTieOrder.getOrElse(Long.MaxValue)
      case PatchedItemKind.Flora =>
        sourceLoadOrder match
          case Some(packageOrdinal -> entryOrdinal) =>
            packageOrdinal.toLong -> nativeTieOrder.getOrElse(entryOrdinal.toLong)
          case None =>
            Long.MaxValue -> nativeTieOrder.getOrElse(Long.MaxValue)
      case _ =>
        Long.MaxValue -> Long.MaxValue

  private def buildingSortValue(itemOrder: Option[Int], plopCost: Option[Long]): Long =
    // Native AddBuildingsToItemList packs the signed sort key as (Item Order << 16) + Plop Cost,
    // with both properties defaulting to zero when absent.
    val order = itemOrder.getOrElse(DefaultBuildingItemOrderSortValue.toInt)
    val cost = plopCost.getOrElse(DefaultBuildingPlopCostSortValue).toInt
    ((order << 16) + cost).toLong

  private val DefaultItemOrderSortValue: Long =
    1000L

  val DefaultCatalogItemOrder: Int =
    DefaultItemOrderSortValue.toInt

  private val DefaultBuildingItemOrderSortValue: Long =
    0L

  private val DefaultFloraItemOrderSortValue: Long =
    0L

  private val DefaultBuildingPlopCostSortValue: Long =
    0L

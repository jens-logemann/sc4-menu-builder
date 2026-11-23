package ch.jevans.sc4menu.resource

import ch.jevans.sc4menu.dbpf.{DbpfCohortPatch, DbpfLTextResource, DbpfPngResource, DbpfWritableEntry, DbpfWritableProperty}
import ch.jevans.sc4menu.model.{GeneratedPatchIds, ResourceKind, Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.util.StableInstanceIds

import scala.collection.mutable

enum DisplayResourceOwnerKind:
  case Entry
  case MenuButton
  case Unknown

final case class DisplayResourceTarget(
    ownerKind: DisplayResourceOwnerKind,
    targetTgi: TgiKey,
    labelHint: Option[String] = None
):
  def displayLabel: String =
    labelHint.filter(_.trim.nonEmpty).getOrElse(targetTgi.display)

  def sameIdentity(other: DisplayResourceTarget): Boolean =
    ownerKind == other.ownerKind && targetTgi == other.targetTgi

enum DisplayTextField:
  case Name
  case Description

  def keyPropertyId: Int =
    this match
      case Name        => Sc4SubmenuProperties.UserVisibleNameKey
      case Description => Sc4SubmenuProperties.ItemDescriptionKey

  def label: String =
    this match
      case Name        => "name"
      case Description => "description"

final case class DisplayResourceBinding(
    targetTgi: TgiKey,
    nameKey: Option[TgiKey] = None,
    descriptionKey: Option[TgiKey] = None,
    iconInstanceId: Option[Int] = None
):
  def textKey(field: DisplayTextField): Option[TgiKey] =
    field match
      case DisplayTextField.Name        => nameKey
      case DisplayTextField.Description => descriptionKey

enum DisplayResourceEdit:
  case Text(field: DisplayTextField, value: String)
  case IconPng(bytes: Vector[Byte])

object DisplayResourceEdit:
  def iconPng(bytes: Array[Byte]): DisplayResourceEdit =
    IconPng(bytes.toVector)

enum DisplayResourceKeyPolicy:
  case ReuseExistingReferences
  case GenerateAndPatchReferences

final case class DisplayResourceConflict(
    entryTgi: TgiKey,
    kind: ResourceKind,
    owners: Vector[String]
):
  def message: String =
    val resourceLabel =
      kind match
        case ResourceKind.LText    => "LTEXT"
        case ResourceKind.PngImage => "PNG"
        case other                 => other.toString
    s"Conflicting managed edits would write different $resourceLabel payloads to ${entryTgi.display}: ${owners.mkString(", ")}"

final case class DisplayResourcePlan(
    patches: Vector[DbpfCohortPatch],
    ltexts: Vector[DbpfLTextResource],
    pngs: Vector[DbpfPngResource],
    conflicts: Vector[DisplayResourceConflict] = Vector.empty
):
  def isEmpty: Boolean =
    patches.isEmpty && ltexts.isEmpty && pngs.isEmpty && conflicts.isEmpty

  def writableEntries: Vector[DbpfWritableEntry] =
    patches.map(DbpfWritableEntry.CohortPatch.apply) ++
      ltexts.map(DbpfWritableEntry.LText.apply) ++
      pngs.map(DbpfWritableEntry.Png.apply)

object DisplayResourcePlan:
  val Empty: DisplayResourcePlan =
    DisplayResourcePlan(Vector.empty, Vector.empty, Vector.empty)

object DisplayResourceEditPlan:
  def build(
      binding: DisplayResourceBinding,
      edits: Vector[DisplayResourceEdit],
      reservedTgis: Set[TgiKey] = Set.empty,
      keyPolicy: DisplayResourceKeyPolicy = DisplayResourceKeyPolicy.ReuseExistingReferences,
      isReservedTgi: TgiKey => Boolean = _ => false
  ): DisplayResourcePlan =
    if edits.isEmpty then DisplayResourcePlan.Empty
    else
      val usedPatchInstances = mutable.Set.from(
        reservedTgis.collect {
          case TgiKey(TgiKey.CohortType, GeneratedPatchIds.ExemplarPatchGroupId, iid) => iid
        }
      )
      val usedTextInstances = mutable.Set.from(
        reservedTgis.collect {
          case TgiKey(TgiKey.LTextType, GeneratedPatchIds.GeneratedResourceGroupId, iid) => iid
        }
      )
      val usedIconInstances = mutable.Set.from(
        reservedTgis.collect {
          case TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, iid) => iid
        } ++ binding.iconInstanceId
      )
      val patchProperties = mutable.LinkedHashMap.empty[Int, DbpfWritableProperty]
      val ltexts = mutable.LinkedHashMap.empty[TgiKey, DbpfLTextResource]
      val pngs = mutable.LinkedHashMap.empty[TgiKey, DbpfPngResource]

      edits.foreach {
        case DisplayResourceEdit.Text(field, value) =>
          val existingKey =
            if keyPolicy == DisplayResourceKeyPolicy.ReuseExistingReferences then binding.textKey(field).map(canonicalLTextKey)
            else None
          val resourceTgi =
            existingKey.getOrElse(
              uniqueGeneratedTgi(
                textSeed(binding.targetTgi, field),
                usedTextInstances,
                instanceId => TgiKey(TgiKey.LTextType, GeneratedPatchIds.GeneratedResourceGroupId, instanceId),
                isReservedTgi
              )
            )
          ltexts += resourceTgi -> DbpfLTextResource(resourceTgi, value)
          if existingKey.isEmpty then
            val property =
              patchProperty(
                field.keyPropertyId,
                Vector(resourceTgi.tid, resourceTgi.gid, resourceTgi.iid)
              )
            patchProperties += field.keyPropertyId -> property

        case DisplayResourceEdit.IconPng(bytes) =>
          val existingIconInstance =
            if keyPolicy == DisplayResourceKeyPolicy.ReuseExistingReferences then binding.iconInstanceId
            else None
          val iconInstance =
            existingIconInstance.getOrElse(
              uniqueGeneratedInstance(
                iconSeed(binding.targetTgi),
                usedIconInstances,
                instanceId => TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, instanceId),
                isReservedTgi
              )
            )
          val pngTgi = TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, iconInstance)
          pngs += pngTgi -> DbpfPngResource(pngTgi, bytes.toArray)
          if existingIconInstance.isEmpty then
            val property =
              patchProperty(
                Sc4SubmenuProperties.ItemIcon,
                Vector(iconInstance)
              )
            patchProperties += Sc4SubmenuProperties.ItemIcon -> property
      }

      val patches =
        if patchProperties.isEmpty then Vector.empty
        else Vector(keyPatch(binding.targetTgi, patchProperties.values.toVector, usedPatchInstances, isReservedTgi))
      DisplayResourcePlan(patches, ltexts.values.toVector, pngs.values.toVector)

  private def canonicalLTextKey(key: TgiKey): TgiKey =
    if key.tid == TgiKey.LTextType then key
    else TgiKey(TgiKey.LTextType, key.gid, key.iid)

  private def keyPatch(
      targetTgi: TgiKey,
      properties: Vector[DbpfWritableProperty],
      usedPatchInstances: mutable.Set[Int],
      isReservedTgi: TgiKey => Boolean
  ): DbpfCohortPatch =
    DbpfCohortPatch(
      entryTgi = TgiKey(
        TgiKey.CohortType,
        GeneratedPatchIds.ExemplarPatchGroupId,
        uniqueGeneratedInstance(
          patchSeed(targetTgi),
          usedPatchInstances,
          instanceId => TgiKey(TgiKey.CohortType, GeneratedPatchIds.ExemplarPatchGroupId, instanceId),
          isReservedTgi
        )
      ),
      targetPairs = Vector(targetTgi.gid -> targetTgi.iid),
      properties = properties
    )

  private def uniqueGeneratedTgi(
      seed: String,
      usedInstances: mutable.Set[Int],
      toTgi: Int => TgiKey,
      isReservedTgi: TgiKey => Boolean
  ): TgiKey =
    val instanceId = uniqueGeneratedInstance(seed, usedInstances, toTgi, isReservedTgi)
    toTgi(instanceId)

  private def uniqueGeneratedInstance(
      seed: String,
      usedInstances: mutable.Set[Int],
      toTgi: Int => TgiKey,
      isReservedTgi: TgiKey => Boolean
  ): Int =
    StableInstanceIds.unique(seed, usedInstances, instanceId => isReservedTgi(toTgi(instanceId)))

  private def patchProperty(propertyId: Int, values: Vector[Int]): DbpfWritableProperty =
    if values.size == 1 then DbpfWritableProperty.U32Single(propertyId, values.head)
    else DbpfWritableProperty.U32Multi(propertyId, values)

  private def textSeed(targetTgi: TgiKey, field: DisplayTextField): String =
    Vector("sc4-menu-builder-resource", "text", field.label, targetTgi.display).mkString("|")

  private def iconSeed(targetTgi: TgiKey): String =
    Vector("sc4-menu-builder-resource", "icon", targetTgi.display).mkString("|")

  private def patchSeed(targetTgi: TgiKey): String =
    Vector("sc4-menu-builder-resource-patch", "display", targetTgi.display).mkString("|")

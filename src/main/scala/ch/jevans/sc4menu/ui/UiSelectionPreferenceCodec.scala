package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.UiSelectionPreferences
import ch.jevans.sc4menu.menu.{MenuEntryRef, PatchedItemKind, PatchTargetReference}
import ch.jevans.sc4menu.model.Hex

object UiSelectionPreferenceCodec:
  private val Separator = "|"

  def rememberTreeParent(selections: UiSelectionPreferences, parentId: String): UiSelectionPreferences =
    selections.copy(selectedTreeParentId = Some(parentId))

  def rememberEntry(selections: UiSelectionPreferences, parentId: String, entry: MenuEntryRef): UiSelectionPreferences =
    selections.copy(
      selectedEntryParentId = Some(parentId),
      selectedEntryTarget = Some(encodeEntry(entry))
    )

  def selectedEntryState(
      selections: UiSelectionPreferences,
      rowKeys: IndexedSeq[(String, MenuEntryRef)]
  ): Option[TableSelectionState[(String, MenuEntryRef)]] =
    for
      parentId <- selections.selectedEntryParentId
      encoded <- selections.selectedEntryTarget
      entry <- decodeEntry(encoded)
      key = parentId -> entry
      index = rowKeys.indexOf(key)
      if index >= 0
    yield TableSelectionState(Set(key), index)

  private[ui] def encodeEntry(entry: MenuEntryRef): String =
    val base =
      Vector(
        entry.itemKind.toString,
        Hex.u32(entry.target.groupId),
        Hex.u32(entry.target.instanceId)
      )
    (base ++ entry.buttonClass.map(Hex.u32)).mkString(Separator)

  private[ui] def decodeEntry(text: String): Option[MenuEntryRef] =
    val parts = text.split("\\|", -1).toVector
    if parts.size != 3 && parts.size != 4 then None
    else
      for
        itemKind <- PatchedItemKind.values.find(_.toString == parts(0))
        groupId <- Hex.parseU32(parts(1)).toOption
        instanceId <- Hex.parseU32(parts(2)).toOption
        buttonClass <- decodeOptionalButtonClass(parts)
      yield MenuEntryRef(itemKind, PatchTargetReference(groupId, instanceId), buttonClass)

  private def decodeOptionalButtonClass(parts: Vector[String]): Option[Option[Int]] =
    parts.lift(3) match
      case None => Some(None)
      case Some(value) if value.trim.isEmpty => Some(None)
      case Some(value) => Hex.parseU32(value).toOption.map(Some(_))

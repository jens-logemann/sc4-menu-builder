package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.dbpf.ImageResourceSnapshot
import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.managed.ManagedDisplayResourceEdit
import ch.jevans.sc4menu.menu.MenuDisplayOrdering
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.resource.{DisplayResourceOwnerKind, DisplayResourceTarget, DisplayTextField}

object EntryResourceEditSupport:
  def targetFor(row: EntryTableRow): DisplayResourceTarget =
    DisplayResourceTarget(DisplayResourceOwnerKind.Entry, row.targetTgi, Some(row.entryLabel))

  def subjectFor(row: EntryTableRow): DisplayResourceEditorSubject =
    DisplayResourceEditorSubject(
      title = row.displayLabel,
      target = targetFor(row),
      binding = row.resourceBinding,
      name = row.entryLabel,
      description = row.description.getOrElse(""),
      icon = row.icon,
      canEdit = canEdit(row),
      editBlockReason = editBlockReason(row),
      details = "",
      itemOrder = Some(DisplayResourceEditorItemOrder(effectiveItemOrder(row)))
    )

  def effectiveItemOrder(row: EntryTableRow): Int =
    row.draftOrderHint
      .orElse(row.itemOrder)
      .getOrElse(MenuDisplayOrdering.itemOrderDisplayDefault(row.itemKind).toInt)

  def canEdit(row: EntryTableRow): Boolean =
    row.installed.contains(true) && !row.overwritten && !row.blocked && !row.draftSourcePlaceholder

  def editBlockReason(row: EntryTableRow): Option[String] =
    if canEdit(row) then None
    else if row.installed.contains(false) then Some(I18n.text("displayEditor.block.entry.notInstalled"))
    else if row.overwritten then Some(I18n.text("displayEditor.block.entry.overridden"))
    else if row.blocked then Some(I18n.text("displayEditor.block.entry.blocked"))
    else if row.draftSourcePlaceholder then Some(I18n.text("displayEditor.block.entry.draftSourcePlaceholder"))
    else Some(I18n.text("displayEditor.block.entry.needsInstalledResolution"))

  def currentEditFor(row: EntryTableRow, edits: Vector[ManagedDisplayResourceEdit]): Option[ManagedDisplayResourceEdit] =
    val target = targetFor(row)
    edits.reverse.find(edit => edit.target.sameIdentity(target))

  def textValue(row: EntryTableRow, edit: Option[ManagedDisplayResourceEdit], field: DisplayTextField): String =
    DisplayResourceEditorSupport.textValue(subjectFor(row), edit, field)

  def iconBytes(edit: Option[ManagedDisplayResourceEdit]): Option[Vector[Byte]] =
    DisplayResourceEditorSupport.iconBytes(edit)

  def requestFor(
      row: EntryTableRow,
      name: String,
      description: String,
      iconPng: Option[Vector[Byte]]
  ): Option[DisplayResourceEditRequest] =
    DisplayResourceEditorSupport.requestFor(subjectFor(row), name, description, iconPng)

  def imageSnapshot(row: EntryTableRow, bytes: Vector[Byte]): Option[ImageResourceSnapshot] =
    DisplayResourceEditorSupport.imageSnapshot(subjectFor(row), bytes)

final case class EntryResourceEditLookup private (byEntryTarget: Map[TgiKey, ManagedDisplayResourceEdit]):
  def currentEditFor(row: EntryTableRow): Option[ManagedDisplayResourceEdit] =
    currentEditForTarget(row.targetTgi)

  def currentEditForTarget(targetTgi: TgiKey): Option[ManagedDisplayResourceEdit] =
    byEntryTarget.get(targetTgi)

object EntryResourceEditLookup:
  val Empty: EntryResourceEditLookup = EntryResourceEditLookup(Map.empty)

  def from(edits: Vector[ManagedDisplayResourceEdit]): EntryResourceEditLookup =
    if edits.isEmpty then Empty
    else
      val byEntryTarget = scala.collection.mutable.LinkedHashMap.empty[TgiKey, ManagedDisplayResourceEdit]
      edits.foreach { edit =>
        if edit.target.ownerKind == DisplayResourceOwnerKind.Entry then
          byEntryTarget.update(edit.target.targetTgi, edit)
      }
      if byEntryTarget.isEmpty then Empty else EntryResourceEditLookup(byEntryTarget.toMap)

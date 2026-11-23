package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.dbpf.{ExemplarProperties, ImageResourceSnapshot}
import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.managed.ManagedDisplayResourceEdit
import ch.jevans.sc4menu.menu.{LocatedSubmenuButton, MenuDisplayOrdering, ResolvedButtonIcon, ResolvedButtonText}
import ch.jevans.sc4menu.resource.{DisplayResourceBinding, DisplayResourceOwnerKind, DisplayResourceTarget, DisplayTextField}

object ButtonResourceEditSupport:
  def targetFor(button: LocatedSubmenuButton, label: String): DisplayResourceTarget =
    DisplayResourceTarget(DisplayResourceOwnerKind.MenuButton, button.definition.entryTgi, Some(label))

  def bindingFor(button: LocatedSubmenuButton): DisplayResourceBinding =
    DisplayResourceBinding(
      targetTgi = button.definition.entryTgi,
      nameKey = button.definition.nameKey,
      descriptionKey = button.definition.descriptionKey,
      iconInstanceId = button.definition.icon.flatMap(ExemplarProperties.parseU32)
    )

  def subjectFor(
      button: LocatedSubmenuButton,
      label: String,
      text: ResolvedButtonText,
      icon: ResolvedButtonIcon,
      details: String
  ): DisplayResourceEditorSubject =
    DisplayResourceEditorSubject(
      title = label,
      target = targetFor(button, label),
      binding = bindingFor(button),
      name = text.name.getOrElse(label),
      description = text.description.getOrElse(""),
      icon = icon.resource,
      canEdit = canEdit(button),
      editBlockReason = editBlockReason(button),
      details = details,
      itemOrder = Some(DisplayResourceEditorItemOrder(effectiveItemOrder(button)))
    )

  def effectiveItemOrder(button: LocatedSubmenuButton): Int =
    button.definition.itemOrderValue.getOrElse(MenuDisplayOrdering.DefaultCatalogItemOrder)

  def canEdit(button: LocatedSubmenuButton): Boolean =
    button.definition.buttonId.exists(_.trim.nonEmpty)

  def editBlockReason(button: LocatedSubmenuButton): Option[String] =
    if canEdit(button) then None
    else Some(I18n.text("displayEditor.block.button.needsButtonId"))

  def currentEditFor(
      button: LocatedSubmenuButton,
      label: String,
      edits: Vector[ManagedDisplayResourceEdit]
  ): Option[ManagedDisplayResourceEdit] =
    val target = targetFor(button, label)
    edits.reverse.find(edit => edit.target.sameIdentity(target))

  def displayIconSnapshot(
      button: LocatedSubmenuButton,
      label: String,
      text: ResolvedButtonText,
      icon: ResolvedButtonIcon,
      managedEdit: Option[ManagedDisplayResourceEdit]
  ): Option[ImageResourceSnapshot] =
    val subject = subjectFor(button, label, text, icon, details = "")
    val editedIcon =
      managedEdit
        .flatMap(DisplayResourceEditorSupport.iconBytes)
        .flatMap(DisplayResourceEditorSupport.imageSnapshot(subject, _))
    editedIcon.orElse(icon.resource)

  def textValue(subject: DisplayResourceEditorSubject, edit: Option[ManagedDisplayResourceEdit], field: DisplayTextField): String =
    DisplayResourceEditorSupport.textValue(subject, edit, field)

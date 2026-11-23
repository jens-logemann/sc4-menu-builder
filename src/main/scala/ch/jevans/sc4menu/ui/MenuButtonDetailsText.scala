package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.dbpf.ExemplarProperties
import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.managed.ManagedDisplayResourceEdit
import ch.jevans.sc4menu.menu.{LocatedSubmenuButton, ResolvedButtonIcon}
import ch.jevans.sc4menu.model.{Hex, ItemButtonClass, TgiKey}
import ch.jevans.sc4menu.resource.{DisplayResourceEdit, DisplayTextField}

final case class MenuButtonDetailsModel(
    label: String,
    originalLabel: String,
    description: String,
    button: LocatedSubmenuButton,
    icon: ResolvedButtonIcon,
    managedEdit: Option[ManagedDisplayResourceEdit],
    outputState: Option[MenuTreeButtonState],
    parentLabel: Option[String],
    overrideLines: Vector[String] = Vector.empty
)

object MenuButtonDetailsText:
  def render(model: MenuButtonDetailsModel): String =
    val button = model.button.definition
    val lines =
      Vector(
        model.label,
        DetailTextGuidance.EditAndMoveHint,
        "",
        I18n.text("details.fact.displayEdit", displayEditLabel(model.managedEdit)),
        I18n.text("details.fact.managedState", managedStateLabel(model.outputState)),
        I18n.text("details.fact.originalDisplayName", emptyFallback(model.originalLabel)),
        I18n.text("details.fact.description", emptyFallback(model.description)),
        I18n.text("details.fact.parentMenu", parentLabel(button.parentId, model.parentLabel)),
        I18n.text("details.fact.sourceFile", model.button.relativePath)
      ) ++ model.overrideLines ++ Vector(
        "",
        I18n.text("details.section.button"),
        I18n.text("details.fact.buttonClass", buttonClassLabel(button.buttonClass)),
        I18n.text("details.fact.itemOrder", itemOrderLabel(button.order)),
        "",
        I18n.text("details.section.displayResources"),
        iconLine(model.icon, model.managedEdit),
        "",
        I18n.text("details.section.technicalIdentifiers"),
        I18n.text("details.fact.buttonId", button.buttonId.getOrElse("?")),
        I18n.text("details.fact.buttonExemplarTgi", button.entryTgi.display),
        I18n.text("details.fact.nameLtext", tgiLabel(button.nameKey)),
        I18n.text("details.fact.descriptionLtext", tgiLabel(button.descriptionKey))
      )
    lines.mkString(System.lineSeparator())

  private def managedStateLabel(state: Option[MenuTreeButtonState]): String =
    state match
      case Some(MenuTreeButtonState.DisplayEdited) =>
        I18n.text("details.buttonState.displayEdited")
      case Some(MenuTreeButtonState.ManagedPending) =>
        I18n.text("details.buttonState.pendingExport")
      case Some(MenuTreeButtonState.ManagedSaved) =>
        I18n.text("details.buttonState.savedManagedOutput")
      case Some(MenuTreeButtonState.ManagedStaleOutput) =>
        I18n.text("details.buttonState.staleOutput")
      case None =>
        I18n.text("details.buttonState.installedOrUnmanaged")

  private def displayEditLabel(edit: Option[ManagedDisplayResourceEdit]): String =
    edit match
      case Some(value) =>
        val labels =
          value.edits
            .map {
              case DisplayResourceEdit.Text(DisplayTextField.Name, _)        => I18n.text("display.field.name")
              case DisplayResourceEdit.Text(DisplayTextField.Description, _) => I18n.text("display.field.description")
              case DisplayResourceEdit.IconPng(_)                           => I18n.text("display.field.icon")
            }
            .distinct
        if labels.nonEmpty then labels.mkString(", ") else I18n.text("details.value.managedEdit")
      case None =>
        I18n.text("common.none")

  private def parentLabel(parentId: Option[String], label: Option[String]): String =
    parentId match
      case Some(id) =>
        label.filter(_.trim.nonEmpty).getOrElse(id)
      case None =>
        I18n.text("common.none")

  private def buttonClassLabel(raw: Option[String]): String =
    raw match
      case Some(value) =>
        val parsed = ExemplarProperties.parseU32(value)
        val label = parsed.flatMap(buttonClassName)
        label match
          case Some(name) => s"$name (${Hex.u32(parsed.get)})"
          case None       => parsed.map(Hex.u32).getOrElse(value)
      case None =>
        "?"

  private def buttonClassName(value: Int): Option[String] =
    value match
      case id if id == ItemButtonClass.SubmenuButton.id =>
        Some(I18n.text("details.buttonClass.submenuButton"))
      case id if id == ItemButtonClass.NetworkItemInSubmenu.id =>
        Some(I18n.text("details.buttonClass.networkItem"))
      case id if id == ItemButtonClass.FloraItemInSubmenu.id =>
        Some(I18n.text("details.buttonClass.floraItem"))
      case id if id == ItemButtonClass.BuildingUnhiddenInSubmenu.id =>
        Some(I18n.text("details.buttonClass.buildingItem"))
      case _ =>
        None

  private def itemOrderLabel(raw: Option[String]): String =
    raw match
      case Some(value) =>
        ExemplarProperties.parseU32(value) match
          case Some(parsed) => s"$parsed (${Hex.u32(parsed)})"
          case None         => value
      case None =>
        "?"

  private def tgiLabel(value: Option[TgiKey]): String =
    value.map(_.display).getOrElse(I18n.text("common.notSet"))

  private def iconLine(icon: ResolvedButtonIcon, managedEdit: Option[ManagedDisplayResourceEdit]): String =
    val base =
      icon.resource match
        case Some(resource) =>
          val dimensions = (resource.width, resource.height) match
            case (Some(width), Some(height)) => s", ${width}x$height"
            case _                           => ""
          s"${resource.kind} ${resource.entryTgi.display}$dimensions"
        case None =>
          icon.iconInstanceId.map(id => I18n.text("details.value.unresolvedPng", Hex.u32(id))).getOrElse(I18n.text("common.notResolved"))

    DisplayResourceEditorSupport.iconBytes(managedEdit) match
      case Some(bytes) => I18n.text("details.fact.iconManagedPngBase", bytes.size, base)
      case None        => I18n.text("details.fact.icon", base)

  private def emptyFallback(value: String): String =
    Option(value).map(_.trim).filter(_.nonEmpty).getOrElse(I18n.text("common.none"))

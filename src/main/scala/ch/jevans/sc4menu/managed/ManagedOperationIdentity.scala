package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.menu.{MenuEntryRef, MenuReorderOrigin}
import ch.jevans.sc4menu.model.Hex
import ch.jevans.sc4menu.resource.DisplayResourceEdit

/** Semantic identity, independent of persisted change IDs and UI labels.
  * Length framing applies recursively, including collections; ordering follows
  * the historical intent contract (edit/trigger multisets, ordered reorder rows).
  */
private[managed] object ManagedOperationIdentity:
  private def fields(values: String*): String =
    values.iterator.map(value => s"${value.length}:$value").mkString

  private def collection(values: Iterable[String]): String =
    val items = values.toVector
    fields(items.size.toString, fields(items*))

  private def entry(value: MenuEntryRef): String =
    fields(value.itemKind.toString, Hex.u32(value.target.groupId), Hex.u32(value.target.instanceId),
      value.buttonClass.map(Hex.u32).getOrElse(""))

  private def origin(value: MenuReorderOrigin): String = value match
    case MenuReorderOrigin.Explicit => fields("explicit")
    case MenuReorderOrigin.DerivedFromPlacement(triggers) =>
      fields("derived", collection(triggers.map(trigger =>
        fields(trigger.kind.toString, trigger.sourceParentId, trigger.targetParentId, entry(trigger.entry))).sorted))

  private def edit(value: DisplayResourceEdit): String = value match
    case DisplayResourceEdit.Text(field, text) => fields("text", field.label, text)
    case DisplayResourceEdit.IconPng(bytes) => fields("icon", ManagedMenuOperation.sha256Hex(bytes.toArray))

  def key(operation: ManagedMenuOperation): String =
    import ManagedMenuOperation.*
    val body = operation match
      case AddAssignment(parent, value) => fields("add", parent, entry(value))
      case CopyAssignment(source, target, value) => fields("copy", source, target, entry(value))
      case MoveAssignment(source, target, value) => fields("move", source, target, entry(value))
      case RemoveAssignment(parent, value) => fields("remove", parent, entry(value))
      case Reorder(parent, entries, changed, orders, source) =>
        fields("reorder", parent, collection(entries.map(entry)), collection(changed.toVector.map(entry).sorted),
          collection(orders.map(_.toString)), origin(source))
      case EditDisplayResources(target, binding, edits) =>
        fields("display-resource", fields(target.ownerKind.toString, target.targetTgi.display),
          fields(binding.targetTgi.display, binding.nameKey.map(_.display).getOrElse(""),
            binding.descriptionKey.map(_.display).getOrElse(""), binding.iconInstanceId.map(Hex.u32).getOrElse("")),
          collection(edits.map(edit).sorted))
      case CreateButton(button) =>
        val spec = button.spec
        fields("button-create", button.buttonIdHex, Hex.u32(spec.parentId), spec.itemOrder.toString,
          spec.name, spec.description, ManagedMenuOperation.sha256Hex(spec.iconPng.toArray))
      case CreateEntryAlias(alias) =>
        val spec = alias.spec
        fields("entry-alias", alias.entryTgi.display, spec.sourceEntry.targetTgi.display, spec.sourceFile.toString,
          spec.sourceEntryOrdinal.map(_.toString).getOrElse(""), Hex.u32(spec.targetParentId),
          spec.itemOrder.map(_.toString).getOrElse(""), spec.labelHint)
      case MoveButton(source, target, button) => fields("button-move", source, target, button.entryTgi.display)
      case ReorderButtons(parent, buttons, changed, orders) =>
        fields("button-reorder", parent, collection(buttons.map(_.entryTgi.display)),
          collection(changed.toVector.map(_.entryTgi.display).sorted), collection(orders.map(_.toString)))
      case OrphanAssignment(parent, value, button) => fields("orphan", parent, entry(value), button.entryTgi.display)
    "managed-operation-v2:" + body

  // Ordinary operations retain their historical generated IDs. Delimiter-bearing
  // content uses the framed seed; IDs already loaded from disk are never rehashed.
  def idSeed(operation: ManagedMenuOperation): String =
    if freeText(operation).exists(_.exists(character => "|,:".contains(character))) then key(operation)
    else operation.legacyIdText

  private def freeText(operation: ManagedMenuOperation): Vector[String] =
    import ManagedMenuOperation.*
    operation match
      case AddAssignment(parent, _) => Vector(parent)
      case CopyAssignment(source, target, _) => Vector(source, target)
      case MoveAssignment(source, target, _) => Vector(source, target)
      case RemoveAssignment(parent, _) => Vector(parent)
      case Reorder(parent, _, _, _, source) =>
        val parents = source match
          case MenuReorderOrigin.Explicit => Vector.empty
          case MenuReorderOrigin.DerivedFromPlacement(triggers) =>
            triggers.flatMap(trigger => Vector(trigger.sourceParentId, trigger.targetParentId))
        Vector(parent) ++ parents
      case EditDisplayResources(_, _, edits) => edits.collect { case DisplayResourceEdit.Text(_, text) => text }
      case CreateButton(button) => Vector(button.spec.name, button.spec.description)
      case CreateEntryAlias(alias) => Vector(alias.spec.sourceFile.toString, alias.spec.labelHint)
      case MoveButton(source, target, _) => Vector(source, target)
      case ReorderButtons(parent, _, _, _) => Vector(parent)
      case OrphanAssignment(parent, _, _) => Vector(parent)

package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.menu.{GeneratedEntryAlias, GeneratedEntryAliasSpec, GeneratedMenuButton, GeneratedMenuButtonSpec, MenuButtonRef, MenuEntryRef, MenuPlacementChangeKind, MenuPlacementOrderTrigger, MenuReorderOrigin}
import ch.jevans.sc4menu.resource.{DisplayResourceBinding, DisplayResourceEdit, DisplayResourceOwnerKind, DisplayResourceTarget, DisplayTextField}
import ch.jevans.sc4menu.model.Hex
import ManagedProjectFields.{base64BytesProperty, buttonProperty, buttonVector, entryProperty, entryVector, intProperty, optionalIntProperty, optionalIntVector, optionalString, optionalTgiProperty, optionalU32Property, pathProperty, readCollection, required, requiredRaw, tgiProperty, u32Property, writeButton, writeButtons, writeEntries, writeEntry, writeIntVector, writeTgi}
import java.util.Base64
import java.util.Properties

/** Managed operation schema, resource edits and legacy order migrations. */
private[managed] object ManagedProjectOperationCodec:
  def readOperation(props: Properties, prefix: String, schemaVersion: Int): Either[String, ManagedMenuOperation] =
    required(props, s"$prefix.kind").flatMap {
      case "add" =>
        for
          parentId <- required(props, s"$prefix.parentId")
          entry <- entryProperty(props, s"$prefix.entry")
        yield ManagedMenuOperation.AddAssignment(parentId, entry)
      case "copy" =>
        for
          sourceParentId <- required(props, s"$prefix.sourceParentId")
          targetParentId <- required(props, s"$prefix.targetParentId")
          entry <- entryProperty(props, s"$prefix.entry")
        yield ManagedMenuOperation.CopyAssignment(sourceParentId, targetParentId, entry)
      case "move" =>
        for
          sourceParentId <- required(props, s"$prefix.sourceParentId")
          targetParentId <- required(props, s"$prefix.targetParentId")
          entry <- entryProperty(props, s"$prefix.entry")
        yield ManagedMenuOperation.MoveAssignment(sourceParentId, targetParentId, entry)
      case "remove" =>
        for
          parentId <- required(props, s"$prefix.parentId")
          entry <- entryProperty(props, s"$prefix.entry")
        yield ManagedMenuOperation.RemoveAssignment(parentId, entry)
      case "reorder" =>
        for
          parentId <- required(props, s"$prefix.parentId")
          entries <- entryVector(props, s"$prefix.entry")
          changedEntries <- entryVector(props, s"$prefix.changedEntry")
          orderValues <- optionalIntVector(props, s"$prefix.orderValue")
          origin <- readReorderOrigin(props, prefix, schemaVersion)
        yield ManagedMenuOperation.Reorder(
          parentId,
          entries,
          reorderChangedEntriesForSchema(entries, changedEntries, schemaVersion),
          orderValuesFor(entries, orderValues),
          origin
        )
      case "displayResource" =>
        for
          target <- displayResourceTargetProperty(props, s"$prefix.target")
          binding <- displayResourceBindingProperty(props, s"$prefix.binding")
          edits <- displayResourceEdits(props, s"$prefix.edit")
        yield ManagedMenuOperation.EditDisplayResources(target, binding, edits)
      case "buttonCreate" =>
        for
          buttonId <- u32Property(props, s"$prefix.buttonId")
          name <- requiredRaw(props, s"$prefix.name")
          description <- requiredRaw(props, s"$prefix.description")
          parentId <- u32Property(props, s"$prefix.parentId")
          itemOrder <- intProperty(props, s"$prefix.itemOrder")
          iconPng <- base64BytesProperty(props, s"$prefix.iconPng")
        yield
          val seed = optionalString(props, s"$prefix.seed")
          ManagedMenuOperation.CreateButton(
            GeneratedMenuButton(
              buttonId,
              GeneratedMenuButtonSpec(name, description, parentId, itemOrder, iconPng, seed)
            )
          )
      case "entryAlias" =>
        for
          aliasTgi <- tgiProperty(props, s"$prefix.aliasTgi")
          sourceEntry <- entryProperty(props, s"$prefix.sourceEntry")
          sourceFile <- pathProperty(props, s"$prefix.sourceFile")
          targetParentId <- u32Property(props, s"$prefix.targetParentId")
          itemOrder <- optionalIntProperty(props, s"$prefix.itemOrder")
          sourceEntryOrdinal <- optionalIntProperty(props, s"$prefix.sourceEntryOrdinal")
          labelHint <- requiredRaw(props, s"$prefix.labelHint")
        yield
          val seed = optionalString(props, s"$prefix.seed")
          ManagedMenuOperation.CreateEntryAlias(
            GeneratedEntryAlias(
              aliasTgi,
              GeneratedEntryAliasSpec(sourceEntry, sourceFile, targetParentId, itemOrder, labelHint, seed, sourceEntryOrdinal)
            )
          )
      case "buttonMove" =>
        for
          sourceParentId <- required(props, s"$prefix.sourceParentId")
          targetParentId <- required(props, s"$prefix.targetParentId")
          button <- buttonProperty(props, s"$prefix.button")
        yield ManagedMenuOperation.MoveButton(sourceParentId, targetParentId, button)
      case "buttonReorder" =>
        for
          parentId <- required(props, s"$prefix.parentId")
          buttons <- buttonVector(props, s"$prefix.button")
          changedButtons <- buttonVector(props, s"$prefix.changedButton")
          orderValues <- optionalIntVector(props, s"$prefix.orderValue")
        yield ManagedMenuOperation.ReorderButtons(
          parentId,
          buttons,
          changedButtons.toSet,
          orderValuesForButtons(buttons, orderValues)
        )
      case "orphan" =>
        for
          previousParentId <- required(props, s"$prefix.previousParentId")
          entry <- entryProperty(props, s"$prefix.entry")
          removedButton <- buttonProperty(props, s"$prefix.removedButton")
        yield ManagedMenuOperation.OrphanAssignment(previousParentId, entry, removedButton)
      case other =>
        Left(s"Unsupported managed change kind '$other' at $prefix.kind")
    }

  def writeOperation(props: Properties, prefix: String, operation: ManagedMenuOperation): Unit =
    operation match
      case ManagedMenuOperation.AddAssignment(parentId, entry) =>
        props.setProperty(s"$prefix.kind", "add")
        props.setProperty(s"$prefix.parentId", parentId)
        writeEntry(props, s"$prefix.entry", entry)
      case ManagedMenuOperation.CopyAssignment(sourceParentId, targetParentId, entry) =>
        props.setProperty(s"$prefix.kind", "copy")
        props.setProperty(s"$prefix.sourceParentId", sourceParentId)
        props.setProperty(s"$prefix.targetParentId", targetParentId)
        writeEntry(props, s"$prefix.entry", entry)
      case ManagedMenuOperation.MoveAssignment(sourceParentId, targetParentId, entry) =>
        props.setProperty(s"$prefix.kind", "move")
        props.setProperty(s"$prefix.sourceParentId", sourceParentId)
        props.setProperty(s"$prefix.targetParentId", targetParentId)
        writeEntry(props, s"$prefix.entry", entry)
      case ManagedMenuOperation.RemoveAssignment(parentId, entry) =>
        props.setProperty(s"$prefix.kind", "remove")
        props.setProperty(s"$prefix.parentId", parentId)
        writeEntry(props, s"$prefix.entry", entry)
      case ManagedMenuOperation.Reorder(parentId, entries, changedEntries, orderValues, origin) =>
        props.setProperty(s"$prefix.kind", "reorder")
        props.setProperty(s"$prefix.parentId", parentId)
        writeEntries(props, s"$prefix.entry", entries)
        writeEntries(props, s"$prefix.changedEntry", changedEntries.toVector.sortBy(_.targetTgi.display))
        writeIntVector(props, s"$prefix.orderValue", orderValuesFor(entries, orderValues))
        writeReorderOrigin(props, prefix, origin)
      case ManagedMenuOperation.EditDisplayResources(target, binding, edits) =>
        props.setProperty(s"$prefix.kind", "displayResource")
        writeDisplayResourceTarget(props, s"$prefix.target", target)
        writeDisplayResourceBinding(props, s"$prefix.binding", binding)
        writeDisplayResourceEdits(props, s"$prefix.edit", edits)
      case ManagedMenuOperation.CreateButton(button) =>
        props.setProperty(s"$prefix.kind", "buttonCreate")
        props.setProperty(s"$prefix.buttonId", Hex.u32(button.id))
        props.setProperty(s"$prefix.name", button.spec.name)
        props.setProperty(s"$prefix.description", button.spec.description)
        props.setProperty(s"$prefix.parentId", Hex.u32(button.spec.parentId))
        props.setProperty(s"$prefix.itemOrder", button.spec.itemOrder.toString)
        props.setProperty(s"$prefix.iconPng", Base64.getEncoder.encodeToString(button.spec.iconPng.toArray))
        button.spec.seed.foreach(seed => props.setProperty(s"$prefix.seed", seed))
      case ManagedMenuOperation.CreateEntryAlias(alias) =>
        props.setProperty(s"$prefix.kind", "entryAlias")
        writeTgi(props, s"$prefix.aliasTgi", alias.entryTgi)
        writeEntry(props, s"$prefix.sourceEntry", alias.spec.sourceEntry)
        props.setProperty(s"$prefix.sourceFile", alias.spec.sourceFile.toString)
        alias.spec.sourceEntryOrdinal.foreach(value => props.setProperty(s"$prefix.sourceEntryOrdinal", value.toString))
        props.setProperty(s"$prefix.targetParentId", Hex.u32(alias.spec.targetParentId))
        alias.spec.itemOrder.foreach(value => props.setProperty(s"$prefix.itemOrder", value.toString))
        props.setProperty(s"$prefix.labelHint", alias.spec.labelHint)
        alias.spec.seed.foreach(seed => props.setProperty(s"$prefix.seed", seed))
      case ManagedMenuOperation.MoveButton(sourceParentId, targetParentId, button) =>
        props.setProperty(s"$prefix.kind", "buttonMove")
        props.setProperty(s"$prefix.sourceParentId", sourceParentId)
        props.setProperty(s"$prefix.targetParentId", targetParentId)
        writeButton(props, s"$prefix.button", button)
      case ManagedMenuOperation.ReorderButtons(parentId, buttons, changedButtons, orderValues) =>
        props.setProperty(s"$prefix.kind", "buttonReorder")
        props.setProperty(s"$prefix.parentId", parentId)
        writeButtons(props, s"$prefix.button", buttons)
        writeButtons(props, s"$prefix.changedButton", changedButtons.toVector.sortBy(_.entryTgi.display))
        writeIntVector(props, s"$prefix.orderValue", orderValuesForButtons(buttons, orderValues))
      case ManagedMenuOperation.OrphanAssignment(previousParentId, entry, removedButton) =>
        props.setProperty(s"$prefix.kind", "orphan")
        props.setProperty(s"$prefix.previousParentId", previousParentId)
        writeEntry(props, s"$prefix.entry", entry)
        writeButton(props, s"$prefix.removedButton", removedButton)

  private def readReorderOrigin(props: Properties, prefix: String, schemaVersion: Int): Either[String, MenuReorderOrigin] =
    if schemaVersion < 5 then Right(MenuReorderOrigin.Explicit)
    else
      Option(props.getProperty(s"$prefix.origin")).map(_.trim).filter(_.nonEmpty) match
        case None =>
          Right(MenuReorderOrigin.Explicit)
        case Some("explicit") =>
          Right(MenuReorderOrigin.Explicit)
        case Some("derivedPlacement") =>
          readPlacementOrderTriggers(props, s"$prefix.trigger").map(triggers => MenuReorderOrigin.DerivedFromPlacement(triggers))
        case Some(value) =>
          Left(s"$prefix.origin has unsupported reorder origin '$value'")

  private def writeReorderOrigin(props: Properties, prefix: String, origin: MenuReorderOrigin): Unit =
    origin match
      case MenuReorderOrigin.Explicit =>
        props.setProperty(s"$prefix.origin", "explicit")
      case MenuReorderOrigin.DerivedFromPlacement(triggers) =>
        props.setProperty(s"$prefix.origin", "derivedPlacement")
        writePlacementOrderTriggers(props, s"$prefix.trigger", triggers)

  private def readPlacementOrderTriggers(props: Properties, prefix: String): Either[String, Vector[MenuPlacementOrderTrigger]] =
    readCollection(props, s"$prefix.count") { index =>
      val itemPrefix = s"$prefix.$index"
      for
        kind <- placementChangeKindProperty(props, s"$itemPrefix.kind")
        sourceParentId <- required(props, s"$itemPrefix.sourceParentId")
        targetParentId <- required(props, s"$itemPrefix.targetParentId")
        entry <- entryProperty(props, s"$itemPrefix.entry")
      yield MenuPlacementOrderTrigger(kind, sourceParentId, targetParentId, entry)
    }

  private def writePlacementOrderTriggers(props: Properties, prefix: String, triggers: Vector[MenuPlacementOrderTrigger]): Unit =
    val distinctTriggers = triggers.distinct
    props.setProperty(s"$prefix.count", distinctTriggers.size.toString)
    distinctTriggers.zipWithIndex.foreach { case (trigger, index) =>
      val itemPrefix = s"$prefix.$index"
      props.setProperty(s"$itemPrefix.kind", placementChangeKindText(trigger.kind))
      props.setProperty(s"$itemPrefix.sourceParentId", trigger.sourceParentId)
      props.setProperty(s"$itemPrefix.targetParentId", trigger.targetParentId)
      writeEntry(props, s"$itemPrefix.entry", trigger.entry)
    }

  private def displayResourceTargetProperty(props: Properties, prefix: String): Either[String, DisplayResourceTarget] =
    for
      ownerKind <- displayResourceOwnerKindProperty(props, s"$prefix.ownerKind")
      targetTgi <- tgiProperty(props, s"$prefix.tgi")
    yield DisplayResourceTarget(ownerKind, targetTgi, optionalString(props, s"$prefix.labelHint"))

  private def writeDisplayResourceTarget(props: Properties, prefix: String, target: DisplayResourceTarget): Unit =
    props.setProperty(s"$prefix.ownerKind", target.ownerKind.toString)
    writeTgi(props, s"$prefix.tgi", target.targetTgi)
    target.labelHint.foreach(value => props.setProperty(s"$prefix.labelHint", value))

  private def displayResourceBindingProperty(props: Properties, prefix: String): Either[String, DisplayResourceBinding] =
    for
      targetTgi <- tgiProperty(props, s"$prefix.targetTgi")
      nameKey <- optionalTgiProperty(props, s"$prefix.nameKey")
      descriptionKey <- optionalTgiProperty(props, s"$prefix.descriptionKey")
      iconInstanceId <- optionalU32Property(props, s"$prefix.iconInstanceId")
    yield DisplayResourceBinding(
      targetTgi = targetTgi,
      nameKey = nameKey,
      descriptionKey = descriptionKey,
      iconInstanceId = iconInstanceId
    )

  private def writeDisplayResourceBinding(props: Properties, prefix: String, binding: DisplayResourceBinding): Unit =
    writeTgi(props, s"$prefix.targetTgi", binding.targetTgi)
    binding.nameKey.foreach(tgi => writeTgi(props, s"$prefix.nameKey", tgi))
    binding.descriptionKey.foreach(tgi => writeTgi(props, s"$prefix.descriptionKey", tgi))
    binding.iconInstanceId.foreach(value => props.setProperty(s"$prefix.iconInstanceId", Hex.u32(value)))

  private def displayResourceEdits(props: Properties, prefix: String): Either[String, Vector[DisplayResourceEdit]] =
    readCollection(props, s"$prefix.count") { index =>
      val itemPrefix = s"$prefix.$index"
      required(props, s"$itemPrefix.type").flatMap {
        case "text" =>
          for
            field <- displayTextFieldProperty(props, s"$itemPrefix.field")
            value <- requiredRaw(props, s"$itemPrefix.value")
          yield DisplayResourceEdit.Text(field, value)
        case "iconPng" =>
          base64BytesProperty(props, s"$itemPrefix.bytes").map(DisplayResourceEdit.IconPng.apply)
        case value =>
          Left(s"$itemPrefix.type has unsupported display-resource edit type '$value'")
      }
    }

  private def writeDisplayResourceEdits(props: Properties, prefix: String, edits: Vector[DisplayResourceEdit]): Unit =
    props.setProperty(s"$prefix.count", edits.size.toString)
    edits.zipWithIndex.foreach { case (edit, index) =>
      val itemPrefix = s"$prefix.$index"
      edit match
        case DisplayResourceEdit.Text(field, value) =>
          props.setProperty(s"$itemPrefix.type", "text")
          props.setProperty(s"$itemPrefix.field", field.toString)
          props.setProperty(s"$itemPrefix.value", value)
        case DisplayResourceEdit.IconPng(bytes) =>
          props.setProperty(s"$itemPrefix.type", "iconPng")
          props.setProperty(s"$itemPrefix.bytes", Base64.getEncoder.encodeToString(bytes.toArray))
    }

  private def orderValuesFor(entries: Vector[MenuEntryRef], values: Vector[Int]): Vector[Int] =
    if values.size == entries.size then values
    else entries.indices.toVector

  private def orderValuesForButtons(buttons: Vector[MenuButtonRef], values: Vector[Int]): Vector[Int] =
    if values.size == buttons.size then values
    else buttons.indices.toVector

  private def reorderChangedEntriesForSchema(
      entries: Vector[MenuEntryRef],
      changedEntries: Vector[MenuEntryRef],
      schemaVersion: Int
  ): Set[MenuEntryRef] =
    if schemaVersion >= 4 then changedEntries.toSet
    else if changedEntries.isEmpty then Set.empty
    else
      val changedSet = changedEntries.toSet
      val entrySet = entries.toSet
      val firstChangedIndex = entries.indexWhere(changedSet.contains)
      val affectedSuffix =
        if firstChangedIndex >= 0 then entries.drop(firstChangedIndex).toSet
        else Set.empty[MenuEntryRef]

      // Schema 3 could store the full planned order but only the rows directly dragged by
      // the UI as changed. SC4 equal-order ties often require patching the affected suffix,
      // otherwise the preview and generated DAT diverge after reload/export.
      affectedSuffix ++ changedSet.filterNot(entrySet.contains)

  private def displayResourceOwnerKindProperty(props: Properties, key: String): Either[String, DisplayResourceOwnerKind] =
    required(props, key).flatMap { value =>
      DisplayResourceOwnerKind.values.find(_.toString == value).toRight(s"$key has unsupported display-resource owner kind '$value'")
    }

  private def displayTextFieldProperty(props: Properties, key: String): Either[String, DisplayTextField] =
    required(props, key).flatMap { value =>
      DisplayTextField.values.find(_.toString == value).toRight(s"$key has unsupported display text field '$value'")
    }

  private def placementChangeKindProperty(props: Properties, key: String): Either[String, MenuPlacementChangeKind] =
    required(props, key).flatMap {
      case "copy" => Right(MenuPlacementChangeKind.Copy)
      case "move" => Right(MenuPlacementChangeKind.Move)
      case value  => Left(s"$key has unsupported placement change kind '$value'")
    }

  private def placementChangeKindText(kind: MenuPlacementChangeKind): String =
    kind match
      case MenuPlacementChangeKind.Copy => "copy"
      case MenuPlacementChangeKind.Move => "move"

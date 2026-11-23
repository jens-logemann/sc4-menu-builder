package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.dbpf.{DbpfCohortPatch, DbpfPackageWriter, DbpfWritableEntry, DbpfWritableProperty}
import ch.jevans.sc4menu.model.{GeneratedPatchIds, Hex, ItemButtonClass, Sc4SubmenuProperties, TgiKey}
import ch.jevans.sc4menu.resource.DisplayResourcePlan
import ch.jevans.sc4menu.util.StableInstanceIds

import java.nio.file.Path
import scala.collection.mutable

enum MenuExportWriteIssue:
  case NoChangedTargets
  case PlanIssue(issue: MenuExportIssue)
  case UnsupportedPatchProperty(key: MenuExportTargetKey, propertyId: Int)
  case InvalidParentId(key: MenuExportTargetKey, parentId: String, reason: String)
  case ClearAllParentsUnsupported(key: MenuExportTargetKey)
  case MultipleItemSubmenuParentsUnsupported(key: MenuExportTargetKey, parentIds: Vector[String])
  case FloraCycleExpansionRequired(key: MenuExportTargetKey)
  case MissingItemButtonClass(key: MenuExportTargetKey)
  case InvalidButtonParentId(buttonTgi: TgiKey, parentId: String, reason: String)
  case MissingButtonParent(buttonTgi: TgiKey)
  case GeneratedEntryAliasReadFailed(aliasTgi: TgiKey, reason: String)
  case InvalidGeneratedButtonIcon(buttonTgi: TgiKey, reason: String)
  case ConflictingDisplayResource(messageText: String)

  def message: String =
    this match
      case NoChangedTargets =>
        "There are no exportable menu assignments to write."
      case PlanIssue(issue) =>
        issue match
          case MenuExportIssue.ClearsAllParents(key) =>
            s"${key.target.exemplarTgi.display}: unassigning every explicit parent is not write-safe yet."
          case MenuExportIssue.UnknownItemKind(key) =>
            s"${key.target.exemplarTgi.display}: item kind is unknown."
          case MenuExportIssue.MultipleOrderHints(key, _) =>
            s"${key.target.exemplarTgi.display}: conflicting order hints are present."
      case UnsupportedPatchProperty(key, propertyId) =>
        s"${key.target.exemplarTgi.display}: unsupported cohort patch property ${Hex.u32(propertyId)}."
      case InvalidParentId(key, parentId, reason) =>
        s"${key.target.exemplarTgi.display}: invalid parent menu ID '$parentId' ($reason)."
      case ClearAllParentsUnsupported(key) =>
        s"${key.target.exemplarTgi.display}: clearing all explicit menu parents is blocked until deletion semantics are confirmed."
      case MultipleItemSubmenuParentsUnsupported(key, parentIds) =>
        s"${key.target.exemplarTgi.display}: ${ExportIssueText.join(parentIds)} would require multiple Item Submenu Parent IDs, but the Submenus DLL reads this property as a single parent."
      case FloraCycleExpansionRequired(key) =>
        s"${key.target.exemplarTgi.display}: Flora click-cycle exports require the Flora cycle index so every related exemplar can be patched together."
      case MissingItemButtonClass(key) =>
        s"${key.target.exemplarTgi.display}: Item Button Class cannot be derived."
      case InvalidButtonParentId(buttonTgi, parentId, reason) =>
        s"${buttonTgi.display}: invalid parent menu ID '$parentId' for menu button ($reason)."
      case MissingButtonParent(buttonTgi) =>
        s"${buttonTgi.display}: moving a menu button requires a target parent menu."
      case GeneratedEntryAliasReadFailed(aliasTgi, reason) =>
        s"${aliasTgi.display}: generated entry alias could not be readied for export: $reason"
      case InvalidGeneratedButtonIcon(buttonTgi, reason) =>
        s"${buttonTgi.display}: generated submenu button icon is invalid: $reason"
      case ConflictingDisplayResource(messageText) =>
        messageText

enum MenuExportWriteScope:
  case PendingChanges
  case ManagedOutput

final case class MenuExportWriteOptions(
    reservedTgis: Set[TgiKey] = Set.empty,
    floraCycleIndex: Option[FloraCycleIndex] = None,
    scope: MenuExportWriteScope = MenuExportWriteScope.PendingChanges
)

object MenuExportWriteOptions:
  val Default: MenuExportWriteOptions =
    MenuExportWriteOptions()

final case class MenuExportWriteFailure(
    issues: Vector[MenuExportWriteIssue],
    ioMessage: Option[String] = None
):
  def messages: Vector[String] =
    issues.map(_.message) ++ ioMessage.toVector

final case class MenuExportWriteResult(
    output: Path,
    cohortCount: Int,
    targetCount: Int,
    assignmentCount: Int,
    resourceCount: Int = 0,
    generatedButtonCount: Int = 0,
    generatedAliasCount: Int = 0
)

object MenuExportWriter:
  def validate(
      plan: MenuExportPlan,
      options: MenuExportWriteOptions = MenuExportWriteOptions.Default,
      resourcePlan: DisplayResourcePlan = DisplayResourcePlan.Empty,
      buttonPlan: MenuButtonExportPlan = MenuButtonExportPlan.Empty,
      generatedButtons: Vector[GeneratedMenuButton] = Vector.empty,
      generatedAliases: Vector[GeneratedEntryAlias] = Vector.empty
  ): Vector[MenuExportWriteIssue] =
    val targets = exportTargets(plan, options)
    val buttonTargets = MenuButtonExportWriter.exportTargets(buttonPlan, options)
    val planIssues = plan.issues.collect {
      case issue @ MenuExportIssue.MultipleOrderHints(_, _) => MenuExportWriteIssue.PlanIssue(issue)
    }
    val resourceIssues = resourcePlan.conflicts.map(conflict => MenuExportWriteIssue.ConflictingDisplayResource(conflict.message))
    val generatedButtonIssues = generatedButtons.flatMap(button =>
      button.validateIconPng.left.toOption.map(reason => MenuExportWriteIssue.InvalidGeneratedButtonIcon(button.entryTgi, reason))
    )
    val changeIssues =
      if targets.isEmpty && buttonTargets.isEmpty && resourcePlan.isEmpty && generatedButtons.isEmpty && generatedAliases.isEmpty && options.scope == MenuExportWriteScope.PendingChanges then
        Vector(MenuExportWriteIssue.NoChangedTargets)
      else Vector.empty
    changeIssues ++ planIssues ++ resourceIssues ++ generatedButtonIssues ++ targets.flatMap(validateTarget(_, options)) ++ MenuButtonExportWriter.validate(buttonPlan, options)

  def buildPatches(
      plan: MenuExportPlan,
      options: MenuExportWriteOptions = MenuExportWriteOptions.Default
  ): Either[Vector[MenuExportWriteIssue], Vector[DbpfCohortPatch]] =
    val issues = validate(plan, options)
    if issues.nonEmpty then Left(issues)
    else Right(toPatches(exportTargets(plan, options), options))

  def write(
      plan: MenuExportPlan,
      output: Path,
      options: MenuExportWriteOptions = MenuExportWriteOptions.Default,
      resourcePlan: DisplayResourcePlan = DisplayResourcePlan.Empty,
      buttonPlan: MenuButtonExportPlan = MenuButtonExportPlan.Empty,
      generatedButtons: Vector[GeneratedMenuButton] = Vector.empty,
      generatedAliases: Vector[GeneratedEntryAlias] = Vector.empty
  ): Either[MenuExportWriteFailure, MenuExportWriteResult] =
    compile(plan, options, resourcePlan, buttonPlan, generatedButtons, generatedAliases)
      .left.map(MenuExportWriteFailure(_)).flatMap { compiled =>
        DbpfPackageWriter.write(output, compiled.entries)
          .left.map(message => MenuExportWriteFailure(Vector.empty, Some(message)))
          .map(result => compiled.writeResult(result.output))
      }

  def buildEntries(
      plan: MenuExportPlan,
      options: MenuExportWriteOptions = MenuExportWriteOptions.Default,
      resourcePlan: DisplayResourcePlan = DisplayResourcePlan.Empty,
      buttonPlan: MenuButtonExportPlan = MenuButtonExportPlan.Empty,
      generatedButtons: Vector[GeneratedMenuButton] = Vector.empty,
      generatedAliases: Vector[GeneratedEntryAlias] = Vector.empty
  ): Either[Vector[MenuExportWriteIssue], Vector[DbpfWritableEntry]] =
    compile(plan, options, resourcePlan, buttonPlan, generatedButtons, generatedAliases).map(_.entries)

  private final case class CompiledExport(
      entries: Vector[DbpfWritableEntry],
      writeResult: Path => MenuExportWriteResult
  )

  // Compilation can read alias source DBPFs; callers keep it on the export worker.
  private def compile(
      plan: MenuExportPlan,
      options: MenuExportWriteOptions,
      resourcePlan: DisplayResourcePlan,
      buttonPlan: MenuButtonExportPlan,
      generatedButtons: Vector[GeneratedMenuButton],
      generatedAliases: Vector[GeneratedEntryAlias]
  ): Either[Vector[MenuExportWriteIssue], CompiledExport] =
    val issues = validate(plan, options, resourcePlan, buttonPlan, generatedButtons, generatedAliases)
    if issues.nonEmpty then Left(issues)
    else
      val targets = exportTargets(plan, options)
      val patches = toPatches(targets, options)
      val buttonPatches = MenuButtonExportWriter.buildPatches(buttonPlan, options)
      generatedAliasEntries(generatedAliases).map { aliasEntries =>
        val entries =
          patches.map(DbpfWritableEntry.CohortPatch.apply) ++
            buttonPatches.map(DbpfWritableEntry.CohortPatch.apply) ++
            resourcePlan.writableEntries ++
            generatedButtons.flatMap(_.writableEntries) ++
            aliasEntries
        CompiledExport(entries, output => MenuExportWriteResult(
          output = output,
          cohortCount = patches.size + buttonPatches.size + resourcePlan.patches.size,
          targetCount = patches.map(_.targetPairs.size).sum + buttonPatches.map(_.targetPairs.size).sum + resourcePlan.patches.map(_.targetPairs.size).sum,
          assignmentCount = targets.filter(_.writesRelationship).map(_.desiredParents.size).sum +
            MenuButtonExportWriter.exportTargets(buttonPlan, options).count(_.relationshipTouched),
          resourceCount = resourcePlan.ltexts.size + resourcePlan.pngs.size + generatedButtons.size * 3 + generatedAliases.size,
          generatedButtonCount = generatedButtons.size,
          generatedAliasCount = generatedAliases.size
        ))
      }

  private def generatedAliasEntries(aliases: Vector[GeneratedEntryAlias]): Either[Vector[MenuExportWriteIssue], Vector[DbpfWritableEntry]] =
    val entries = Vector.newBuilder[DbpfWritableEntry]
    val issues = Vector.newBuilder[MenuExportWriteIssue]
    aliases.foreach { alias =>
      alias.writableEntries match
        case Right(aliasEntries) => entries ++= aliasEntries
        case Left(message)       => issues += MenuExportWriteIssue.GeneratedEntryAliasReadFailed(alias.entryTgi, message)
    }
    val resultIssues = issues.result()
    if resultIssues.nonEmpty then Left(resultIssues) else Right(entries.result())

  private def validateTarget(target: MenuExportTargetPlan, options: MenuExportWriteOptions): Vector[MenuExportWriteIssue] =
    val key = target.key
    val unknownIssue =
      Option.when(key.itemKind == PatchedItemKind.Unknown)(
        MenuExportWriteIssue.PlanIssue(MenuExportIssue.UnknownItemKind(key))
      )
    val propertyIssue =
      Option.when(target.relationshipTouched && !supportedPatchProperty(key.sourcePropertyId))(
        MenuExportWriteIssue.UnsupportedPatchProperty(key, key.sourcePropertyId)
      )
    val clearIssue =
      Option.when(target.relationshipTouched && target.hasParentChange && target.desiredParents.isEmpty)(
        MenuExportWriteIssue.ClearAllParentsUnsupported(key)
      )
    val floraIssue =
      Option.when(
        target.writesRelationship &&
          key.itemKind == PatchedItemKind.Flora &&
          options.floraCycleIndex.isEmpty
      )(
        MenuExportWriteIssue.FloraCycleExpansionRequired(key)
      )
    val itemParentIssue =
      Option.when(
        target.writesRelationship &&
          key.sourcePropertyId == Sc4SubmenuProperties.ItemSubmenuParentId &&
          target.desiredParents.size > 1
      )(MenuExportWriteIssue.MultipleItemSubmenuParentsUnsupported(key, target.desiredParents))
    val buttonClassIssue =
      Option.when(
        target.writesRelationship &&
          key.sourcePropertyId == Sc4SubmenuProperties.ItemSubmenuParentId &&
          itemButtonClass(key).isEmpty
      )(MenuExportWriteIssue.MissingItemButtonClass(key))
    val invalidParentIssues =
      if target.writesRelationship then
        target.desiredParents.flatMap(parentId =>
          Hex.parseU32(parentId).left.toOption.map(reason => MenuExportWriteIssue.InvalidParentId(key, parentId, reason))
        )
      else Vector.empty

    Vector(unknownIssue, propertyIssue, clearIssue, floraIssue, itemParentIssue, buttonClassIssue).flatten ++ invalidParentIssues

  private def exportTargets(plan: MenuExportPlan, options: MenuExportWriteOptions): Vector[MenuExportTargetPlan] =
    options.scope match
      case MenuExportWriteScope.PendingChanges =>
        plan.changedTargets
      case MenuExportWriteScope.ManagedOutput =>
        plan.targets.filter(_.hasManagedOutputIntent)

  private def supportedPatchProperty(propertyId: Int): Boolean =
    propertyId == Sc4SubmenuProperties.BuildingSubmenus ||
      propertyId == Sc4SubmenuProperties.ItemSubmenuParentId

  private def toPatches(targets: Vector[MenuExportTargetPlan], options: MenuExportWriteOptions): Vector[DbpfCohortPatch] =
    val usedInstances = mutable.Set.from(
      options.reservedTgis.collect {
        case TgiKey(TgiKey.CohortType, GeneratedPatchIds.ExemplarPatchGroupId, iid) => iid
      }
    )
    patchBatches(targets, options).map { batch =>
      DbpfCohortPatch(
        entryTgi = generatedPatchTgi(batch, usedInstances),
        targetPairs = batch.targetPairs,
        properties = batch.properties
      )
    }

  private def patchBatches(targets: Vector[MenuExportTargetPlan], options: MenuExportWriteOptions): Vector[PatchBatch] =
    val batches = mutable.LinkedHashMap.empty[Vector[DbpfWritableProperty], PatchBatchBuilder]
    targets.foreach { target =>
      patchFragments(target, options).foreach { fragment =>
        val batch = batches.getOrElseUpdate(fragment.properties, PatchBatchBuilder(fragment.properties))
        fragment.targetKeys.foreach(batch.targetKeys.addOne)
        fragment.targetPairs.foreach(batch.targetPairs.add)
      }
    }
    batches.valuesIterator.map(_.result()).toVector

  private def patchFragments(target: MenuExportTargetPlan, options: MenuExportWriteOptions): Vector[PatchFragment] =
    val fragments = Vector.newBuilder[PatchFragment]
    if target.writesRelationship then
      fragments += PatchFragment(
        properties = relationshipProperties(target),
        targetPairs = relationshipTargetPairs(target, options),
        targetKeys = Vector(target.key)
      )
    itemOrderProperty(target).foreach { property =>
      fragments += PatchFragment(
        properties = Vector(property),
        targetPairs = representativeTargetPair(target),
        targetKeys = Vector(target.key)
      )
    }
    fragments.result()

  private def relationshipTargetPairs(target: MenuExportTargetPlan, options: MenuExportWriteOptions): Vector[(Int, Int)] =
    MenuExportGeneratedTargetKey
      .relationshipTargetTgis(target.key, options.floraCycleIndex)
      .map(tgi => tgi.gid -> tgi.iid)

  private def representativeTargetPair(target: MenuExportTargetPlan): Vector[(Int, Int)] =
    Vector(target.key.target.exemplarTgi).map(tgi => tgi.gid -> tgi.iid)

  private def relationshipProperties(target: MenuExportTargetPlan): Vector[DbpfWritableProperty] =
    val parents = target.desiredParents.map(parentId => Hex.parseU32(parentId).toOption.get)
    target.key.sourcePropertyId match
      case Sc4SubmenuProperties.BuildingSubmenus =>
        Vector(DbpfWritableProperty.U32Multi(Sc4SubmenuProperties.BuildingSubmenus, parents))
      case Sc4SubmenuProperties.ItemSubmenuParentId =>
        Vector(
          DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ItemSubmenuParentId, parents.head),
          DbpfWritableProperty.U32Single(Sc4SubmenuProperties.ItemButtonClass, itemButtonClass(target.key).get)
        )
      case other =>
        throw IllegalArgumentException(s"Unsupported cohort patch property ${Hex.u32(other)}")

  private def itemOrderProperty(target: MenuExportTargetPlan): Option[DbpfWritableProperty] =
    target.orderHints.headOption.map(hint =>
      DbpfWritableProperty.U32Single(
        Sc4SubmenuProperties.ItemOrder,
        hint.order
      )
    )

  private def itemButtonClass(key: MenuExportTargetKey): Option[Int] =
    key.buttonClass.orElse(
      key.itemKind match
        case PatchedItemKind.Building => Some(ItemButtonClass.BuildingUnhiddenInSubmenu.id)
        case PatchedItemKind.Network  => Some(ItemButtonClass.NetworkItemInSubmenu.id)
        case PatchedItemKind.Flora    => Some(ItemButtonClass.FloraItemInSubmenu.id)
        case PatchedItemKind.Unknown  => None
    )

  private def generatedPatchTgi(key: MenuExportTargetKey, usedInstances: mutable.Set[Int]): TgiKey =
    TgiKey(
      TgiKey.CohortType,
      GeneratedPatchIds.ExemplarPatchGroupId,
      uniqueInstanceId(patchSeed(key), usedInstances)
    )

  private def generatedPatchTgi(batch: PatchBatch, usedInstances: mutable.Set[Int]): TgiKey =
    TgiKey(
      TgiKey.CohortType,
      GeneratedPatchIds.ExemplarPatchGroupId,
      uniqueInstanceId(patchSeed(batch), usedInstances)
    )

  private def patchSeed(key: MenuExportTargetKey): String =
    Vector(
      "sc4-menu-builder",
      key.sourcePropertyId.toString,
      key.itemKind.toString,
      key.target.exemplarTgi.display,
      key.buttonClass.map(Hex.u32).getOrElse("")
    ).mkString("|")

  private def patchSeed(batch: PatchBatch): String =
    if batch.targetKeys.size == 1 then patchSeed(batch.targetKeys.head)
    else
      ("sc4-menu-builder-batch" +: batch.properties.map(propertySeed)).mkString("|")

  private def propertySeed(property: DbpfWritableProperty): String =
    property match
      case DbpfWritableProperty.U32Single(id, value) =>
        s"${Hex.u32(id)}=${Hex.u32(value)}"
      case DbpfWritableProperty.U32Multi(id, values) =>
        s"${Hex.u32(id)}=${values.map(Hex.u32).mkString(",")}"
      case DbpfWritableProperty.StringSingle(id, value) =>
        s"${Hex.u32(id)}=$value"

  private def uniqueInstanceId(seed: String, usedInstances: mutable.Set[Int]): Int =
    StableInstanceIds.unique(seed, usedInstances)

  private final case class PatchBatch(
      properties: Vector[DbpfWritableProperty],
      targetPairs: Vector[(Int, Int)],
      targetKeys: Vector[MenuExportTargetKey]
  )

  private final case class PatchFragment(
      properties: Vector[DbpfWritableProperty],
      targetPairs: Vector[(Int, Int)],
      targetKeys: Vector[MenuExportTargetKey]
  )

  private final class PatchBatchBuilder(val properties: Vector[DbpfWritableProperty]):
    val targetPairs: mutable.LinkedHashSet[(Int, Int)] = mutable.LinkedHashSet.empty
    val targetKeys: mutable.ArrayBuffer[MenuExportTargetKey] = mutable.ArrayBuffer.empty

    def result(): PatchBatch =
      PatchBatch(
        properties = properties,
        targetPairs = targetPairs.toVector,
        targetKeys = targetKeys.toVector
      )

private object ExportIssueText:
  def join(values: Vector[String]): String =
    values.mkString(", ")

package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.model.{Hex, Sc4SubmenuProperties, TgiKey, TopLevelMenuIds}
import ch.jevans.sc4menu.scan.PluginLoadOrder

import java.nio.file.Path
import java.util.Locale

final case class LocatedSubmenuButton(
    definition: SubmenuButtonDefinition,
    relativePath: Path
):
  def id: Option[String] = definition.buttonId
  def parentId: Option[String] = definition.parentId

final case class MenuParentRef(
    id: String,
    label: String,
    source: MenuParentSource,
    relativePath: Option[Path]
)

enum MenuParentSource:
  case TopLevel
  case SubmenuButton
  case CanonicalSource

final case class OrphanedMenuEntry(
    button: LocatedSubmenuButton,
    missingParentId: String,
    availableParents: Vector[MenuParentRef]
):
  def buttonId: Option[String] = button.id
  def relativePath: Path = button.relativePath

final case class MenuTopology(
    buttons: Vector[LocatedSubmenuButton],
    childrenByParentId: Map[String, Vector[LocatedSubmenuButton]],
    duplicateButtonIds: Map[String, Vector[LocatedSubmenuButton]],
    orphanEntries: Vector[OrphanedMenuEntry],
    availableParents: Vector[MenuParentRef]
):
  def orphanButtons: Vector[LocatedSubmenuButton] = orphanEntries.map(_.button)

  def topLevelParentIds: Vector[String] =
    childrenByParentId.keysIterator
      .filter(TopLevelMenuIds.LabelByHex.contains)
      .toVector
      .sortBy(id => TopLevelMenuIds.LabelByHex.getOrElse(id, id))

  def childrenOf(parentId: String): Vector[LocatedSubmenuButton] =
    childrenByParentId.getOrElse(parentId, Vector.empty)

object MenuTopology:
  def fromFacts(facts: Vector[SubmenuPackageFacts], extraParents: Vector[MenuParentRef] = Vector.empty): MenuTopology =
    val orderedFacts = facts.sortBy(fact => PluginLoadOrder.sortKey(fact.packageIndex.file.relativePath))
    val discoveredButtons =
      orderedFacts.zipWithIndex.flatMap { case (fact, packageOrdinal) =>
        fact.submenuButtons.zipWithIndex.map { case (button, buttonOrdinal) =>
          DiscoveredButton(
            LocatedSubmenuButton(button, fact.packageIndex.file.relativePath),
            packageOrdinal,
            buttonOrdinal
          )
        }
      }
    val allButtons = discoveredButtons.map(_.button)
    val unpatchedButtons = effectiveButtons(discoveredButtons)
    val buttons = applyButtonPatches(unpatchedButtons, buttonPatches(facts))

    val byParent =
      buttons
        .flatMap(button => button.parentId.map(parentId => parentId -> button))
        .groupBy(_._1)
        .view
        .mapValues(_.map(_._2).sortBy(MenuDisplayOrdering.buttonSortKey))
        .toMap

    val duplicateIds =
      allButtons
        .flatMap(button => button.id.map(id => id -> button))
        .groupBy(_._1)
        .view
        .mapValues(values => PluginLoadOrder.sortByPath(values.map(_._2))(_.relativePath))
        .toMap
        .filter(_._2.size > 1)

    val effectiveById =
      buttons
        .flatMap(button => button.id.map(id => id -> button))
        .groupBy(_._1)
        .view
        .mapValues(values => PluginLoadOrder.sortByPath(values.map(_._2))(_.relativePath))
        .toMap

    val availableParents = buildAvailableParents(effectiveById, extraParents)
    val knownParents = availableParents.map(_.id).toSet
    val orphans =
      buttons
        .flatMap(button => button.parentId.collect {
          case parent if !knownParents.contains(parent) =>
            OrphanedMenuEntry(button, parent, availableParents)
        })
        .sortBy(orphan => PluginLoadOrder.sortKey(orphan.relativePath))

    MenuTopology(
      buttons = buttons,
      childrenByParentId = byParent,
      duplicateButtonIds = duplicateIds,
      orphanEntries = orphans,
      availableParents = availableParents
    )

  private final case class DiscoveredButton(
      button: LocatedSubmenuButton,
      packageOrdinal: Int,
      buttonOrdinal: Int
  )

  private final case class ButtonPatch(
      targetTgi: TgiKey,
      parentId: Option[String],
      itemOrder: Option[Int],
      packageOrdinal: Int,
      patchOrdinal: Int
  )

  private def effectiveButtons(buttons: Vector[DiscoveredButton]): Vector[LocatedSubmenuButton] =
    buttons
      .groupBy(_.button.definition.entryTgi)
      .values
      .map(_.maxBy(button => button.packageOrdinal -> button.buttonOrdinal).button)
      .toVector
      .sortBy(button => PluginLoadOrder.sortKey(button.relativePath))

  private def buttonPatches(facts: Vector[SubmenuPackageFacts]): Vector[ButtonPatch] =
    facts.sortBy(fact => PluginLoadOrder.sortKey(fact.packageIndex.file.relativePath)).zipWithIndex.flatMap { case (fact, packageOrdinal) =>
      fact.patchCohorts.zipWithIndex.flatMap { case (patch, patchOrdinal) =>
        val parentPatch =
          patch.assignments.find(_.patchesSubmenuButton).map(_.parentId)
        val orderPatch =
          Option.when(patch.patchedProperties.contains(Sc4SubmenuProperties.ItemOrder))(patch.itemOrder).flatten
        if parentPatch.isEmpty && orderPatch.isEmpty then Vector.empty
        else
          patch.targetPairs.flatMap { case (groupId, instanceId) =>
            for
              gid <- Hex.parseU32(groupId).toOption
              iid <- Hex.parseU32(instanceId).toOption
            yield ButtonPatch(
              targetTgi = TgiKey(TgiKey.ExemplarType, gid, iid),
              parentId = parentPatch,
              itemOrder = orderPatch,
              packageOrdinal = packageOrdinal,
              patchOrdinal = patchOrdinal
            )
          }
      }
    }

  private def applyButtonPatches(
      buttons: Vector[LocatedSubmenuButton],
      patches: Vector[ButtonPatch]
  ): Vector[LocatedSubmenuButton] =
    if patches.isEmpty then buttons
    else
      val patchesByTarget =
        patches.groupBy(_.targetTgi).view.mapValues(_.sortBy(patch => patch.packageOrdinal -> patch.patchOrdinal)).toMap
      buttons.map: button =>
        patchesByTarget.get(button.definition.entryTgi) match
          case None =>
            button
          case Some(buttonPatches) =>
            buttonPatches.foldLeft(button) { (current, patch) =>
              current.copy(
                definition = current.definition.copy(
                  parentId = patch.parentId.orElse(current.definition.parentId),
                  order = patch.itemOrder.map(Hex.u32).orElse(current.definition.order)
                )
              )
            }

  private def buildAvailableParents(
      byId: Map[String, Vector[LocatedSubmenuButton]],
      extraParents: Vector[MenuParentRef]
  ): Vector[MenuParentRef] =
    val topLevel =
      TopLevelMenuIds.LabelByHex.toVector
        .sortBy(_._2)
        .map { case (id, label) => MenuParentRef(id, label, MenuParentSource.TopLevel, None) }

    val submenuParents =
      byId.toVector
        .sortBy { case (id, buttons) => buttons.headOption.map(button => PluginLoadOrder.sortKey(button.relativePath)).getOrElse(id.toLowerCase(Locale.ROOT)) }
        .map { case (id, buttons) =>
          val first = buttons.head
          MenuParentRef(id, labelForButton(first), MenuParentSource.SubmenuButton, Some(first.relativePath))
        }

    dedupeParents(topLevel ++ extraParents ++ submenuParents)

  private def dedupeParents(parents: Vector[MenuParentRef]): Vector[MenuParentRef] =
    parents
      .groupBy(_.id)
      .view
      .mapValues(_.last)
      .values
      .toVector
      .sortBy(parent => (parent.source.ordinal, parent.label.toLowerCase(Locale.ROOT), parent.id))

  private def labelForButton(button: LocatedSubmenuButton): String =
    val name = button.relativePath.getFileName.toString
    name
      .stripSuffix(".dat")
      .stripPrefix("submenu-")
      .stripPrefix("button-")
      .replace('-', ' ')

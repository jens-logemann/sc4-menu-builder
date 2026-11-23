package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.managed.ManagedGeneratedEntryAlias
import ch.jevans.sc4menu.menu.{
  MenuEditDraft,
  MenuEntryRef,
  MenuRelationshipSemantics,
  PatchTargetReference,
  VanillaMenuEntry,
  VanillaMenuEntryIndex
}
import ch.jevans.sc4menu.menu.MenuRelationshipSemantics.TargetKey

import scala.collection.mutable

final case class EntryAliasMenuLocation(label: String, menuPath: String):
  def displayText: String =
    s"$label -> $menuPath"

final case class EntryMenuLocation(parentId: String, menuPath: String, selectable: Boolean = true)

final case class EntryMenuRelationship(
    menuPaths: Vector[String] = Vector.empty,
    aliases: Vector[EntryAliasMenuLocation] = Vector.empty,
    menuLocations: Vector[EntryMenuLocation] = Vector.empty
):
  def selectableLocations: Vector[EntryMenuLocation] =
    menuLocations.filter(_.selectable)

  def isEmpty: Boolean =
    menuPaths.size <= 1 && aliases.isEmpty

  def detailLines: Vector[String] =
    val menuLines =
      Option.when(menuPaths.size > 1)(
        Vector(I18n.text("details.fact.allMenuLocations.label")) ++ menuPaths.map(path => s"- $path")
      ).toVector.flatten
    val aliasLines =
      Option.when(aliases.nonEmpty)(
        Vector(I18n.text("details.fact.aliases.label")) ++ aliases.map(alias => s"- ${alias.displayText}")
      ).toVector.flatten
    menuLines ++ aliasLines

  def tooltipFacts: Vector[(String, String)] =
    Vector(
      Option.when(aliases.nonEmpty)(
        I18n.text("details.fact.aliases.label") -> aliases.map(_.displayText).mkString("; ")
      )
    ).flatten

  def tooltipLists: Vector[(String, Vector[String])] =
    Option
      .when(menuPaths.size > 1)(I18n.text("details.fact.allMenuLocations.label") -> menuPaths)
      .toVector

  def searchText: String =
    (menuPaths ++ aliases.flatMap(alias => Vector(alias.label, alias.menuPath))).mkString(" ")

final case class EntryMenuRelationshipIndex(
    byEntry: Map[MenuEntryRef, EntryMenuRelationship],
    byTarget: Map[TargetKey, EntryMenuRelationship] = Map.empty
):
  lazy val signature: Int =
    (byEntry, byTarget).##

  def relationshipFor(entry: MenuEntryRef): EntryMenuRelationship =
    val normalized = EntryMenuRelationshipIndex.normalize(entry)
    byEntry
      .get(normalized)
      .orElse(byTarget.get(MenuRelationshipSemantics.targetKey(normalized)))
      .getOrElse(EntryMenuRelationship())

object EntryMenuRelationshipIndex:
  val Empty: EntryMenuRelationshipIndex =
    EntryMenuRelationshipIndex(Map.empty)

  def build(
      draft: MenuEditDraft,
      implicitEntries: Option[VanillaMenuEntryIndex],
      generatedAliases: Vector[ManagedGeneratedEntryAlias],
      menuPaths: MenuPathLabelIndex
  ): EntryMenuRelationshipIndex =
    if draft.visibleAssignments.isEmpty && implicitEntries.forall(_.entries.isEmpty) && generatedAliases.isEmpty then Empty
    else
      val menuLocations = mutable.LinkedHashMap.empty[TargetKey, mutable.LinkedHashMap[String, EntryMenuLocation]]
      val entryRefsByTarget = mutable.LinkedHashMap.empty[TargetKey, mutable.LinkedHashSet[MenuEntryRef]]
      val implicitOverrides = MenuRelationshipSemantics.explicitRelationshipTargets(draft)

      def addLocation(entry: MenuEntryRef, parentId: String): Unit =
        val key = normalize(entry)
        val target = MenuRelationshipSemantics.targetKey(key)
        val locations = menuLocations.getOrElseUpdate(target, mutable.LinkedHashMap.empty[String, EntryMenuLocation])
        locations.getOrElseUpdate(parentId, EntryMenuLocation(parentId, menuPaths.pathText(parentId), menuPaths.hasPath(parentId)))
        val refs = entryRefsByTarget.getOrElseUpdate(target, mutable.LinkedHashSet.empty[MenuEntryRef])
        refs += key

      draft.visibleAssignments.foreach(assignment =>
        addLocation(assignment.entry, assignment.parentId)
      )

      implicitEntries.foreach(index =>
        index.entries.foreach(entry =>
          val ref = entryRef(entry)
          if !implicitOverrides.contains(MenuRelationshipSemantics.targetKey(ref)) then
            addLocation(ref, entry.parentId)
        )
      )

      val aliasesBySource =
        generatedAliases
          .groupBy(alias => MenuRelationshipSemantics.targetKey(normalize(alias.alias.spec.sourceEntry)))
          .view
          .mapValues(aliases =>
            aliases.map(alias => EntryAliasMenuLocation(alias.label, menuPaths.pathText(alias.alias.targetParentIdHex)))
          )
          .toMap

      val keys = menuLocations.keySet.toSet ++ aliasesBySource.keySet
      val relationshipsByTarget =
        keys.iterator.map { key =>
          val locations = menuLocations.get(key).map(_.values.toVector).getOrElse(Vector.empty)
          val paths = locations.filter(_.selectable).map(_.menuPath).distinct
          val aliases = aliasesBySource.getOrElse(key, Vector.empty).distinct
          key -> EntryMenuRelationship(paths, aliases, locations)
        }.toMap
      val relationshipsByEntry =
        relationshipsByTarget.iterator.flatMap { case (key, relationship) =>
          val refs = entryRefsByTarget.get(key).map(_.toVector).getOrElse(Vector.empty)
          (refs :+ entryRefForTarget(key)).distinct.map(ref => ref -> relationship)
        }.toMap
      EntryMenuRelationshipIndex(relationshipsByEntry, relationshipsByTarget)

  private[ui] def normalize(entry: MenuEntryRef): MenuEntryRef =
    MenuRelationshipSemantics.displayEntryRef(entry)

  private def entryRef(entry: VanillaMenuEntry): MenuEntryRef =
    normalize(
      MenuEntryRef(
        entry.itemKind,
        PatchTargetReference(entry.targetTgi.gid, entry.targetTgi.iid),
        None
      )
    )

  private def entryRefForTarget(key: TargetKey): MenuEntryRef =
    MenuEntryRef(
      key.itemKind,
      PatchTargetReference(key.targetTgi.gid, key.targetTgi.iid),
      None
    )

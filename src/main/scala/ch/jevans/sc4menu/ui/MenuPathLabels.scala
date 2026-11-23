package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.menu.LocatedSubmenuButton
import ch.jevans.sc4menu.model.{CoreGameMenuGroups, TopLevelMenuIds}

import scala.collection.mutable

final case class MenuPathLabelIndex(pathsByParentId: Map[String, Vector[String]], fallbackLabel: String => String):
  def hasPath(parentId: String): Boolean =
    pathsByParentId.contains(parentId)

  def pathSegments(parentId: String): Vector[String] =
    pathsByParentId.getOrElse(parentId, Vector(fallbackLabel(parentId)))

  def pathText(parentId: String): String =
    MenuPathLabelIndex.pathText(pathSegments(parentId))

object MenuPathLabelIndex:
  val Separator = " > "

  def pathText(labels: Vector[String]): String =
    labels.filter(_.trim.nonEmpty).mkString(Separator)

  def build(
      buttons: Vector[LocatedSubmenuButton],
      childrenByParentId: Map[String, Vector[LocatedSubmenuButton]],
      buttonLabel: LocatedSubmenuButton => String,
      fallbackLabel: String => String
  ): MenuPathLabelIndex =
    val paths = mutable.LinkedHashMap.empty[String, Vector[String]]
    val reachedButtons = mutable.LinkedHashSet.empty[LocatedSubmenuButton]

    def walk(parentId: String, parentPath: Vector[String], visitedParents: Set[String]): Unit =
      childrenByParentId.getOrElse(parentId, Vector.empty).foreach { button =>
        reachedButtons += button
        button.id.foreach { childId =>
          val childPath = parentPath :+ buttonLabel(button)
          paths.getOrElseUpdate(childId, childPath)
          if !visitedParents.contains(childId) then
            walk(childId, childPath, visitedParents + childId)
        }
      }

    CoreGameMenuGroups.All.foreach { group =>
      group.topLevelMenuHexIds.foreach { parentId =>
        val topLevelPath = Vector(group.label, TopLevelMenuIds.LabelByHex.getOrElse(parentId, parentId))
        paths.getOrElseUpdate(parentId, topLevelPath)
        walk(parentId, topLevelPath, Set(parentId))
      }
    }

    buttons.filterNot(reachedButtons).foreach { button =>
      button.id.foreach { id =>
        paths.getOrElseUpdate(id, Vector(I18n.text("iconSource.detail.orphanedOrHiddenMenus"), buttonLabel(button)))
      }
    }

    MenuPathLabelIndex(paths.toMap, fallbackLabel)

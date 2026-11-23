package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.dbpf.ImageResourceSnapshot
import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.menu.{CoreMenuIconResolution, EntryDisplayKey, LocatedSubmenuButton}
import ch.jevans.sc4menu.model.{CoreGameMenuGroup, CoreGameMenuGroups, TgiKey, TopLevelMenuIds}

import java.nio.file.Path
import java.util.Locale
import scala.collection.mutable

object IconBuilderSourceCatalog:
  def allSources(
      rows: Iterable[EntryTableRow],
      analyses: Iterable[TargetAnalysisResult],
      coreMenuIcons: CoreMenuIconResolution,
      buttons: Vector[LocatedSubmenuButton],
      childrenByParentId: Map[String, Vector[LocatedSubmenuButton]],
      buttonLabel: LocatedSubmenuButton => String,
      buttonIcon: LocatedSubmenuButton => Option[ImageResourceSnapshot],
      canonicalSourceButtonIds: Set[String] = Set.empty
  ): Vector[IconBuilderSource] =
    IconBuilderSource.unique(
      treeSources(coreMenuIcons, buttons, childrenByParentId, buttonLabel, buttonIcon, canonicalSourceButtonIds) ++
        IconBuilderSource.fromRows(rows) ++
        entryDisplaySources(analyses)
    )

  def entryDisplaySources(analyses: Iterable[TargetAnalysisResult]): Vector[IconBuilderSource] =
    IconBuilderSource.unique(
      analyses.toVector.flatMap { analysis =>
        val menuIds = entryMenuIds(analysis)
        analysis.entryDisplays.displaysByKey.valuesIterator.flatMap { display =>
          display.icon.filter(_.bytes.nonEmpty).map { icon =>
            IconBuilderSource(
              label = display.label,
              detail = I18n.text("iconSource.detail.menuEntryKind", display.key.itemKind),
              icon = icon,
              ownerTgi = Some(display.key.targetTgi),
              searchTerms = Vector(display.key.itemKind.toString) ++
                display.sourcePath.map(_.toString) ++
                analysis.parentId.toVector,
              kind = IconBuilderSourceKind.Entry,
              menuIds = menuIds.getOrElse(display.key, analysis.parentId.toSet),
              sourcePath = display.sourcePath
            )
          }
        }
      }
    )

  def treeSources(
      coreMenuIcons: CoreMenuIconResolution,
      buttons: Vector[LocatedSubmenuButton],
      childrenByParentId: Map[String, Vector[LocatedSubmenuButton]],
      buttonLabel: LocatedSubmenuButton => String,
      buttonIcon: LocatedSubmenuButton => Option[ImageResourceSnapshot],
      canonicalSourceButtonIds: Set[String] = Set.empty
  ): Vector[IconBuilderSource] =
    val sources = Vector.newBuilder[IconBuilderSource]
    val reachedButtons = mutable.LinkedHashSet.empty[LocatedSubmenuButton]
    val buttonIconCache = mutable.Map.empty[LocatedSubmenuButton, Option[ImageResourceSnapshot]]

    def cachedButtonIcon(button: LocatedSubmenuButton): Option[ImageResourceSnapshot] =
      buttonIconCache.getOrElseUpdate(button, buttonIcon(button).filter(_.bytes.nonEmpty))

    def parentIcon(parentId: String): Option[ImageResourceSnapshot] =
      coreMenuIcons
        .parentIcon(parentId)
        .filter(_.bytes.nonEmpty)
        .orElse(childrenByParentId.getOrElse(parentId, Vector.empty).iterator.flatMap(cachedButtonIcon).nextOption())

    def groupIcon(group: CoreGameMenuGroup): Option[ImageResourceSnapshot] =
      coreMenuIcons
        .groupIcon(group.label)
        .filter(_.bytes.nonEmpty)
        .orElse(group.topLevelMenuHexIds.iterator.flatMap(parentIcon).nextOption())

    def pathText(labels: Vector[String]): String =
      if labels.isEmpty then I18n.text("iconSource.detail.menuTree") else labels.mkString(" > ")

    def addSource(
        label: String,
        detail: String,
        icon: ImageResourceSnapshot,
        ownerTgi: Option[TgiKey],
        searchTerms: Vector[String],
        menuIds: Set[String],
        sourcePath: Option[Path] = None,
        canonicalSourceIcon: Boolean = false
    ): Unit =
      sources += IconBuilderSource(
        label = label,
        detail = detail,
        icon = icon,
        ownerTgi = ownerTgi,
        searchTerms = searchTerms ++ sourcePath.map(_.toString),
        kind = IconBuilderSourceKind.MenuTree,
        menuIds = menuIds,
        sourcePath = sourcePath,
        canonicalSourceIcon = canonicalSourceIcon
      )

    def addButton(button: LocatedSubmenuButton, parentPath: Vector[String]): Unit =
      cachedButtonIcon(button).foreach { icon =>
        val label = buttonLabel(button)
        val parentIds = button.definition.parentId.toSet
        addSource(
          label = label,
          detail = I18n.text("iconSource.detail.menuButton", pathText(parentPath)),
          icon = icon,
          ownerTgi = Some(button.definition.entryTgi),
          searchTerms = parentPath ++ Vector(button.definition.displayId, button.relativePath.toString),
          menuIds = parentIds ++ button.id.toSet,
          sourcePath = Some(button.relativePath),
          canonicalSourceIcon = button.id.exists(canonicalSourceButtonIds.contains) || isCanonicalSourcePath(button.relativePath)
        )
      }

    def walk(parentId: String, parentPath: Vector[String], visitedParents: Set[String]): Unit =
      childrenByParentId.getOrElse(parentId, Vector.empty).foreach { button =>
        reachedButtons += button
        addButton(button, parentPath)
        button.id.filterNot(visitedParents).foreach { childId =>
          walk(childId, parentPath :+ buttonLabel(button), visitedParents + childId)
        }
      }

    CoreGameMenuGroups.All.foreach { group =>
      groupIcon(group).foreach { icon =>
        addSource(
          label = group.label,
          detail = I18n.text("iconSource.detail.mainMenuGroup"),
          icon = icon,
          ownerTgi = None,
          searchTerms = group.topLevelMenuHexIds,
          menuIds = group.topLevelMenuHexIds.toSet
        )
      }
      group.topLevelMenuHexIds.foreach { parentId =>
        val label = TopLevelMenuIds.LabelByHex.getOrElse(parentId, parentId)
        parentIcon(parentId).foreach { icon =>
          addSource(
            label = label,
            detail = I18n.text("iconSource.detail.topLevelMenu", group.label),
            icon = icon,
            ownerTgi = None,
            searchTerms = Vector(parentId, group.label),
            menuIds = Set(parentId)
          )
        }
        walk(parentId, Vector(group.label, label), Set(parentId))
      }
    }

    buttons.filterNot(reachedButtons).foreach { button =>
      addButton(button, Vector(I18n.text("iconSource.detail.orphanedOrHiddenMenus")))
    }

    IconBuilderSource.unique(sources.result())

  private def isCanonicalSourcePath(path: Path): Boolean =
    val normalized = path.toString.toLowerCase(Locale.ROOT)
    normalized.contains("scoty") || normalized.contains("scotty")

  private def entryMenuIds(analysis: TargetAnalysisResult): Map[EntryDisplayKey, Set[String]] =
    val entries =
      analysis.vanillaEntries.allEntries.map(entry =>
        EntryDisplayKey(entry.itemKind, entry.targetTgi) -> entry.parentId
      ) ++
        analysis.resolution.targets.map(target =>
          EntryDisplayKey(target.assignment.itemKind, target.targetTgi) -> target.assignment.parentId
        )
    entries
      .groupMap(_._1)(_._2)
      .view
      .mapValues(_.toSet)
      .toMap
end IconBuilderSourceCatalog

package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.CoreMenuIconResolution
import ch.jevans.sc4menu.model.CoreGameMenuGroups

import javax.swing.Icon

private[ui] object TreeCoreIconProvider:
  def parentIcon(
      parentId: String,
      snapshotIcons: Option[CoreMenuIconResolution],
      maxWidth: Int = 24,
      maxHeight: Int = 24
  ): Option[Icon] =
    snapshotIcons
      .flatMap(_.parentIcon(parentId))
      .flatMap(Sc4IconFactory.icon(_, maxWidth, maxHeight))

  def groupIcon(
      label: String,
      snapshotIcons: Option[CoreMenuIconResolution],
      parentIcon: String => Option[Icon],
      maxWidth: Int = 32,
      maxHeight: Int = 24
  ): Option[Icon] =
    snapshotIcons
      .flatMap(_.groupIcon(label))
      .flatMap(Sc4IconFactory.icon(_, maxWidth, maxHeight))
      .orElse(
        CoreGameMenuGroups.All
          .find(_.label == label)
          .flatMap(group => group.topLevelMenuHexIds.iterator.flatMap(parentIcon).toVector.headOption)
      )

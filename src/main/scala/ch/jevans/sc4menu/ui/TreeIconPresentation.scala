package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.dbpf.ImageResourceSnapshot
import ch.jevans.sc4menu.menu.{CoreMenuIconResolution, LocatedSubmenuButton}
import javax.swing.Icon

private[ui] object TreeIconPresentation:
  trait Host:
    def coreIcons: Option[CoreMenuIconResolution]
    def children(parentId: String): Vector[LocatedSubmenuButton]
    def buttonImage(button: LocatedSubmenuButton): Option[ImageResourceSnapshot]

/** View-local memoization; display image suppliers retain generated/managed resource precedence. */
private[ui] final class TreeIconPresentation(host: TreeIconPresentation.Host):
  private var buttonCache = Map.empty[LocatedSubmenuButton, Option[Icon]]
  private var coreCache = Map.empty[String, Icon]

  def clear(): Unit =
    buttonCache = Map.empty
    coreCache = Map.empty

  def payloadIcon(payload: MenuTreePayload): Option[Icon] =
    payload.button.flatMap(buttonIcon)
      .orElse(payload.parentId.flatMap(parentIcon))
      .orElse(groupIcon(payload.label))

  def payloadTooltipIcon(payload: MenuTreePayload, snapshotAvailable: Boolean): Option[Icon] =
    if snapshotAvailable && payload.button.nonEmpty then payload.button.flatMap(buttonTooltipIcon)
    else payload.parentId.flatMap(parentTooltipIcon).orElse(groupTooltipIcon(payload.label))

  private def buttonIcon(button: LocatedSubmenuButton): Option[Icon] =
    buttonCache.get(button) match
      case Some(icon) => icon
      case None =>
        val icon = host.buttonImage(button).flatMap(Sc4IconFactory.icon(_, 24))
        buttonCache = buttonCache.updated(button, icon)
        icon

  private def parentIcon(parentId: String): Option[Icon] =
    cachedCoreIcon(s"parent:$parentId") {
      TreeCoreIconProvider.parentIcon(parentId, host.coreIcons)
        .orElse(host.children(parentId).iterator.flatMap(buttonIcon).toVector.headOption)
    }

  private def groupIcon(label: String): Option[Icon] =
    cachedCoreIcon(s"group:$label") {
      TreeCoreIconProvider.groupIcon(label, host.coreIcons, parentIcon)
    }

  private def parentTooltipIcon(parentId: String): Option[Icon] =
    TreeCoreIconProvider.parentIcon(parentId, host.coreIcons,
      Sc4IconFactory.TooltipMaxIconSize, Sc4IconFactory.TooltipMaxIconSize)
      .orElse(host.children(parentId).iterator.flatMap(buttonTooltipIcon).toVector.headOption)

  private def groupTooltipIcon(label: String): Option[Icon] =
    TreeCoreIconProvider.groupIcon(label, host.coreIcons, parentTooltipIcon,
      Sc4IconFactory.TooltipMaxIconSize, Sc4IconFactory.TooltipMaxIconSize)

  private def buttonTooltipIcon(button: LocatedSubmenuButton): Option[Icon] =
    host.buttonImage(button).flatMap(Sc4IconFactory.naturalIcon)

  private def cachedCoreIcon(key: String)(resolve: => Option[Icon]): Option[Icon] =
    val (next, icon) = TreeIconCacheSupport.getOrResolve(coreCache, key)(resolve)
    coreCache = next
    icon

package ch.jevans.sc4menu.ui

import javax.swing.Icon

private[ui] object TreeIconCacheSupport:
  def getOrResolve[K](cache: Map[K, Icon], key: K)(resolve: => Option[Icon]): (Map[K, Icon], Option[Icon]) =
    cache.get(key) match
      case Some(icon) => cache -> Some(icon)
      case None =>
        val icon = resolve
        icon match
          case Some(value) => cache.updated(key, value) -> Some(value)
          case None        => cache -> None

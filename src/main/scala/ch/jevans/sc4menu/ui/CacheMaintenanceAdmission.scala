package ch.jevans.sc4menu.ui

import javax.swing.SwingUtilities

/** Shared EDT admission for explicit prune/rebuild requests, including confirmation. */
final class CacheMaintenanceAdmission:
  private var active: Option[Object] = None
  def acquire(): Option[Object] =
    require(SwingUtilities.isEventDispatchThread)
    if active.nonEmpty then None
    else
      val token = Object()
      active = Some(token)
      Some(token)
  def release(token: Object): Unit =
    require(SwingUtilities.isEventDispatchThread)
    if active.contains(token) then active = None

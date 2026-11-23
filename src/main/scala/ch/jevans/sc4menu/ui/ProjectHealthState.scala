package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.ManagedProjectHealth

/** Keeps Health bound to its original request, including ordinary preview/Health publication. */
final class ProjectHealthState:
  private final case class Published(health: ManagedProjectHealth, deep: Boolean, intent: Option[ProjectHealthIntent])
  private var published = Published(ManagedProjectHealth.Empty, false, None)

  def health: ManagedProjectHealth = published.health

  def isCurrent(isIntentCurrent: ProjectHealthIntent => Boolean): Boolean = published.intent.exists(isIntentCurrent)

  def deepIsCurrent(isIntentCurrent: ProjectHealthIntent => Boolean): Boolean = published.deep && isCurrent(isIntentCurrent)

  def update(health: ManagedProjectHealth, deep: Boolean, intent: Option[ProjectHealthIntent]): Unit =
    published = Published(health, deep, intent)

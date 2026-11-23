package ch.jevans.sc4menu.ui

/** A completed rebuild never clears editing state; only an accepted newer reload clears safety. */
final class CacheRebuildRefreshState:
  private var revision = 0L
  private var required = false
  def isRequired: Boolean = required
  def reloadToken: Long = revision
  def rebuilt(): Unit =
    revision += 1
    required = true
  def loaded(token: Long): Unit =
    if token == revision then required = false

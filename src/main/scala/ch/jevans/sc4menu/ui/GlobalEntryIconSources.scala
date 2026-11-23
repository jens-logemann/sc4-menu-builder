package ch.jevans.sc4menu.ui

import java.util.logging.Logger

/** Cache-backed global source readiness; requesting sources queues names without forcing broad icon IO. */
private[ui] final class GlobalEntryIconSources[A](session: TargetAnalysisSession, currentSnapshot: () => Option[A],
    queueNames: A => Unit, activity: String => Unit, logger: Logger):
  private var currentSources = Vector.empty[IconBuilderSource]
  private var wasRequested = false
  def sources: Vector[IconBuilderSource] = currentSources
  def requested: Boolean = wasRequested

  def clear(): Unit =
    currentSources = Vector.empty
    wasRequested = false

  def request(valueOverride: Option[A] = None, message: Option[String] = None): Unit =
    val firstRequest = !wasRequested
    wasRequested = true
    val current = valueOverride.orElse(currentSnapshot())
    current.foreach { value =>
      if !session.cache.hasAllEntryNames then
        if firstRequest then logger.info("Queueing all-entry display-name prewarm after global icon source request")
        queueNames(value)
    }
    val refreshed = refresh()
    if !refreshed then message.foreach(activity)

  def refresh(): Boolean =
    session.cache.allEntryDisplayForRows(TargetAnalysisDisplayMode.IconsOnly) match
      case Some(analysis) =>
        wasRequested = true
        val next = IconBuilderSourceCatalog.entryDisplaySources(Vector(analysis))
        if IconBuilderSourceRefresh.signature(next) != IconBuilderSourceRefresh.signature(currentSources) then currentSources = next
        true
      case None => false

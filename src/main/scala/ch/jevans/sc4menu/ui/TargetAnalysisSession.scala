package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.EntryDisplayResolveOptions

/** Window-owned analysis state. Mutations stay on the EDT; background prewarm reads generation. */
final class TargetAnalysisSession:
  private var selected: Option[TargetAnalysisResult] = None
  private var cached: TargetAnalysisSessionCache = TargetAnalysisSessionCache.Empty
  @volatile private var revision = 0L

  def current: Option[TargetAnalysisResult] = selected
  def cache: TargetAnalysisSessionCache = cached
  def generation: Long = revision

  def select(analysis: Option[TargetAnalysisResult]): Unit = selected = analysis

  def retainScope(scope: Option[String]): Unit = selected = selected.filter(_.parentId == scope)

  def cacheResult(result: TargetAnalysisResult): Unit = cached = cached.updated(result)

  def cacheResult(scope: Option[String], options: EntryDisplayResolveOptions, result: TargetAnalysisResult): Unit =
    cached = cached.updated(scope, options, result)

  /** Install a caller-captured cache, then invalidate background analysis at the original boundary. */
  def reset(retained: TargetAnalysisSessionCache = TargetAnalysisSessionCache.Empty): Unit =
    selected = None
    cached = retained
    advanceGeneration()

  def invalidateRetainingDisplays(): Unit =
    selected = None
    cached = cached.withoutAnalysesPreservingDisplayFallbacks
    advanceGeneration()

  def discardScopes(scopes: Set[Option[String]]): Unit = cached = cached.withoutScopes(scopes)

  // Scoped invalidation advances only for all-entry scope, after the caller invalidates row caches.
  def advanceGeneration(): Unit = revision += 1

package ch.jevans.sc4menu.ui

private[ui] object EntryAnalysisInvalidationController:
  trait Effects:
    def revokeForeground(): Unit
    def revokeForegroundScopes(scopes: Set[Option[String]]): Unit
    def invalidateRows(): Unit
    def invalidateBatch(): Unit
    def clearDiagnostics(message: String): Unit

/** Preserve distinct reset and draft policies, including scoped display fallback retention. */
private[ui] final class EntryAnalysisInvalidationController(session: TargetAnalysisSession,
    effects: EntryAnalysisInvalidationController.Effects):
  def reset(message: String): Unit =
    effects.revokeForeground()
    session.reset()
    effects.invalidateRows()
    effects.invalidateBatch()
    effects.clearDiagnostics(message)

  def invalidate(invalidation: DraftAnalysisInvalidation, message: String): Unit = invalidation match
    case DraftAnalysisInvalidation.Full =>
      effects.revokeForeground()
      session.invalidateRetainingDisplays()
      effects.invalidateRows()
      effects.invalidateBatch()
      effects.clearDiagnostics(message)
    case DraftAnalysisInvalidation.Partial(scopes) =>
      effects.revokeForegroundScopes(scopes)
      session.discardScopes(scopes)
      effects.invalidateRows()
      if scopes.contains(None) then
        session.advanceGeneration()
        effects.invalidateBatch()
      session.current.foreach { analysis =>
        if scopes.contains(analysis.parentId) then
          session.select(None)
          effects.clearDiagnostics(message)
      }

package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.{DraftChangeImpact, MenuEditDraft}

enum DraftAnalysisInvalidation:
  case Full
  case Partial(scopes: Set[Option[String]])

object DraftAnalysisInvalidation:
  def forDraftChange(before: MenuEditDraft, after: MenuEditDraft, impact: DraftChangeImpact): DraftAnalysisInvalidation =
    if impact.globalTargetAnalysisAffected then Full
    else
      val impactedScopes =
        impact.parentIds.map(parentId => Some(parentId): Option[String])
      if impactedScopes.nonEmpty then Partial(impactedScopes)
      else if patchedTargetTgis(before) != patchedTargetTgis(after) || before.operations != after.operations then Full
      else Partial(impactedScopes)

  private def patchedTargetTgis(draft: MenuEditDraft): Set[ch.jevans.sc4menu.model.TgiKey] =
    draft.visibleAssignments.map(_.targetTgi).toSet

package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.menu.FloraCycleIndex

final case class EntryFloraCycleAnalysis(index: FloraCycleIndex, complete: Boolean)

object EntryFloraCycleIndexSelector:
  def forEntryRows(
      analysis: Option[EntryFloraCycleAnalysis],
      fallback: FloraCycleIndex
  ): FloraCycleIndex =
    analysis match
      case Some(value) if value.complete && value.index.size > 0 => value.index
      case Some(value) if fallback.size == 0                     => value.index
      case _                                                     => fallback

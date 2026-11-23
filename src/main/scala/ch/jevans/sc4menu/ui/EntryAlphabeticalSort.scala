package ch.jevans.sc4menu.ui

import java.text.Collator
import java.util.Locale

object EntryAlphabeticalSort:
  def sortedRows(rows: Vector[EntryTableRow], locale: Locale): Vector[EntryTableRow] =
    val collator = Collator.getInstance(locale)
    collator.setStrength(Collator.PRIMARY)
    collator.setDecomposition(Collator.CANONICAL_DECOMPOSITION)
    rows.zipWithIndex
      .sortWith { case ((left, leftIndex), (right, rightIndex)) =>
        val comparison = collator.compare(sortLabel(left), sortLabel(right))
        if comparison == 0 then leftIndex < rightIndex else comparison < 0
      }
      .map(_._1)

  private def sortLabel(row: EntryTableRow): String =
    val label = row.displayLabel.trim
    if label.nonEmpty then label else row.targetTgi.display
end EntryAlphabeticalSort

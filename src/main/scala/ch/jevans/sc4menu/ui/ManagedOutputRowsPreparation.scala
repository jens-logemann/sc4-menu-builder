package ch.jevans.sc4menu.ui

import javax.swing.SwingUtilities

/** EDT capture/publication boundary around a lazy worker-local output-state preparation. */
final class ManagedOutputRowsPreparation(
    preparation: CapturedManagedOutputUiState.Preparation,
    current: () => Boolean,
    adopt: CapturedManagedOutputUiState.ResolvedPlan => Unit
):
  requireEdt()
  private var published = false
  val state: ManagedOutputUiState = preparation.state

  def isCurrent: Boolean =
    requireEdt()
    current()

  def publish(): Unit =
    requireEdt()
    if !published && isCurrent then
      preparation.resolvedPlan.foreach(adopt)
      published = true

  private def requireEdt(): Unit =
    require(SwingUtilities.isEventDispatchThread, "Managed output row capture and publication must run on the EDT")

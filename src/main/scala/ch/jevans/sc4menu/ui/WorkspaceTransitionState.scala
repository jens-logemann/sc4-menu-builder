package ch.jevans.sc4menu.ui

import javax.swing.SwingUtilities

/** Shared settings/reload admission. Generation reads remain available to background currentness checks. */
private[ui] final class WorkspaceTransitionState:
  final class Fence private[WorkspaceTransitionState] ()
  @volatile private var generationValue = 0L
  private var activeFence: Option[Fence] = None

  def generation: Long = generationValue
  def isFenced: Boolean = activeFence.nonEmpty

  def advanceGeneration(): Long =
    requireEdt()
    generationValue += 1
    generationValue

  def acquireFence(): Fence =
    requireEdt()
    require(activeFence.isEmpty, "Workspace transition is already fenced")
    val fence = new Fence()
    activeFence = Some(fence)
    fence

  def owns(fence: Fence): Boolean = activeFence.exists(_ eq fence)

  /** An obsolete completion cannot release another settings or reload transition. */
  def release(fence: Fence): Unit =
    requireEdt()
    if owns(fence) then activeFence = None

  private def requireEdt(): Unit = require(SwingUtilities.isEventDispatchThread, "Workspace transitions belong to EDT")

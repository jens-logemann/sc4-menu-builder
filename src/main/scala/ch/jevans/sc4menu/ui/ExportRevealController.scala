package ch.jevans.sc4menu.ui

import javax.swing.SwingUtilities

private[ui] object ExportRevealController:
  enum Outcome:
    case EntryShown(targets: Vector[ExportEntryFocus])
    case EntryResolvingMenu(targets: Vector[ExportEntryFocus])
    case EntryUnavailable(targets: Vector[ExportEntryFocus])
    case ButtonShown(targets: Vector[ExportButtonFocus])
    case ButtonUnavailable(targets: Vector[ExportButtonFocus])

  trait Host:
    def prepareEntryReveal(): Unit
    def selectEntries(targets: Vector[ExportEntryFocus]): Boolean
    def selectPreferredParent(targets: Vector[ExportEntryFocus]): Boolean
    def entryAnalysisReady: Boolean
    def revealBroadEntries(targets: Vector[ExportEntryFocus]): Unit
    def selectButtons(targets: Vector[ExportButtonFocus]): Boolean
    def revealBroadButtons(targets: Vector[ExportButtonFocus]): Unit
    def report(outcome: Outcome): Unit

/** Pending navigation survives snapshot refresh; selection and rendering stay with the views. */
private[ui] final class ExportRevealController(host: ExportRevealController.Host):
  import ExportRevealController.Outcome
  private var pendingEntries: Option[Vector[ExportEntryFocus]] = None
  private var triedPreferredParent = false
  private var pendingButtons: Option[Vector[ExportButtonFocus]] = None

  def requestEntries(focuses: Vector[ExportEntryFocus]): Unit =
    requireEdt()
    val targets = focuses.distinct
    if targets.isEmpty then return
    pendingEntries = Some(targets)
    triedPreferredParent = false
    host.prepareEntryReveal()
    if host.selectEntries(targets) then
      pendingEntries = None
      host.report(Outcome.EntryShown(targets))
    else
      // Selecting a parent can synchronously publish rows and settle this request.
      triedPreferredParent = true
      if host.selectPreferredParent(targets) then
        if pendingEntries.nonEmpty && triedPreferredParent then host.report(Outcome.EntryResolvingMenu(targets))
        else if pendingEntries.isEmpty then triedPreferredParent = false
      else
        triedPreferredParent = false
        host.revealBroadEntries(targets)

  def entriesReady(): Boolean =
    requireEdt()
    pendingEntries match
      case None => false
      case Some(targets) =>
        if host.selectEntries(targets) then
          pendingEntries = None
          host.report(Outcome.EntryShown(targets))
          true
        else
          if host.entryAnalysisReady then
            if triedPreferredParent then
              triedPreferredParent = false
              host.revealBroadEntries(targets)
            else
              pendingEntries = None
              host.report(Outcome.EntryUnavailable(targets))
          false

  def requestButtons(focuses: Vector[ExportButtonFocus]): Unit =
    requireEdt()
    val targets = focuses.distinct
    if targets.isEmpty then return
    pendingButtons = Some(targets)
    if host.selectButtons(targets) then
      pendingButtons = None
      host.report(Outcome.ButtonShown(targets))
    else host.revealBroadButtons(targets)

  def buttonsReady(): Boolean =
    requireEdt()
    pendingButtons match
      case None => false
      case Some(targets) =>
        val selected = host.selectButtons(targets)
        pendingButtons = None
        host.report(if selected then Outcome.ButtonShown(targets) else Outcome.ButtonUnavailable(targets))
        selected

  private def requireEdt(): Unit = require(SwingUtilities.isEventDispatchThread, "Export reveal belongs to EDT")

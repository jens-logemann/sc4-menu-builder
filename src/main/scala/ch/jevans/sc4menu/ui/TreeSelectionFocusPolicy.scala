package ch.jevans.sc4menu.ui

object TreeSelectionFocusPolicy:
  def shouldTransferFocus(userInitiatedSelection: Boolean): Boolean =
    userInitiatedSelection

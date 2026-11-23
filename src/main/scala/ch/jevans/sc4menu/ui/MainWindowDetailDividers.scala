package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.UiPreferences
import java.awt.{Component, Point}
import javax.swing.{JSplitPane, SwingUtilities}
import javax.swing.plaf.basic.BasicSplitPaneUI
import scala.util.control.NonFatal

/** Owns vertical detail-divider restoration, alignment and preference admission. */
final class MainWindowDetailDividers(
    preferences: () => UiPreferences,
    restoringPreferences: () => Boolean,
    persistPreferences: (UiPreferences => UiPreferences) => Unit,
    realignExport: () => Unit,
    realignDiagnostics: () => Unit
):
  private val detailsSplitDefaultDividerLocation = 420
  private val treeSplitMinimumTreeHeight = MainWindowDetailDividers.MinimumTreeHeight
  private val treeSplitMinimumDetailsHeight = MainWindowDetailDividers.MinimumDetailsHeight
  private var entryDetailsSplit: Option[JSplitPane] = None
  private var treeDetailsSplit: Option[JSplitPane] = None
  private var synchronizingDetailDividers = false
  private var programmaticDetailDividerToken = 0L
  private var programmaticDetailDividerSplits = Map.empty[JSplitPane, Long]
  private val detailSplitResizeTracker = SplitPaneResizeTracker()

  def registerTree(split: JSplitPane): Unit =
    treeDetailsSplit = Some(split)
    detailSplitResizeTracker.remember(split)
    restoreTreeDetailsDividerLocation(split)

  def registerEntry(split: JSplitPane): Unit =
    entryDetailsSplit = Some(split)
    detailSplitResizeTracker.remember(split)
    restoreEntryDetailsDividerLocation(split)

  def resetEntryToDefault(): Unit =
    entryDetailsSplit.foreach(_.setDividerLocation(detailsSplitDefaultDividerLocation))

  private def restoreTreeDetailsDividerLocation(split: JSplitPane): Unit =
    val savedLocation = preferences().treeDetailsDividerLocation
    SwingUtilities.invokeLater { () =>
      val desired =
        savedLocation
          .orElse(alignedTreeDetailsDividerLocation(split))
          .getOrElse(detailsSplitDefaultDividerLocation)
      setDividerLocationWithoutSaving(split, clampedTreeDetailsDividerLocation(split, desired))
      if savedLocation.nonEmpty then synchronizePeerDetailDividersFromTree()
      else alignTreeDetailsDividerWithEntryDetails()
      realignDiagnostics()
      split.addPropertyChangeListener(JSplitPane.DIVIDER_LOCATION_PROPERTY, _ =>
        val location = split.getDividerLocation
        val resized = detailSplitResizeTracker.resizedSinceLastCheck(split)
        if location > 0 && !isProgrammaticDetailDividerChange(split) then
          if !resized then scheduleTreeDetailsDividerLocationSave(location)
          synchronizePeerDetailDividersFromTree()
          realignDiagnostics()
      )
    }

  def alignTreeDetailsDividerWithEntryDetails(): Unit =
    initializedTreeDetailsSplit.foreach { split =>
      val desired = alignedTreeDetailsDividerLocation(split).getOrElse(detailsSplitDefaultDividerLocation)
      setDividerLocationWithoutSaving(split, clampedTreeDetailsDividerLocation(split, desired))
      realignExport()
      realignDiagnostics()
    }

  private def synchronizePeerDetailDividersFromTree(): Unit =
    initializedEntryDetailsSplit.foreach { split =>
      alignedPeerDetailsDividerLocation(split).foreach(location =>
        setDividerLocationWithoutSaving(split, SplitPaneAlignmentSupport.clampedLocation(
          split.getHeight,
          location,
          treeSplitMinimumTreeHeight,
          treeSplitMinimumDetailsHeight
        ))
      )
    }
    realignExport()
    realignDiagnostics()

  private def setDividerLocationWithoutSaving(split: JSplitPane, location: Int): Unit =
    if split.getDividerLocation == location then return
    val token = markProgrammaticDetailDividerChange(split)
    synchronizingDetailDividers = true
    try split.setDividerLocation(location)
    finally
      synchronizingDetailDividers = false
      SwingUtilities.invokeLater(() => clearProgrammaticDetailDividerChange(split, token))

  private def markProgrammaticDetailDividerChange(split: JSplitPane): Long =
    programmaticDetailDividerToken += 1
    val token = programmaticDetailDividerToken
    programmaticDetailDividerSplits = programmaticDetailDividerSplits.updated(split, token)
    token

  private def clearProgrammaticDetailDividerChange(split: JSplitPane, token: Long): Unit =
    if programmaticDetailDividerSplits.get(split).contains(token) then
      programmaticDetailDividerSplits = programmaticDetailDividerSplits - split

  private def isProgrammaticDetailDividerChange(split: JSplitPane): Boolean =
    synchronizingDetailDividers || restoringPreferences() || programmaticDetailDividerSplits.contains(split)

  private def alignedTreeDetailsDividerLocation(treeSplit: JSplitPane): Option[Int] =
    initializedEntryDetailsSplit.map { entrySplit =>
      val entryDivider = Point(0, entrySplit.getDividerLocation)
      SwingUtilities.convertPoint(entrySplit, entryDivider, treeSplit).y
    }.filter(_ > 0)

  def alignedPeerDetailsDividerLocation(peerSplit: JSplitPane): Option[Int] =
    for
      treeSplit <- initializedTreeDetailsSplit
      if treeSplit.isShowing && peerSplit.isShowing
      treeDividerY <- splitDividerScreenY(treeSplit)
      peerY <- componentScreenY(peerSplit)
      localY = treeDividerY - peerY
      if localY > 0
    yield localY

  private def initializedEntryDetailsSplit: Option[JSplitPane] =
    Option(entryDetailsSplit).flatten

  private def initializedTreeDetailsSplit: Option[JSplitPane] =
    Option(treeDetailsSplit).flatten

  private def splitDividerScreenY(split: JSplitPane): Option[Int] =
    try
      split.getUI match
        case ui: BasicSplitPaneUI => Some(ui.getDivider.getLocationOnScreen.y)
        case _                    => Some(split.getLocationOnScreen.y + split.getDividerLocation)
    catch case NonFatal(_) => None

  private def componentScreenY(component: Component): Option[Int] =
    try Some(component.getLocationOnScreen.y)
    catch case NonFatal(_) => None

  private def clampedTreeDetailsDividerLocation(split: JSplitPane, desired: Int): Int =
    val height = split.getHeight
    if height <= 0 then desired
    else if height <= treeSplitMinimumTreeHeight + treeSplitMinimumDetailsHeight then math.max(1, height / 2)
    else desired.max(treeSplitMinimumTreeHeight).min(height - treeSplitMinimumDetailsHeight)

  private def scheduleTreeDetailsDividerLocationSave(location: Int): Unit =
    if preferences().treeDetailsDividerLocation.contains(location) then return
    persistPreferences(_.copy(treeDetailsDividerLocation = Some(location)))

  private def restoreEntryDetailsDividerLocation(split: JSplitPane): Unit =
    UiSplitPaneSupport.restoreDividerWhenReady(
      split,
      preferences().entryDetailsDividerLocation.getOrElse(detailsSplitDefaultDividerLocation),
      applyDividerLocation = setDividerLocationWithoutSaving,
      afterRestored = () =>
        installEntryDetailsDividerPersistence(split)
        alignRestoredEntryDetailsDivider()
    )

  private def alignRestoredEntryDetailsDivider(): Unit =
    if preferences().treeDetailsDividerLocation.nonEmpty then synchronizePeerDetailDividersFromTree()
    else alignTreeDetailsDividerWithEntryDetails()

  private def installEntryDetailsDividerPersistence(split: JSplitPane): Unit =
    split.addPropertyChangeListener(JSplitPane.DIVIDER_LOCATION_PROPERTY, _ =>
      val location = split.getDividerLocation
      val resized = detailSplitResizeTracker.resizedSinceLastCheck(split)
      if location > 0 && !isProgrammaticDetailDividerChange(split) then
        if !resized then persistPreferences(_.copy(entryDetailsDividerLocation = Some(location)))
        alignTreeDetailsDividerWithEntryDetails()
    )

object MainWindowDetailDividers:
  val MinimumTreeHeight = 180
  val MinimumDetailsHeight = 160

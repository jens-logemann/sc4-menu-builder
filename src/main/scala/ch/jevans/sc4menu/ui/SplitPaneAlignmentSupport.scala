package ch.jevans.sc4menu.ui

import java.awt.event.{ComponentAdapter, ComponentEvent, HierarchyEvent}
import javax.swing.{JSplitPane, SwingUtilities}

object SplitPaneAlignmentSupport:
  def install(
      split: JSplitPane,
      alignment: JSplitPane => Option[Int],
      defaultLocation: Int,
      minimumLeadingSize: Int,
      minimumTrailingSize: Int,
      applyDividerLocation: (JSplitPane, Int) => Unit = defaultApplyDividerLocation
  ): Unit =
    split.addComponentListener(new ComponentAdapter:
      override def componentShown(event: ComponentEvent): Unit =
        realign(split, alignment, defaultLocation, minimumLeadingSize, minimumTrailingSize, applyDividerLocation)

      override def componentResized(event: ComponentEvent): Unit =
        realign(split, alignment, defaultLocation, minimumLeadingSize, minimumTrailingSize, applyDividerLocation)
    )
    split.addHierarchyListener(event =>
      if (event.getChangeFlags & HierarchyEvent.SHOWING_CHANGED) != 0 then
        realign(split, alignment, defaultLocation, minimumLeadingSize, minimumTrailingSize, applyDividerLocation)
    )
    realign(split, alignment, defaultLocation, minimumLeadingSize, minimumTrailingSize, applyDividerLocation)

  def realign(
      split: JSplitPane,
      alignment: JSplitPane => Option[Int],
      defaultLocation: Int,
      minimumLeadingSize: Int,
      minimumTrailingSize: Int,
      applyDividerLocation: (JSplitPane, Int) => Unit = defaultApplyDividerLocation
  ): Unit =
    SwingUtilities.invokeLater(new Runnable:
      override def run(): Unit =
        align(split, alignment, defaultLocation, minimumLeadingSize, minimumTrailingSize, applyDividerLocation)
    )

  private def align(
      split: JSplitPane,
      alignment: JSplitPane => Option[Int],
      defaultLocation: Int,
      minimumLeadingSize: Int,
      minimumTrailingSize: Int,
      applyDividerLocation: (JSplitPane, Int) => Unit
  ): Unit =
    if !split.isShowing then return
    if split.getHeight <= 0 then return
    val desired = alignment(split).getOrElse(defaultLocation)
    val location = clampedLocation(split.getHeight, desired, minimumLeadingSize, minimumTrailingSize)
    if split.getDividerLocation != location then applyDividerLocation(split, location)

  private[sc4menu] def clampedLocation(
      height: Int,
      desired: Int,
      minimumLeadingSize: Int,
      minimumTrailingSize: Int
  ): Int =
    if height <= 0 then desired
    else if height <= minimumLeadingSize + minimumTrailingSize then math.max(1, height / 2)
    else desired.max(minimumLeadingSize).min(height - minimumTrailingSize)

  private def defaultApplyDividerLocation(split: JSplitPane, location: Int): Unit =
    split.setDividerLocation(location)

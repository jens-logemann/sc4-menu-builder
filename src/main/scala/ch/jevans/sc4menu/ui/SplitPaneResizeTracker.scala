package ch.jevans.sc4menu.ui

import java.awt.Dimension
import javax.swing.JSplitPane

final class SplitPaneResizeTracker:
  private var sizes = Map.empty[JSplitPane, Dimension]

  def remember(split: JSplitPane): Unit =
    sizes = sizes.updated(split, copySize(split))

  def resizedSinceLastCheck(split: JSplitPane): Boolean =
    val current = copySize(split)
    val resized =
      sizes.get(split).exists(previous => previous.width != current.width || previous.height != current.height)
    sizes = sizes.updated(split, current)
    resized

  private def copySize(split: JSplitPane): Dimension =
    val size = split.getSize
    Dimension(size.width, size.height)

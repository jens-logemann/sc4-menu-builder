package ch.jevans.sc4menu.ui

import java.awt.{AWTEvent, Component, Point, Toolkit}
import java.awt.event.{AWTEventListener, ComponentAdapter, ComponentEvent, HierarchyEvent, MouseEvent}
import javax.swing.{JSplitPane, SwingUtilities}

object UiSplitPaneSupport:
  val VisualDividerSize = 1
  val DetailDividerHitSlop = 5
  private val ThinDividerDragSupportKey = "sc4MenuBuilder.thinDividerDragSupport"

  private def defaultApplyDividerLocation(split: JSplitPane, location: Int): Unit =
    split.setDividerLocation(location)

  def installStableHorizontalDivider(
      split: JSplitPane,
      minimumLeadingWidth: Int,
      minimumTrailingWidth: Int,
      defaultDividerLocation: Int
  ): Unit =
    split.setDividerSize(VisualDividerSize)
    split.setResizeWeight(0.0)
    split.setDividerLocation(defaultDividerLocation)
    split.addComponentListener(new ComponentAdapter:
      override def componentResized(event: ComponentEvent): Unit =
        clampHorizontalDivider(split, minimumLeadingWidth, minimumTrailingWidth)
    )
    SwingUtilities.invokeLater(() =>
      clampHorizontalDivider(split, minimumLeadingWidth, minimumTrailingWidth)
    )

  def installThinDetailDivider(split: JSplitPane): Unit =
    split.setDividerSize(VisualDividerSize)
    split.setContinuousLayout(true)
    if split.getClientProperty(ThinDividerDragSupportKey) == null then
      val support = ThinDividerDragSupport(split, DetailDividerHitSlop)
      split.putClientProperty(ThinDividerDragSupportKey, support)
      support.install()

  def restoreDividerWhenReady(
      split: JSplitPane,
      desiredLocation: Int,
      applyDividerLocation: (JSplitPane, Int) => Unit = defaultApplyDividerLocation,
      afterRestored: () => Unit = () => ()
  ): Unit =
    var restored = false
    lazy val componentListener: ComponentAdapter = new ComponentAdapter:
      override def componentShown(event: ComponentEvent): Unit =
        tryRestore()

      override def componentResized(event: ComponentEvent): Unit =
        tryRestore()
    lazy val hierarchyListener: java.awt.event.HierarchyListener = event =>
      if (event.getChangeFlags & HierarchyEvent.SHOWING_CHANGED) != 0 then tryRestore()

    def tryRestore(): Unit =
      if restored then return
      if !hasRealSize(split) then return
      restored = true
      split.removeComponentListener(componentListener)
      split.removeHierarchyListener(hierarchyListener)
      applyDividerLocation(split, clampedDividerLocation(split, desiredLocation))
      afterRestored()

    split.addComponentListener(componentListener)
    split.addHierarchyListener(hierarchyListener)
    SwingUtilities.invokeLater(() => tryRestore())

  def clampHorizontalDivider(split: JSplitPane, minimumLeadingWidth: Int, minimumTrailingWidth: Int): Unit =
    val width = split.getWidth
    if width <= 0 then return
    val maximumLeadingWidth = width - minimumTrailingWidth
    if maximumLeadingWidth < minimumLeadingWidth then return

    val current = split.getDividerLocation
    val clamped = current.max(minimumLeadingWidth).min(maximumLeadingWidth)
    if clamped != current then split.setDividerLocation(clamped)

  private[ui] def isNearDivider(split: JSplitPane, point: Point, hitSlop: Int): Boolean =
    val location = split.getDividerLocation
    if location < 0 then false
    else
      val axis = if split.getOrientation == JSplitPane.VERTICAL_SPLIT then point.y else point.x
      axis >= location - hitSlop && axis <= location + split.getDividerSize + hitSlop

  private[ui] def clampedDividerLocation(split: JSplitPane, desiredLocation: Int): Int =
    val insets = split.getInsets
    val leading = Option(split.getLeftComponent)
    val trailing = Option(split.getRightComponent)
    if split.getOrientation == JSplitPane.VERTICAL_SPLIT then
      val minimum = leading.filter(_.isVisible).map(_.getMinimumSize.height).getOrElse(0) + insets.top
      val maximum =
        split.getHeight -
          split.getDividerSize -
          insets.bottom -
          trailing.filter(_.isVisible).map(_.getMinimumSize.height).getOrElse(0)
      desiredLocation.max(minimum).min(maximum.max(minimum))
    else
      val minimum = leading.filter(_.isVisible).map(_.getMinimumSize.width).getOrElse(0) + insets.left
      val maximum =
        split.getWidth -
          split.getDividerSize -
          insets.right -
          trailing.filter(_.isVisible).map(_.getMinimumSize.width).getOrElse(0)
      desiredLocation.max(minimum).min(maximum.max(minimum))

  private[ui] def hasRealSize(split: JSplitPane): Boolean =
    if split.getOrientation == JSplitPane.VERTICAL_SPLIT then split.getHeight > 0
    else split.getWidth > 0

  private final class ThinDividerDragSupport(split: JSplitPane, hitSlop: Int) extends AWTEventListener:
    private var dragging = false
    private var dragOffset = 0
    private var installed = false

    def install(): Unit =
      if installed then return
      installed = true
      Toolkit.getDefaultToolkit.addAWTEventListener(
        this,
        AWTEvent.MOUSE_EVENT_MASK | AWTEvent.MOUSE_MOTION_EVENT_MASK
      )
      split.addHierarchyListener(event =>
        if (event.getChangeFlags & HierarchyEvent.DISPLAYABILITY_CHANGED) != 0 && !split.isDisplayable then uninstall()
      )

    private def uninstall(): Unit =
      if !installed then return
      installed = false
      Toolkit.getDefaultToolkit.removeAWTEventListener(this)
      split.putClientProperty(ThinDividerDragSupportKey, null)

    override def eventDispatched(event: AWTEvent): Unit =
      event match
        case mouse: MouseEvent if isRelevant(mouse) =>
          mouse.getID match
            case MouseEvent.MOUSE_PRESSED  => beginDrag(mouse)
            case MouseEvent.MOUSE_DRAGGED  => continueDrag(mouse)
            case MouseEvent.MOUSE_RELEASED => finishDrag(mouse)
            case _                         =>
        case _ =>

    private def isRelevant(event: MouseEvent): Boolean =
      event.getSource match
        case component: Component =>
          split.isEnabled &&
            split.isShowing &&
            (component == split || SwingUtilities.isDescendingFrom(component, split))
        case _ => false

    private def beginDrag(event: MouseEvent): Unit =
      if dragging || !SwingUtilities.isLeftMouseButton(event) || event.isPopupTrigger then return
      val point = pointInSplit(event)
      if !UiSplitPaneSupport.isNearDivider(split, point, hitSlop) then return
      dragging = true
      dragOffset = axis(point) - split.getDividerLocation
      event.consume()

    private def continueDrag(event: MouseEvent): Unit =
      if !dragging then return
      val point = pointInSplit(event)
      split.setDividerLocation(UiSplitPaneSupport.clampedDividerLocation(split, axis(point) - dragOffset))
      event.consume()

    private def finishDrag(event: MouseEvent): Unit =
      if !dragging then return
      continueDrag(event)
      dragging = false
      event.consume()

    private def pointInSplit(event: MouseEvent): Point =
      event.getSource match
        case component: Component => SwingUtilities.convertPoint(component, event.getPoint, split)
        case _                    => event.getPoint

    private def axis(point: Point): Int =
      if split.getOrientation == JSplitPane.VERTICAL_SPLIT then point.y else point.x

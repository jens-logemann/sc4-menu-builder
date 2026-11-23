package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.{UiPreferences, UiWindowBounds, UiWindowPreferences}
import java.awt.{Component, Frame, GraphicsEnvironment, Rectangle}
import java.awt.event.{ComponentAdapter, ComponentEvent}
import javax.swing.JFrame

private[ui] object WindowPreferencesController:
  trait FrameView:
    def component: Component
    def extendedState: Int
    def setExtendedState(state: Int): Unit
    def center(): Unit
    def installStateListener(changed: () => Unit): Unit

  def frameView(frame: JFrame): FrameView = new FrameView:
    def component: Component = frame
    def extendedState: Int = frame.getExtendedState
    def setExtendedState(state: Int): Unit = frame.setExtendedState(state)
    def center(): Unit = frame.setLocationRelativeTo(null)
    def installStateListener(changed: () => Unit): Unit = frame.addWindowStateListener(_ => changed())

  def screenBounds(): Vector[Rectangle] =
    if GraphicsEnvironment.isHeadless then Vector.empty
    else GraphicsEnvironment.getLocalGraphicsEnvironment.getScreenDevices.toVector.map(_.getDefaultConfiguration.getBounds)

/** Window geometry and preference-write suppression; config persistence retains its existing owner. */
private[ui] final class WindowPreferencesController(view: WindowPreferencesController.FrameView,
    preferences: () => UiPreferences, update: (UiPreferences => UiPreferences) => Unit,
    screens: () => Vector[Rectangle] = WindowPreferencesController.screenBounds):
  private var restorationDepth = 0
  def isRestoring: Boolean = restorationDepth > 0

  def withRestoration[A](body: => A): A =
    restorationDepth += 1
    try body
    finally restorationDepth -= 1

  def persist(transform: UiPreferences => UiPreferences): Unit =
    if !isRestoring then update(transform)

  def restoreWindow(): Unit = withRestoration {
    preferences().window.bounds.filter(isUsable) match
      case Some(bounds) =>
        val minimum = view.component.getMinimumSize
        view.component.setBounds(bounds.x, bounds.y, bounds.width.max(minimum.width), bounds.height.max(minimum.height))
      case None =>
        view.component.setSize(1280, 760)
        view.center()
    if preferences().window.maximized then view.setExtendedState(view.extendedState | Frame.MAXIMIZED_BOTH)
  }

  def installListeners(): Unit =
    view.component.addComponentListener(new ComponentAdapter:
      override def componentMoved(event: ComponentEvent): Unit = persistWindow()
      override def componentResized(event: ComponentEvent): Unit = persistWindow())
    view.installStateListener(() => persistWindow())

  def persistWindow(): Unit =
    if isRestoring then return
    val maximized = (view.extendedState & Frame.MAXIMIZED_BOTH) == Frame.MAXIMIZED_BOTH
    val bounds =
      if maximized then preferences().window.bounds
      else
        val current = view.component.getBounds
        Some(UiWindowBounds(current.x, current.y, current.width, current.height))
    persist(_.copy(window = UiWindowPreferences(bounds, maximized)))

  private def isUsable(bounds: UiWindowBounds): Boolean =
    val minimum = view.component.getMinimumSize
    val rectangle = Rectangle(bounds.x, bounds.y, bounds.width, bounds.height)
    bounds.width >= minimum.width && bounds.height >= minimum.height &&
      (screens().isEmpty || screens().exists(_.intersects(rectangle)))

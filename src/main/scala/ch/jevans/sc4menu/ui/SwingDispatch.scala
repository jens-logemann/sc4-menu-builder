package ch.jevans.sc4menu.ui

import java.util.concurrent.atomic.AtomicReference
import javax.swing.SwingUtilities
import scala.util.control.NonFatal

object SwingDispatch:
  def onEdtAndWait[A](body: => A): A =
    if SwingUtilities.isEventDispatchThread then body
    else
      val result = AtomicReference[Either[Throwable, A]]()
      SwingUtilities.invokeAndWait(() =>
        try result.set(Right(body))
        catch case NonFatal(error) => result.set(Left(error))
      )
      result.get() match
        case Right(value) => value
        case Left(error) => throw error

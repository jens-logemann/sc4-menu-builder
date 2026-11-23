package ch.jevans.sc4menu.ui

import java.awt.{Desktop, GraphicsEnvironment}
import java.util.logging.Logger
import javax.swing.SwingUtilities
import scala.util.control.NonFatal

object MacOsIntegration:
  def install(showAbout: () => Unit, showPreferences: () => Unit, logger: Logger): Unit =
    if isSupported then
      try
        val desktop = Desktop.getDesktop
        installAboutHandler(desktop, showAbout)
        installPreferencesHandler(desktop, showPreferences)
      catch
        case NonFatal(error) =>
          logger.fine(s"Could not install macOS application menu handlers: ${error.getMessage}")

  private def isSupported: Boolean =
    !GraphicsEnvironment.isHeadless && Desktop.isDesktopSupported

  private def installAboutHandler(desktop: Desktop, showAbout: () => Unit): Unit =
    if desktop.isSupported(Desktop.Action.APP_ABOUT) then
      desktop.setAboutHandler(_ => SwingUtilities.invokeLater(() => showAbout()))

  private def installPreferencesHandler(desktop: Desktop, showPreferences: () => Unit): Unit =
    if desktop.isSupported(Desktop.Action.APP_PREFERENCES) then
      desktop.setPreferencesHandler(_ => SwingUtilities.invokeLater(() => showPreferences()))
end MacOsIntegration

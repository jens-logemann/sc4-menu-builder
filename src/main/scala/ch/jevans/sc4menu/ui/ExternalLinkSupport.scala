package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n

import java.awt.{Component, Desktop}
import java.net.URI
import javax.swing.{JEditorPane, JOptionPane}
import javax.swing.event.HyperlinkEvent
import scala.util.control.NonFatal

object ExternalLinkSupport:
  def install(editor: JEditorPane, owner: Component): Unit =
    editor.addHyperlinkListener(event =>
      if event.getEventType == HyperlinkEvent.EventType.ACTIVATED then
        hyperlinkUri(event).foreach(open(owner, _))
    )

  def open(owner: Component, uri: URI): Unit =
    try
      if Desktop.isDesktopSupported && Desktop.getDesktop.isSupported(Desktop.Action.BROWSE) then
        Desktop.getDesktop.browse(uri)
      else
        JOptionPane.showMessageDialog(owner, uri.toString, I18n.text("about.openLink.title"), JOptionPane.INFORMATION_MESSAGE)
    catch
      case NonFatal(exception) =>
        JOptionPane.showMessageDialog(owner, I18n.text("about.openLink.error", exception.getMessage), I18n.text("about.openLink.title"), JOptionPane.WARNING_MESSAGE)

  private def hyperlinkUri(event: HyperlinkEvent): Option[URI] =
    Option(event.getURL)
      .map(_.toURI)
      .orElse {
        try Option(event.getDescription).map(URI.create)
        catch case _: IllegalArgumentException => None
      }
end ExternalLinkSupport

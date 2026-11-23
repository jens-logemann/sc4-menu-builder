package ch.jevans.sc4menu.ui

import java.awt.{Component, Graphics}
import javax.swing.Icon

final case class EmptyIcon(width: Int, height: Int) extends Icon:
  override def getIconWidth: Int = width
  override def getIconHeight: Int = height
  override def paintIcon(component: Component, graphics: Graphics, x: Int, y: Int): Unit = ()

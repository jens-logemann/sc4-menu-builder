package ch.jevans.sc4menu.ui

import java.awt.{Color, Dimension, Graphics, Graphics2D, RadialGradientPaint, RenderingHints}
import java.awt.font.TextLayout
import java.awt.geom.AffineTransform
import javax.swing.{JLabel, SwingConstants, Timer, UIManager}

final class PulsingLabel(initialText: String) extends JLabel(initialText):
  private val idleColor = Option(UIManager.getColor("Label.foreground")).getOrElse(Color(0xf1edf7))
  private val baseColor = Color(0xd4c0ec)
  private val accent = Color(0xc69dff)
  private var busy = false
  private var tick = 0
  private var maximumPreferredWidth: Option[Int] = None
  private val cycleTicks = 112
  private val timer = Timer(
    18,
    _ =>
      tick = (tick + 1) % cycleTicks
      repaint()
  )

  def setBusy(value: Boolean): Unit =
    if busy != value then
      busy = value
      tick = 0
      if busy then timer.start()
      else
        timer.stop()
        setForeground(idleColor)
      repaint()

  def isBusy: Boolean =
    busy

  def setMaximumPreferredWidth(width: Int): Unit =
    maximumPreferredWidth = Some(width.max(1))
    revalidate()

  override def getPreferredSize: Dimension =
    val size = super.getPreferredSize
    maximumPreferredWidth match
      case Some(width) => Dimension(size.width.min(width), size.height)
      case None        => size

  override def getMinimumSize: Dimension =
    val size = super.getMinimumSize
    Dimension(0, size.height)

  override def paintComponent(graphics: Graphics): Unit =
    if !busy then super.paintComponent(graphics)
    else
      val g = graphics.create().asInstanceOf[Graphics2D]
      try
        g.setRenderingHint(RenderingHints.KEY_TEXT_ANTIALIASING, RenderingHints.VALUE_TEXT_ANTIALIAS_ON)
        val fm = g.getFontMetrics(getFont)
        val text = Option(getText).getOrElse("")
        val textWidth = math.max(1, fm.stringWidth(text))
        val x = textStartX(fm, textWidth)
        val y = (getHeight - fm.getHeight) / 2 + fm.getAscent
        g.setFont(getFont)
        g.setColor(baseColor)
        g.drawString(text, x, y)

        if text.nonEmpty then
          val layout = TextLayout(text, getFont, g.getFontRenderContext)
          val outline = layout.getOutline(AffineTransform.getTranslateInstance(x.toDouble, y.toDouble))
          val bounds = outline.getBounds2D
          val centerX = bounds.getCenterX
          val centerY = bounds.getCenterY
          val radius =
            math.max(
              1.0,
              math.hypot(bounds.getWidth / 2.0, bounds.getHeight / 2.0) * 1.18
            ).toFloat
          val oldClip = g.getClip
          g.clip(outline)
          try
            val phase = tick.toDouble / cycleTicks.toDouble
            paintPurpleWave(g, centerX.toFloat, centerY.toFloat, radius, phase, 1.0)
            if phase > 0.82 then
              paintPurpleWave(g, centerX.toFloat, centerY.toFloat, radius, phase - 1.0, (phase - 0.82) / 0.18)
          finally g.setClip(oldClip)
      finally g.dispose()

  private def paintPurpleWave(g: Graphics2D, centerX: Float, centerY: Float, radius: Float, center: Double, opacity: Double): Unit =
    val halfWidth = 0.24
    if center + halfWidth <= 0.0 || center - halfWidth >= 1.0 then return
    val transparent = withAlpha(accent, 0)
    val visible = withAlpha(accent, (245.0 * opacity).round.toInt.max(0).min(245))
    val start = (center - halfWidth).max(0.0)
    val peak = center.max(0.0).min(1.0)
    val end = (center + halfWidth).min(1.0)
    val stops =
      Vector(
        0.0 -> transparent,
        start -> transparent,
        peak -> visible,
        end -> transparent,
        1.0 -> transparent
      ).foldLeft(Vector.empty[(Double, Color)]) { (acc, stop) =>
        if acc.lastOption.exists { case (last, _) => math.abs(last - stop._1) < 0.0001 } then acc.updated(acc.size - 1, stop)
        else acc :+ stop
      }
    if stops.size >= 2 then
      g.setPaint(
        RadialGradientPaint(
          centerX,
          centerY,
          radius,
          stops.map(_._1.toFloat).toArray,
          stops.map(_._2).toArray
        )
      )
      g.fillRect(0, 0, getWidth, getHeight)

  private def withAlpha(color: Color, alpha: Int): Color =
    Color(color.getRed, color.getGreen, color.getBlue, alpha)

  private def textStartX(fm: java.awt.FontMetrics, textWidth: Int): Int =
    val insets = getInsets
    val available = math.max(1, getWidth - insets.left - insets.right)
    getHorizontalAlignment match
      case SwingConstants.CENTER => insets.left + ((available - textWidth) / 2).max(0)
      case SwingConstants.RIGHT | SwingConstants.TRAILING => getWidth - insets.right - textWidth
      case _ => insets.left

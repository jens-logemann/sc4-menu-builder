package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n

import java.awt.event.{KeyAdapter, KeyEvent, MouseAdapter, MouseEvent}
import java.awt.{BasicStroke, Color, Cursor, Dimension, Font, Graphics, Graphics2D, RenderingHints, Shape}
import java.awt.geom.{Area, Rectangle2D, RoundRectangle2D}
import javax.accessibility.AccessibleContext
import javax.swing.{JComponent, ToolTipManager, UIManager}

enum EntryScope:
  case ThisMenu, AllEntries

  def filterBySelectedMenu: Boolean =
    this == EntryScope.ThisMenu

object EntryScope:
  def fromFilterBySelectedMenu(value: Boolean): EntryScope =
    if value then EntryScope.ThisMenu else EntryScope.AllEntries

final class EntryScopeSwitch(initialScope: EntryScope, onScopeChanged: EntryScope => Unit) extends JComponent:
  private val PreferredHeight = 28
  private val MinimumWidth = 136
  private val MaximumWidth = 230
  private val HorizontalPadding = 24
  private val TabGap = 2
  private val Arc = 10
  private var selectedScope = initialScope
  private var hoverScope: Option[EntryScope] = None
  private var disabledReason: Option[String] = None

  setOpaque(false)
  setFocusable(true)
  setCursor(Cursor.getPredefinedCursor(Cursor.HAND_CURSOR))
  ToolTipManager.sharedInstance().registerComponent(this)

  private val mouseHandler = new MouseAdapter:
    override def mouseMoved(event: MouseEvent): Unit =
      val next = scopeAt(event.getX)
      if hoverScope != next then
        hoverScope = next
        repaint()

    override def mouseExited(event: MouseEvent): Unit =
      if hoverScope.nonEmpty then
        hoverScope = None
        repaint()

    override def mousePressed(event: MouseEvent): Unit =
      requestFocusInWindow()

    override def mouseClicked(event: MouseEvent): Unit =
      if isEnabled then scopeAt(event.getX).foreach(chooseScope)

  addMouseListener(mouseHandler)
  addMouseMotionListener(mouseHandler)
  addKeyListener(new KeyAdapter:
    override def keyPressed(event: KeyEvent): Unit =
      if !isEnabled then return
      event.getKeyCode match
        case KeyEvent.VK_LEFT  => chooseScope(EntryScope.ThisMenu)
        case KeyEvent.VK_RIGHT => chooseScope(EntryScope.AllEntries)
        case KeyEvent.VK_SPACE | KeyEvent.VK_ENTER => chooseScope(otherScope(selectedScope))
        case _ => ()
  )

  refreshTexts()

  def setScope(scope: EntryScope): Unit =
    if selectedScope != scope then
      selectedScope = scope
      repaint()

  def setScopeEnabled(enabled: Boolean, disabledReason: Option[String]): Unit =
    this.disabledReason = disabledReason
    setEnabled(enabled)
    setCursor(Cursor.getPredefinedCursor(if enabled then Cursor.HAND_CURSOR else Cursor.DEFAULT_CURSOR))
    repaint()

  def refreshTexts(): Unit =
    UiDialogSupport.setAccessible(
      this,
      s"${I18n.text("entries.scope.thisMenu")} / ${I18n.text("entries.scope.allEntries")}",
      HtmlTooltips.plainText(scopeTooltip(selectedScope))
    )
    repaint()

  override def getAccessibleContext: AccessibleContext =
    if accessibleContext == null then accessibleContext = new AccessibleJComponent {}
    accessibleContext

  override def getPreferredSize: Dimension =
    preferredSizeFromText()

  override def getMinimumSize: Dimension =
    Dimension(MinimumWidth, PreferredHeight)

  override def getMaximumSize: Dimension =
    val preferred = getPreferredSize
    Dimension(preferred.width, PreferredHeight)

  override def getToolTipText(event: MouseEvent): String =
    scopeAt(event.getX).map(scopeTooltip).orNull

  override def paintComponent(graphics: Graphics): Unit =
    super.paintComponent(graphics)
    val g = graphics.create().asInstanceOf[Graphics2D]
    try
      g.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON)
      paintBackground(g)
      paintSegment(g, EntryScope.ThisMenu)
      paintSegment(g, EntryScope.AllEntries)
      paintBottomRule(g)
      paintText(g, EntryScope.ThisMenu)
      paintText(g, EntryScope.AllEntries)
    finally g.dispose()

  private def paintBackground(g: Graphics2D): Unit =
    g.setColor(color("Panel.background", Color(0x111015)))
    g.fillRect(0, 0, getWidth, getHeight)

  private def paintSegment(g: Graphics2D, scope: EntryScope): Unit =
    val bounds = segmentBounds(scope)
    val tab = tabShape(bounds)
    val fill =
      if selectedScope == scope then color("TabbedPane.selectedBackground", Color(0x211d2b))
      else if hoverScope.contains(scope) && isEnabled then Color(0x1b1722)
      else color("Panel.background", Color(0x111015))
    g.setColor(if isEnabled then fill else Color(0x1b1920))
    g.fill(tab)
    if selectedScope == scope then
      g.setStroke(BasicStroke(1.0f))
      g.setColor(Color(0x484050))
      g.draw(tab)
      g.setStroke(BasicStroke(2.0f))
      g.setColor(color("Component.focusColor", Color(0x5f85c8)))
      g.drawLine(bounds.x.toInt + 2, bounds.y.toInt + 1, (bounds.x + bounds.width).toInt - 3, bounds.y.toInt + 1)

  private def paintBottomRule(g: Graphics2D): Unit =
    g.setStroke(BasicStroke(1.0f))
    g.setColor(Color(0x302b36))
    g.drawLine(0, getHeight - 1, getWidth, getHeight - 1)

  private def paintText(g: Graphics2D, scope: EntryScope): Unit =
    val label =
      scope match
        case EntryScope.ThisMenu   => I18n.text("entries.scope.thisMenu")
        case EntryScope.AllEntries => I18n.text("entries.scope.allEntries")
    val metrics = g.getFontMetrics
    val bounds = segmentBounds(scope).getBounds
    val visibleLabel = clippedText(label, metrics, bounds.width - 16)
    val x = bounds.x + ((bounds.width - metrics.stringWidth(visibleLabel)) / 2).max(4)
    val y = bounds.y + (bounds.height - metrics.getHeight) / 2 + metrics.getAscent
    val foreground =
      if !isEnabled then color("Label.disabledForeground", Color(0x77727f))
      else if selectedScope == scope then color("TabbedPane.selectedForeground", Color(0xae7cf4))
      else color("Label.disabledForeground", Color(0xa9a2b0))
    g.setColor(foreground)
    g.drawString(visibleLabel, x, y)

  private def segmentBounds(scope: EntryScope): Rectangle2D.Double =
    val half = (getWidth - TabGap) / 2.0
    scope match
      case EntryScope.ThisMenu =>
        Rectangle2D.Double(0.5, 0.5, half, getHeight - 1.0)
      case EntryScope.AllEntries =>
        Rectangle2D.Double(half + TabGap + 0.5, 0.5, getWidth - half - TabGap - 1.0, getHeight - 1.0)

  private def tabShape(bounds: Rectangle2D.Double): Shape =
    val rounded = RoundRectangle2D.Double(bounds.x, bounds.y, bounds.width, bounds.height + Arc, Arc, Arc)
    val area = Area(rounded)
    area.add(Area(Rectangle2D.Double(bounds.x, bounds.y + Arc / 2.0, bounds.width, bounds.height - Arc / 2.0 + 1.0)))
    area

  private def scopeAt(x: Int): Option[EntryScope] =
    Option.when(x >= 0 && x < getWidth) {
      if x < getWidth / 2 then EntryScope.ThisMenu else EntryScope.AllEntries
    }

  private def chooseScope(scope: EntryScope): Unit =
    if selectedScope != scope then onScopeChanged(scope)

  private def scopeTooltip(scope: EntryScope): String =
    val (title, text) =
      scope match
        case EntryScope.ThisMenu =>
          I18n.text("entries.scope.thisMenu") -> I18n.text("entries.scope.thisMenu.tooltip")
        case EntryScope.AllEntries =>
          I18n.text("entries.scope.allEntries") -> I18n.text("entries.scope.allEntries.tooltip")
    HtmlTooltips.rich(
      title = title,
      paragraphs = Vector(text),
      notes = disabledReason.toVector
    )

  private def otherScope(scope: EntryScope): EntryScope =
    scope match
      case EntryScope.ThisMenu   => EntryScope.AllEntries
      case EntryScope.AllEntries => EntryScope.ThisMenu

  private def color(key: String, fallback: Color): Color =
    Option(UIManager.getColor(key)).getOrElse(fallback)

  private def preferredSizeFromText(): Dimension =
    val metrics = getFontMetrics(componentFont)
    val width =
      Vector(I18n.text("entries.scope.thisMenu"), I18n.text("entries.scope.allEntries"))
        .map(label => metrics.stringWidth(label) + HorizontalPadding)
        .sum + TabGap
    Dimension(width.max(MinimumWidth).min(MaximumWidth), PreferredHeight)

  private def componentFont: Font =
    Option(getFont).orElse(Option(UIManager.getFont("Label.font"))).getOrElse(Font(Font.SANS_SERIF, Font.PLAIN, 13))

  private def clippedText(label: String, metrics: java.awt.FontMetrics, maxWidth: Int): String =
    if metrics.stringWidth(label) <= maxWidth then label
    else
      val ellipsis = "..."
      var end = label.length
      while end > 0 && metrics.stringWidth(label.take(end) + ellipsis) > maxWidth do end -= 1
      if end <= 0 then ellipsis else label.take(end) + ellipsis

  private[sc4menu] def selectedScopeForTest: EntryScope =
    selectedScope

  private[sc4menu] def clickScopeForTest(scope: EntryScope): Unit =
    if isEnabled then chooseScope(scope)

  private[sc4menu] def tooltipForTest(scope: EntryScope): String =
    scopeTooltip(scope)

package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n

import java.awt.{BorderLayout, Dimension, Insets}
import java.awt.event.{MouseAdapter, MouseEvent}
import javax.swing.{BorderFactory, JButton, JLabel, JPopupMenu, SwingConstants, SwingUtilities, Timer, UIManager}

enum BackgroundActivityState:
  case Active
  case Recent

final case class BackgroundActivityEntry(
    key: String,
    message: String,
    state: BackgroundActivityState,
    sequence: Long
)

final case class BackgroundActivitySnapshot(
    active: Vector[BackgroundActivityEntry],
    recent: Vector[BackgroundActivityEntry]
):
  def hasContent: Boolean = active.nonEmpty || recent.nonEmpty

object BackgroundActivitySnapshot:
  val Empty: BackgroundActivitySnapshot = BackgroundActivitySnapshot(Vector.empty, Vector.empty)

final class BackgroundActivityModel(maxRecent: Int = 4):
  private var sequence = 0L
  private var active = Map.empty[String, BackgroundActivityEntry]
  private var recent = Vector.empty[BackgroundActivityEntry]

  def snapshot: BackgroundActivitySnapshot =
    BackgroundActivitySnapshot(
      active.values.toVector.sortBy(_.sequence),
      recent.sortBy(entry => -entry.sequence)
    )

  def update(key: String, message: String): BackgroundActivitySnapshot =
    val cleanMessage = message.trim
    if cleanMessage.isEmpty then clear(key)
    else
      sequence += 1
      active = active.updated(key, BackgroundActivityEntry(key, cleanMessage, BackgroundActivityState.Active, sequence))
      recent = recent.filterNot(_.key == key)
      snapshot

  def finish(key: String, message: Option[String]): BackgroundActivitySnapshot =
    val recentMessage = message.map(_.trim).filter(_.nonEmpty)
    active = active - key
    recentMessage.foreach { value =>
      sequence += 1
      recent =
        (BackgroundActivityEntry(key, value, BackgroundActivityState.Recent, sequence) +:
          recent.filterNot(_.key == key)).take(maxRecent)
    }
    snapshot

  def clear(key: String): BackgroundActivitySnapshot =
    active = active - key
    recent = recent.filterNot(_.key == key)
    snapshot

  def clearRecent(): BackgroundActivitySnapshot =
    recent = Vector.empty
    snapshot
end BackgroundActivityModel

final class BackgroundActivityIndicator(
    recentVisibleMillis: Int = 9000,
    model: BackgroundActivityModel = new BackgroundActivityModel(),
    onSnapshotChanged: BackgroundActivitySnapshot => Unit = _ => ()
) extends JButton:
  private val MaxSummaryMessageLength = 64
  private val summaryLabel = PulsingLabel("")
  private val hideRecentTimer = Timer(recentVisibleMillis, _ =>
    model.clearRecent()
    render()
  )

  hideRecentTimer.setRepeats(false)
  setLayout(BorderLayout())
  setFocusable(false)
  setMargin(Insets(0, 10, 0, 10))
  setVerticalAlignment(SwingConstants.CENTER)
  setVisible(false)
  setMinimumSize(Dimension(0, 22))
  putClientProperty("JButton.buttonType", "roundRect")
  summaryLabel.setHorizontalAlignment(SwingConstants.CENTER)
  summaryLabel.setBorder(BorderFactory.createEmptyBorder(0, 10, 0, 10))
  summaryLabel.setOpaque(false)
  summaryLabel.addMouseListener(new MouseAdapter:
    override def mouseClicked(event: MouseEvent): Unit =
      showDetailsPopup()
  )
  add(summaryLabel, BorderLayout.CENTER)
  addActionListener(_ => showDetailsPopup())

  def updateActivity(key: String, message: String): Unit =
    onEdt {
      hideRecentTimer.stop()
      model.update(key, message)
      render()
    }

  def finishActivity(key: String, message: Option[String]): Unit =
    onEdt {
      val snapshot = model.finish(key, message)
      if snapshot.active.isEmpty && snapshot.recent.nonEmpty then hideRecentTimer.restart()
      render(snapshot)
    }

  def clearActivity(key: String): Unit =
    onEdt {
      model.clear(key)
      if model.snapshot.active.isEmpty && model.snapshot.recent.nonEmpty then hideRecentTimer.restart()
      render()
    }

  def refreshTexts(): Unit =
    render()

  private def render(snapshot: BackgroundActivitySnapshot = model.snapshot): Unit =
    if snapshot.hasContent then
      val tooltip = detailsHtml(snapshot)
      setSummaryText(summaryText(snapshot), busy = snapshot.active.nonEmpty)
      setToolTipText(tooltip)
      UiDialogSupport.setAccessible(this, I18n.text("backgroundActivity.title"), HtmlTooltips.plainText(tooltip))
      setVisible(true)
    else
      setSummaryText("", busy = false)
      setToolTipText(null)
      UiDialogSupport.setAccessible(this, I18n.text("backgroundActivity.title"), I18n.text("backgroundActivity.idle"))
      setVisible(false)
    onSnapshotChanged(snapshot)
    revalidate()
    repaint()

  override def getText: String =
    if summaryLabel == null then super.getText else summaryLabel.getText

  override def setText(text: String): Unit =
    if summaryLabel == null then super.setText(text)
    else setSummaryText(Option(text).getOrElse(""), summaryLabel.isBusy)

  private def setSummaryText(text: String, busy: Boolean): Unit =
    super.setText("")
    summaryLabel.setText(text)
    summaryLabel.setBusy(busy)

  private[ui] def isSummaryBusy: Boolean =
    summaryLabel.isBusy

  private def summaryText(snapshot: BackgroundActivitySnapshot): String =
    snapshot.active match
      case Vector(single) => I18n.text("backgroundActivity.summary", compactSummary(single.message))
      case active if active.nonEmpty => I18n.text("backgroundActivity.summary.count", active.size)
      case _ =>
        snapshot.recent.headOption
          .map(entry => I18n.text("backgroundActivity.summary", compactSummary(entry.message)))
          .getOrElse(I18n.text("backgroundActivity.idle"))

  private def compactSummary(value: String): String =
    val normalized = value.replaceAll("\\s+", " ").trim
    if normalized.length <= MaxSummaryMessageLength then normalized
    else normalized.take(MaxSummaryMessageLength - 1).trim + "..."

  private def detailsHtml(snapshot: BackgroundActivitySnapshot): String =
    val facts =
      snapshot.active.map(entry => I18n.text("backgroundActivity.active") -> entry.message) ++
        snapshot.recent.map(entry => I18n.text("backgroundActivity.recent") -> entry.message)
    HtmlTooltips.rich(
      title = I18n.text("backgroundActivity.title"),
      paragraphs = Vector(I18n.text("backgroundActivity.tooltip")),
      facts = facts
    )

  private def showDetailsPopup(): Unit =
    val snapshot = model.snapshot
    if !snapshot.hasContent then return
    val popup = JPopupMenu()
    popup.setBorder(BorderFactory.createLineBorder(java.awt.Color(0x4f455f)))
    val content = JLabel(detailsHtml(snapshot))
    content.setBorder(BorderFactory.createEmptyBorder(10, 12, 10, 12))
    content.setOpaque(true)
    content.setBackground(UIManager.getColor("Panel.background"))
    popup.add(content)
    popup.show(this, 0, getHeight)

  private def onEdt(run: => Unit): Unit =
    if SwingUtilities.isEventDispatchThread then run
    else SwingUtilities.invokeLater(() => run)
end BackgroundActivityIndicator

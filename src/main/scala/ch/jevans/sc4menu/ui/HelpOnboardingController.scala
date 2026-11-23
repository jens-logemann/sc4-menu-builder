package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n

import java.awt.{BorderLayout, Dialog, Dimension, FlowLayout, Window}
import java.awt.event.{WindowAdapter, WindowEvent}
import javax.swing.*
import javax.swing.text.html.HTMLEditorKit

final class HelpOnboardingController(
    owner: Window,
    isDismissed: String => Boolean,
    dismissTopic: String => Unit,
    openHelp: String => Unit,
    isOwnerShowingOverride: Option[() => Boolean] = None,
    showTopicOverride: Option[HelpTopic => Unit] = None,
    showTopicsOverride: Option[Vector[HelpTopic] => Unit] = None
):
  private val isOwnerShowing = isOwnerShowingOverride.getOrElse(() => owner.isShowing)
  private val showTopics =
    showTopicsOverride
      .orElse(showTopicOverride.map(show => (topics: Vector[HelpTopic]) => topics.foreach(show)))
      .getOrElse(topics => new HelpOnboardingDialog(owner, topics, dismissTopic, openHelp).showDialog())
  private var claimedThisSession = Set.empty[String]
  private var queue = Vector.empty[Vector[HelpTopic]]
  private var showing = false
  private var nextScheduled = false
  private var lastShownTopicIds = Vector.empty[String]

  def showIfNeeded(topicId: String): Unit =
    enqueue(topicId)

  def showSequenceIfNeeded(topicIds: Vector[String]): Unit =
    val topics = topicIds.flatMap(topicForSequence)
    if topics.nonEmpty then
      topics.foreach(topic => claimedThisSession += topic.id)
      val topicSet = topics.map(_.id).toSet
      queue = topics +: queue.map(_.filterNot(topic => topicSet.contains(topic.id))).filter(_.nonEmpty)
      queue = dedupeQueue(queue)
      scheduleNext()

  def claimShown(topicIds: Iterable[String]): Unit =
    val topicSet = topicIds.toSet
    claimedThisSession ++= topicSet
    queue = queue.map(_.filterNot(topic => topicSet.contains(topic.id))).filter(_.nonEmpty)

  private def enqueue(topicId: String): Unit =
    if claimedThisSession.contains(topicId) || isDismissed(topicId) then return
    HelpTopics.byId(topicId).foreach { topic =>
      claimedThisSession += topicId
      queue = queue :+ Vector(topic)
      queue = dedupeQueue(queue)
      scheduleNext()
    }

  private def dedupeQueue(groups: Vector[Vector[HelpTopic]]): Vector[Vector[HelpTopic]] =
    groups.foldLeft(Vector.empty[Vector[HelpTopic]]) { (acc, group) =>
      val ids = group.map(_.id)
      if acc.exists(existing => existing.map(_.id) == ids) then acc else acc :+ group
    }

  private def topicForSequence(topicId: String): Option[HelpTopic] =
    queue.iterator.flatMap(_.iterator).find(_.id == topicId).orElse {
      Option.when(!claimedThisSession.contains(topicId) && !isDismissed(topicId))(HelpTopics.byId(topicId)).flatten
    }

  private def scheduleNext(): Unit =
    if nextScheduled then return
    nextScheduled = true
    SwingUtilities.invokeLater(() =>
      SwingUtilities.invokeLater(() =>
        nextScheduled = false
        showNext()
      )
    )

  private def showNext(): Unit =
    if showing || queue.isEmpty || !isOwnerShowing() then return
    val topics = queue.head
    val topicIds = topics.map(_.id)
    queue = queue.tail.filterNot(existing => existing.map(_.id) == topicIds)
    if topicIds == lastShownTopicIds then
      if queue.nonEmpty then scheduleNext()
      return
    lastShownTopicIds = topicIds
    showing = true
    try showTopics(topics)
    finally
      showing = false
      if queue.nonEmpty then scheduleNext()
end HelpOnboardingController

private final class HelpOnboardingDialog(
    owner: Window,
    topics: Vector[HelpTopic],
    dismissTopic: String => Unit,
    openHelp: String => Unit
) extends JDialog(owner, I18n.text("help.onboarding.title"), Dialog.ModalityType.APPLICATION_MODAL):
  private val minimumDialogSize = Dimension(560, 390)
  private val preferredDialogSize = Dimension(680, 440)
  private val maximumDialogSize = Dimension(820, 620)
  private val textPane = JEditorPane()
  private val doNotShowAgain = JCheckBox(I18n.text("help.onboarding.doNotShowAgain"))
  private val openHelpButton = JButton(I18n.text("help.onboarding.openHelp"))
  private val backButton = JButton(I18n.text("common.back"))
  private val nextButton = JButton()
  private var topicIndex = 0
  private val dismissedSelections = HelpOnboardingDismissalSelection(topics.map(_.id))

  setDefaultCloseOperation(WindowConstants.DO_NOTHING_ON_CLOSE)
  setContentPane(content())
  UiDialogSupport.bindEscape(this)(close())
  addWindowListener(new WindowAdapter:
    override def windowClosing(event: WindowEvent): Unit = close()
  )

  def showDialog(): Unit =
    UiDialogSupport.packWithinOwner(
      this,
      owner,
      minimumDialogSize,
      preferredDialogSize,
      maximumDialogSize,
      ownerWidthFraction = 0.78,
      ownerHeightFraction = 0.84
    )
    setLocationRelativeTo(owner)
    setVisible(true)

  private def content(): JComponent =
    textPane.setEditorKit(HTMLEditorKit())
    textPane.putClientProperty(JEditorPane.HONOR_DISPLAY_PROPERTIES, true)
    textPane.setEditable(false)
    textPane.setOpaque(true)
    textPane.setBorder(BorderFactory.createEmptyBorder())
    textPane.setBackground(UIManager.getColor("TextArea.background"))
    textPane.setForeground(UIManager.getColor("TextArea.foreground"))
    ExternalLinkSupport.install(textPane, this)

    doNotShowAgain.setOpaque(false)
    doNotShowAgain.setToolTipText(HtmlTooltips.simple(I18n.text("help.onboarding.doNotShowAgain"), I18n.text("help.onboarding.doNotShowAgain.tooltip")))
    openHelpButton.setToolTipText(HtmlTooltips.simple(I18n.text("help.onboarding.openHelp"), I18n.text("help.onboarding.openHelp.tooltip")))
    getRootPane.setDefaultButton(nextButton)

    openHelpButton.addActionListener(_ =>
      rememberCurrentSelection()
      rememberDismissals()
      dispose()
      openHelp(currentTopic.id)
    )
    backButton.addActionListener(_ =>
      rememberCurrentSelection()
      topicIndex = Math.max(0, topicIndex - 1)
      refreshTopic()
    )
    nextButton.addActionListener(_ =>
      rememberCurrentSelection()
      if isLastTopic then close()
      else
        topicIndex += 1
        refreshTopic()
    )

    val buttonRow = JPanel(FlowLayout(FlowLayout.RIGHT, 8, 0))
    buttonRow.setOpaque(false)
    buttonRow.add(openHelpButton)
    buttonRow.add(backButton)
    buttonRow.add(nextButton)

    val bottom = JPanel(BorderLayout(12, 0))
    bottom.setOpaque(false)
    bottom.add(doNotShowAgain, BorderLayout.WEST)
    bottom.add(buttonRow, BorderLayout.EAST)

    val panel = JPanel(BorderLayout(0, 12))
    panel.setBorder(BorderFactory.createEmptyBorder(16, 16, 14, 16))
    panel.setBackground(UIManager.getColor("Panel.background"))
    panel.add(AutoHideScrollPane(textPane), BorderLayout.CENTER)
    panel.add(bottom, BorderLayout.SOUTH)
    refreshTopic()
    panel

  private def close(): Unit =
    rememberCurrentSelection()
    rememberDismissals()
    dispose()

  private def currentTopic: HelpTopic =
    topics(topicIndex)

  private def isLastTopic: Boolean =
    topicIndex >= topics.size - 1

  private def refreshTopic(): Unit =
    val topic = currentTopic
    textPane.setText(HelpHtml.render(topic))
    textPane.setCaretPosition(0)
    doNotShowAgain.setSelected(dismissedSelections.isSelected(topic.id))
    backButton.setEnabled(topicIndex > 0)
    backButton.setVisible(topics.size > 1)
    nextButton.setText(if isLastTopic then I18n.text("common.close") else I18n.text("common.next"))
    nextButton.setToolTipText(if isLastTopic then HtmlTooltips.simple(I18n.text("common.close"), I18n.text("help.close.tooltip")) else null)

  private def rememberCurrentSelection(): Unit =
    dismissedSelections.remember(currentTopic.id, doNotShowAgain.isSelected)

  private def rememberDismissals(): Unit =
    dismissedSelections.selectedTopicIds.foreach(dismissTopic)
end HelpOnboardingDialog

private[ui] final class HelpOnboardingDismissalSelection(topicIds: Vector[String]):
  private val allTopicIds = topicIds.toSet
  private val sequenceWide = topicIds.size > 1
  private var selectedIds = Set.empty[String]

  def isSelected(topicId: String): Boolean =
    selectedIds.contains(topicId)

  def remember(topicId: String, selected: Boolean): Unit =
    if sequenceWide then
      selectedIds = if selected then allTopicIds else Set.empty
    else
      selectedIds =
        if selected then selectedIds + topicId
        else selectedIds - topicId

  def selectedTopicIds: Set[String] =
    selectedIds

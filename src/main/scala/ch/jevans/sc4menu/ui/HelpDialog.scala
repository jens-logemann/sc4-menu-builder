package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n

import java.awt.{BorderLayout, Component, Dialog, Dimension, Window}
import javax.swing.*
import javax.swing.event.ListSelectionEvent
import javax.swing.text.html.HTMLEditorKit

final class HelpDialog(owner: Window, initialTopicId: String)
    extends JDialog(owner, I18n.text("help.dialog.title"), Dialog.ModalityType.MODELESS):
  private val minimumDialogSize = Dimension(740, 500)
  private val preferredDialogSize = Dimension(860, 560)
  private val maximumDialogSize = Dimension(1080, 760)
  private val topicModel = DefaultListModel[HelpTopic]()
  HelpTopics.All.foreach(topicModel.addElement)

  private val topicList = JList(topicModel)
  private val contentPane = JEditorPane()
  private val closeButton = JButton(I18n.text("common.close"))

  setDefaultCloseOperation(WindowConstants.DISPOSE_ON_CLOSE)
  setContentPane(content())
  UiDialogSupport.bindEscape(this)(dispose())
  selectTopic(initialTopicId)

  def showDialog(): Unit =
    UiDialogSupport.packWithinOwner(this, owner, minimumDialogSize, preferredDialogSize, maximumDialogSize)
    setLocationRelativeTo(owner)
    setVisible(true)

  private def content(): JComponent =
    topicList.setSelectionMode(ListSelectionModel.SINGLE_SELECTION)
    topicList.setCellRenderer(TopicRenderer())
    topicList.setFixedCellHeight(32)
    topicList.setBackground(UIManager.getColor("List.background"))
    topicList.setForeground(UIManager.getColor("List.foreground"))
    topicList.addListSelectionListener((event: ListSelectionEvent) =>
      if !event.getValueIsAdjusting then selectedTopic.foreach(showTopic)
    )

    contentPane.setEditorKit(HTMLEditorKit())
    contentPane.putClientProperty(JEditorPane.HONOR_DISPLAY_PROPERTIES, true)
    contentPane.setEditable(false)
    contentPane.setOpaque(true)
    contentPane.setBorder(BorderFactory.createEmptyBorder())
    contentPane.setBackground(UIManager.getColor("TextArea.background"))
    contentPane.setForeground(UIManager.getColor("TextArea.foreground"))
    ExternalLinkSupport.install(contentPane, this)

    closeButton.addActionListener(_ => dispose())
    closeButton.setToolTipText(HtmlTooltips.simple(I18n.text("common.close"), I18n.text("help.close.tooltip")))

    val split = JSplitPane(JSplitPane.HORIZONTAL_SPLIT, AutoHideScrollPane(topicList), AutoHideScrollPane(contentPane))
    split.setDividerSize(1)
    split.setResizeWeight(0.0)
    split.setDividerLocation(230)
    topicList.setMinimumSize(Dimension(190, 0))
    contentPane.setMinimumSize(Dimension(420, 0))

    val buttons = JPanel(java.awt.FlowLayout(java.awt.FlowLayout.RIGHT, 0, 0))
    buttons.setOpaque(false)
    buttons.add(closeButton)

    val panel = JPanel(BorderLayout(0, 12))
    panel.setBorder(BorderFactory.createEmptyBorder(16, 16, 14, 16))
    panel.setBackground(UIManager.getColor("Panel.background"))
    panel.add(split, BorderLayout.CENTER)
    panel.add(buttons, BorderLayout.SOUTH)
    panel

  private def selectedTopic: Option[HelpTopic] =
    Option(topicList.getSelectedValue)

  private def selectTopic(id: String): Unit =
    val index = HelpTopics.All.indexWhere(_.id == id) match
      case -1    => 0
      case value => value
    topicList.setSelectedIndex(index)
    topicList.ensureIndexIsVisible(index)
    selectedTopic.foreach(showTopic)

  private def showTopic(topic: HelpTopic): Unit =
    contentPane.setText(HelpHtml.render(topic))
    contentPane.setCaretPosition(0)

  private final class TopicRenderer extends DefaultListCellRenderer:
    override def getListCellRendererComponent(
        list: JList[?],
        value: Any,
        index: Int,
        isSelected: Boolean,
        cellHasFocus: Boolean
    ): Component =
      val component = super.getListCellRendererComponent(list, value, index, isSelected, cellHasFocus)
      value match
        case topic: HelpTopic => setText(topic.title)
        case _                =>
      component
end HelpDialog

object HelpDialog:
  def show(owner: Window, initialTopicId: String = HelpTopicIds.Welcome): Unit =
    new HelpDialog(owner, initialTopicId).showDialog()

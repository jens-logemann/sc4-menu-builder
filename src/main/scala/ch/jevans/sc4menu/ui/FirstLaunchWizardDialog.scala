package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.AppConfig
import ch.jevans.sc4menu.i18n.I18n

import java.awt.{BorderLayout, Component, Dialog, Dimension, FlowLayout, Window}
import javax.swing.*
import javax.swing.text.html.HTMLEditorKit

final class FirstLaunchWizardDialog(
    owner: Window,
    configProvider: () => AppConfig,
    saveSettings: (Component, AppConfig) => Boolean,
    startInitialization: () => Unit
) extends JDialog(owner, I18n.text("settings.title.initial"), Dialog.ModalityType.APPLICATION_MODAL):
  private val minimumDialogSize = Dimension(620, 480)
  private val preferredDialogSize = Dimension(760, 560)
  private val maximumDialogSize = Dimension(900, 700)
  private val pages = FirstLaunchWizardDialog.Page.sequence
  private val body = JPanel(BorderLayout())
  private val form = SettingsFormPanel(this, configProvider)
  private val cancelButton = JButton(I18n.text("common.cancel"))
  private val backButton = JButton(I18n.text("common.back"))
  private val nextButton = JButton(I18n.text("common.next"))
  private var pageIndex = 0
  private var completed = false
  private var settingsAccepted = false

  setDefaultCloseOperation(WindowConstants.DO_NOTHING_ON_CLOSE)
  setContentPane(content())
  UiDialogSupport.bindEscape(this)(close())

  def showDialog(): Boolean =
    UiDialogSupport.packWithinOwner(
      this,
      owner,
      minimumDialogSize,
      preferredDialogSize,
      maximumDialogSize,
      ownerWidthFraction = 0.82,
      ownerHeightFraction = 0.88
    )
    setLocationRelativeTo(owner)
    setVisible(true)
    completed

  private def content(): JComponent =
    cancelButton.setToolTipText(HtmlTooltips.simple(I18n.text("common.cancel"), I18n.text("settings.cancel.tooltip")))
    backButton.addActionListener(_ => previousPageIndex.foreach { index =>
      pageIndex = index
      refreshPage()
    })
    cancelButton.addActionListener(_ => close())
    nextButton.addActionListener(_ => advance())
    getRootPane.setDefaultButton(nextButton)

    val buttons = JPanel(FlowLayout(FlowLayout.RIGHT, 8, 0))
    buttons.setOpaque(false)
    buttons.add(cancelButton)
    buttons.add(backButton)
    buttons.add(nextButton)

    val bottom = JPanel(BorderLayout())
    bottom.setOpaque(false)
    bottom.add(buttons, BorderLayout.EAST)

    val panel = JPanel(BorderLayout(0, 12))
    panel.setBorder(BorderFactory.createEmptyBorder(16, 16, 14, 16))
    panel.setBackground(UIManager.getColor("Panel.background"))
    panel.add(body, BorderLayout.CENTER)
    panel.add(bottom, BorderLayout.SOUTH)
    refreshPage()
    panel

  private def advance(): Unit =
    currentPage match
      case FirstLaunchWizardDialog.Page.Settings =>
        if settingsAccepted then advancePastCurrentPage()
        else
          form.readConfig() match
            case Left(message) =>
              JOptionPane.showMessageDialog(this, message, I18n.text("settings.title"), JOptionPane.ERROR_MESSAGE)
            case Right(nextConfig) =>
              if saveSettings(this, nextConfig) then
                settingsAccepted = true
                completed = true
                startInitialization()
                advancePastCurrentPage()
      case _ if isLastPage =>
        close()
      case _ =>
        advancePastCurrentPage()

  private def advancePastCurrentPage(): Unit =
    if pageIndex < pages.size - 1 then
      pageIndex += 1
      refreshPage()
    else close()

  private def close(): Unit =
    completed = settingsAccepted
    dispose()

  private def currentPage: FirstLaunchWizardDialog.Page =
    pages(pageIndex)

  private def refreshPage(): Unit =
    body.removeAll()
    body.add(componentFor(currentPage), BorderLayout.CENTER)
    cancelButton.setText(if settingsAccepted then I18n.text("common.close") else I18n.text("common.cancel"))
    cancelButton.setToolTipText(HtmlTooltips.simple(
      cancelButton.getText,
      if settingsAccepted then I18n.text("help.close.tooltip") else I18n.text("settings.cancel.tooltip")
    ))
    backButton.setEnabled(previousPageIndex.nonEmpty)
    nextButton.setText(
      if isLastPage then I18n.text("common.close")
      else I18n.text("common.next")
    )
    nextButton.setToolTipText(
      currentPage match
        case FirstLaunchWizardDialog.Page.Settings => I18n.text("settings.ok.tooltip")
        case _ if isLastPage                       => HtmlTooltips.simple(I18n.text("common.close"), I18n.text("help.close.tooltip"))
        case _                                     => null
    )
    body.revalidate()
    body.repaint()

  private def previousPageIndex: Option[Int] =
    if pageIndex <= 0 then None
    else
      val previous = pageIndex - 1
      Option.when(!(settingsAccepted && pages(previous) == FirstLaunchWizardDialog.Page.Settings))(previous)

  private def isLastPage: Boolean =
    pageIndex >= pages.size - 1

  private def componentFor(page: FirstLaunchWizardDialog.Page): JComponent =
    page match
      case FirstLaunchWizardDialog.Page.Help(topic) => helpComponent(topic)
      case FirstLaunchWizardDialog.Page.Settings    => form.scrollPane

  private def helpComponent(topic: HelpTopic): JComponent =
    val textPane = JEditorPane()
    textPane.setEditorKit(HTMLEditorKit())
    textPane.putClientProperty(JEditorPane.HONOR_DISPLAY_PROPERTIES, true)
    textPane.setEditable(false)
    textPane.setOpaque(true)
    textPane.setBorder(BorderFactory.createEmptyBorder())
    textPane.setBackground(UIManager.getColor("TextArea.background"))
    textPane.setForeground(UIManager.getColor("TextArea.foreground"))
    textPane.setText(HelpHtml.render(topic))
    textPane.setCaretPosition(0)
    ExternalLinkSupport.install(textPane, this)
    AutoHideScrollPane(textPane)
end FirstLaunchWizardDialog

object FirstLaunchWizardDialog:
  def show(
      owner: Window,
      configProvider: () => AppConfig,
      saveSettings: (Component, AppConfig) => Boolean,
      startInitialization: () => Unit
  ): Boolean =
    new FirstLaunchWizardDialog(owner, configProvider, saveSettings, startInitialization).showDialog()

  enum Page:
    case Help(topic: HelpTopic)
    case Settings

  object Page:
    def sequence: Vector[Page] =
      HelpTopics.FirstLaunchWizardIntroSequence.map(id => Page.Help(HelpTopics.topicOrWelcome(id))) ++
        Vector(Page.Settings) ++
        HelpTopics.PostSetupSequence.map(id => Page.Help(HelpTopics.topicOrWelcome(id)))

    def helpTopics: Vector[Page] =
      sequence.collect { case page @ Page.Help(_) => page }
end FirstLaunchWizardDialog

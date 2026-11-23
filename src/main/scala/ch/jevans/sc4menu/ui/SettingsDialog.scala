package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.{AppConfig, ConfigPathIssue}
import ch.jevans.sc4menu.i18n.I18n

import java.awt.{BorderLayout, Component, FlowLayout, Frame}
import java.util.logging.Logger
import javax.swing.{BorderFactory, JButton, JDialog, JOptionPane, JPanel}

object SettingsDialog:
  def show(
      owner: Frame,
      configProvider: () => AppConfig,
      isFirstLaunch: Boolean,
      pathIssues: Vector[ConfigPathIssue],
      save: (Component, AppConfig, Boolean) => Boolean,
      logger: Logger
  ): Boolean =
    logger.info(s"Opening settings dialog; firstLaunch=$isFirstLaunch; pathIssues=${pathIssues.size}")
    val dialog = JDialog(owner, if isFirstLaunch then I18n.text("settings.title.initial") else I18n.text("settings.title"), true)
    val intro =
      if pathIssues.nonEmpty then Some(SettingsPathIssuePanel.missingPathsIntro(pathIssues))
      else if isFirstLaunch then Some(SettingsPathIssuePanel.firstLaunchIntro())
      else None
    val form = SettingsFormPanel(owner, configProvider, intro)
    val actions = SettingsDialogActions(
      isFirstLaunch,
      () => form.readConfig(),
      (nextConfig, reloadAfterSave) => save(dialog, nextConfig, reloadAfterSave),
      message => JOptionPane.showMessageDialog(dialog, message, I18n.text("settings.title"), JOptionPane.ERROR_MESSAGE),
      () => dialog.dispose(),
      logger
    )
    dialog.getRootPane.setDefaultButton(actions.ok)
    UiDialogSupport.bindEscape(dialog)(dialog.dispose())
    dialog.add(form.scrollPane, BorderLayout.CENTER)
    dialog.add(actions.panel, BorderLayout.SOUTH)
    dialog.pack()
    dialog.setLocationRelativeTo(owner)
    dialog.setVisible(true)
    actions.accepted

/** The real dialog buttons and acceptance lifecycle, independently usable without a native window. */
private[ui] final class SettingsDialogActions(
    isFirstLaunch: Boolean,
    readConfig: () => Either[String, AppConfig],
    save: (AppConfig, Boolean) => Boolean,
    showInvalidInput: String => Unit,
    close: () => Unit,
    logger: Logger
):
  private var saved = false
  def accepted: Boolean = saved

  val panel = JPanel(FlowLayout(FlowLayout.CENTER, 5, 0))
  panel.setBorder(BorderFactory.createEmptyBorder(0, 20, 18, 20))
  val cancel = JButton(I18n.text("common.cancel"))
  val ok = JButton(I18n.text("common.ok"))
  UiDialogSupport.setAccessible(cancel, I18n.text("common.cancel"), I18n.text("settings.cancel.tooltip"))
  UiDialogSupport.setAccessible(ok, I18n.text("common.ok"), I18n.text("settings.ok.tooltip"))
  cancel.addActionListener(_ => close())
  ok.addActionListener { _ =>
    readConfig() match
      case Left(message) =>
        logger.warning(s"Invalid settings input: $message")
        showInvalidInput(message)
      case Right(nextConfig) =>
        if save(nextConfig, !isFirstLaunch) then
          saved = true
          close()
  }
  UiDialogSupport.addOrderedActionButtons(panel, ok, cancel)

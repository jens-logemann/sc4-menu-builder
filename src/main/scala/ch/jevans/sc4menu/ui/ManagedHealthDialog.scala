package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.managed.{ManagedOutputFolderRepairRecommendation, ManagedProjectHealth, ManagedProjectHealthState}

import java.awt.{BorderLayout, Color, Dimension, FlowLayout, Toolkit}
import java.awt.datatransfer.StringSelection
import java.nio.file.Path
import javax.swing.*

object ManagedHealthDialog:
  def show(
      owner: JFrame,
      health: ManagedProjectHealth,
      canRebuildOutput: Boolean,
      canResolveExportSets: Boolean,
      outputFolderRepair: Option[ManagedOutputFolderRepairRecommendation] = None,
      onRebuildOutput: () => Unit,
      onResolveExportSets: () => Unit,
      onSwitchOutputFolder: ManagedOutputFolderRepairRecommendation => Unit = _ => (),
      openFileReference: Path => Unit = _ => (),
      resolveFileTarget: String => Option[Path] = _ => None
  ): Unit =
    val dialog = JDialog(owner, I18n.text("health.details.title"), true)
    dialog.setDefaultCloseOperation(WindowConstants.DISPOSE_ON_CLOSE)
    dialog.setContentPane(
      buildContent(
        dialog,
        health,
        canRebuildOutput,
        canResolveExportSets,
        outputFolderRepair,
        onRebuildOutput,
        onResolveExportSets,
        onSwitchOutputFolder,
        openFileReference,
        resolveFileTarget
      )
    )
    dialog.pack()
    dialog.setLocationRelativeTo(owner)
    dialog.setVisible(true)

  private def buildContent(
      dialog: JDialog,
      health: ManagedProjectHealth,
      canRebuildOutput: Boolean,
      canResolveExportSets: Boolean,
      outputFolderRepair: Option[ManagedOutputFolderRepairRecommendation],
      onRebuildOutput: () => Unit,
      onResolveExportSets: () => Unit,
      onSwitchOutputFolder: ManagedOutputFolderRepairRecommendation => Unit,
      openFileReference: Path => Unit,
      resolveFileTarget: String => Option[Path]
  ): JComponent =
    val panel = JPanel(BorderLayout(0, 12))
    panel.setBorder(BorderFactory.createEmptyBorder(16, 16, 14, 16))
    panel.setBackground(UIManager.getColor("Panel.background"))

    val summary = JLabel(I18n.text("details.fact.state", health.summaryLabel))
    summary.setForeground(healthStateColor(health.state))
    summary.setFont(summary.getFont.deriveFont(java.awt.Font.BOLD, summary.getFont.getSize2D + 1.0f))
    panel.add(summary, BorderLayout.NORTH)

    val detailText = ManagedHealthDetailsText.text(health, canRebuildOutput, canResolveExportSets, outputFolderRepair)
    val details = RichDetailsPane(openFileReference, resolveFileTarget)
    details.setPlainText(detailText)
    details.setPreferredSize(Dimension(920, 420))
    val detailsScroll = AutoHideScrollPane(details)
    detailsScroll.setPreferredSize(Dimension(920, 420))
    detailsScroll.setHorizontalScrollBarPolicy(ScrollPaneConstants.HORIZONTAL_SCROLLBAR_NEVER)
    panel.add(detailsScroll, BorderLayout.CENTER)

    val actions = JPanel(FlowLayout(FlowLayout.RIGHT, 8, 0))
    actions.setBackground(UIManager.getColor("Panel.background"))

    val rebuild = JButton(I18n.text("health.dialog.rebuildOutput"))
    rebuild.setEnabled(canRebuildOutput)
    UiDialogSupport.setAccessible(
      rebuild,
      I18n.text("health.dialog.rebuildOutput.title"),
      I18n.text("health.dialog.rebuildOutput.tooltip")
    )
    rebuild.setToolTipText(
      HtmlTooltips.simple(
        I18n.text("health.dialog.rebuildOutput.title"),
        I18n.text("health.dialog.rebuildOutput.tooltip")
      )
    )
    rebuild.addActionListener { _ =>
      dialog.dispose()
      onRebuildOutput()
    }

    val copy = JButton(I18n.text("health.dialog.copyDetails"))
    UiDialogSupport.setAccessible(copy, I18n.text("health.dialog.copyDetails.title"), I18n.text("health.dialog.copyDetails.tooltip"))
    copy.setToolTipText(HtmlTooltips.simple(I18n.text("health.dialog.copyDetails.title"), I18n.text("health.dialog.copyDetails.tooltip")))
    copy.addActionListener(_ => Toolkit.getDefaultToolkit.getSystemClipboard.setContents(StringSelection(detailText), null))

    val close = JButton(I18n.text("common.close"))
    UiDialogSupport.setAccessible(close, I18n.text("common.close"), I18n.text("health.dialog.close.tooltip"))
    close.setToolTipText(HtmlTooltips.simple(I18n.text("common.close"), I18n.text("health.dialog.close.tooltip")))
    close.addActionListener(_ => dialog.dispose())
    dialog.getRootPane.setDefaultButton(close)
    UiDialogSupport.bindEscape(dialog)(dialog.dispose())

    if outputFolderRepair.isEmpty then
      actions.add(rebuild)
    if canResolveExportSets then
      val resolveSets = JButton(I18n.text("health.dialog.disableConflictingSets"))
      UiDialogSupport.setAccessible(
        resolveSets,
        I18n.text("health.dialog.disableConflictingSets.title"),
        I18n.text("health.dialog.disableConflictingSets.tooltip")
      )
      resolveSets.setToolTipText(
        HtmlTooltips.simple(
          I18n.text("health.dialog.disableConflictingSets.title"),
          I18n.text("health.dialog.disableConflictingSets.tooltip")
        )
      )
      resolveSets.addActionListener { _ =>
        dialog.dispose()
        onResolveExportSets()
      }
      actions.add(resolveSets)
    outputFolderRepair.foreach { recommendation =>
      val switchFolder = JButton(I18n.text("health.dialog.switchOutputFolder"))
      UiDialogSupport.setAccessible(
        switchFolder,
        I18n.text("health.dialog.switchOutputFolder.title"),
        I18n.text("health.dialog.switchOutputFolder.tooltip")
      )
      switchFolder.setToolTipText(
        HtmlTooltips.simple(
          I18n.text("health.dialog.switchOutputFolder.title"),
          I18n.text("health.dialog.switchOutputFolder.tooltip")
        )
      )
      switchFolder.addActionListener { _ =>
        dialog.dispose()
        onSwitchOutputFolder(recommendation)
      }
      actions.add(switchFolder)
    }
    actions.add(copy)
    actions.add(close)
    panel.add(actions, BorderLayout.SOUTH)
    panel

  private def healthStateColor(state: ManagedProjectHealthState): Color =
    state match
      case ManagedProjectHealthState.NoManagedChanges => Color(0xa7a0ad)
      case ManagedProjectHealthState.Current          => Color(0x66e0d2)
      case ManagedProjectHealthState.OutputMissing    => Color(0xffd166)
      case ManagedProjectHealthState.OutputStale      => Color(0xffd166)
      case ManagedProjectHealthState.ExternalOverride => Color(0xff7f9f)
      case ManagedProjectHealthState.ExportSetConflict => Color(0xff7f9f)
      case ManagedProjectHealthState.NeedsAttention   => Color(0xff7f9f)

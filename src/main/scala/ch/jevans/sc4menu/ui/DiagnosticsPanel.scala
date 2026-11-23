package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.DiagnosticsFilterPreferences
import ch.jevans.sc4menu.i18n.I18n

import java.awt.{BorderLayout, Dimension, FlowLayout}
import java.awt.event.{MouseAdapter, MouseEvent}
import java.nio.file.Path
import javax.swing.{
  BorderFactory,
  JButton,
  JCheckBox,
  JComponent,
  JLabel,
  JMenuItem,
  JPanel,
  JPopupMenu,
  JSplitPane,
  JTabbedPane,
  JTable,
  SwingConstants,
  UIManager
}
import javax.swing.event.ListSelectionEvent
import javax.swing.table.DefaultTableCellRenderer

final case class DiagnosticsPanelPreferences(
    selectedTab: Option[String] = None,
    filters: DiagnosticsFilterPreferences = DiagnosticsFilterPreferences(),
    patchSourceSearchText: String = "",
    targetReferenceSearchText: String = "",
    patchSourceDividerLocation: Option[Int] = None,
    targetReferenceDividerLocation: Option[Int] = None
)

final case class TargetReferenceStatusDetails(
    patchTargets: Int,
    entries: Int,
    installed: Int,
    notInstalled: Int,
    cleanupCandidates: Int,
    elapsedMillis: Long,
    analysis: String
):
  def compactText: String =
    I18n.text("diagnostics.target.analysisStatus.compact", patchTargets, entries)

  def tooltip: String =
    HtmlTooltips.bulletList(
      I18n.text("diagnostics.target.analysisStatus.tooltip.title"),
      Vector(
        I18n.text("diagnostics.target.analysisStatus.detail.analysis", analysis),
        I18n.text("diagnostics.target.analysisStatus.detail.installed", installed),
        I18n.text("diagnostics.target.analysisStatus.detail.notInstalled", notInstalled),
        I18n.text("diagnostics.target.analysisStatus.detail.cleanupCandidates", cleanupCandidates),
        I18n.text("diagnostics.target.analysisStatus.detail.elapsed", elapsedMillis)
      )
    )

final class DiagnosticsPanel(
    openFileReference: Path => Unit,
    resolveFileTarget: String => Option[Path],
    analyzeTargetReferences: () => Unit,
    showPatchSourceContents: PatchSourceTableRow => Unit = _ => (),
    patchSourceDividerAlignment: JSplitPane => Option[Int] = _ => None,
    initialPreferences: DiagnosticsPanelPreferences = DiagnosticsPanelPreferences(),
    onPreferencesChanged: DiagnosticsPanelPreferences => Unit = _ => ()
) extends JPanel(new BorderLayout()):
  val analyzeTargetsButton: JButton = JButton(I18n.text("diagnostics.target.refreshAnalysis"))
  val targetStatusLabel: JLabel = new JLabel(I18n.text("diagnostics.status.notAnalyzed")):
    override def getPreferredSize: Dimension =
      val size = super.getPreferredSize
      Dimension(math.min(size.width, 520), size.height)

  private val overviewPane = RichDetailsPane(openFileReference, resolveFileTarget)
  private val findingsPane = RichDetailsPane(openFileReference, resolveFileTarget)
  private val patchDetailsPane = RichDetailsPane(openFileReference, resolveFileTarget)
  private val patchSourceSplitDefaultDividerLocation = 360
  private val patchSourceMinimumTableHeight = 160
  private val patchSourceMinimumDetailsHeight = 120
  private def overviewSectionTitle = I18n.text("diagnostics.tab.overview")
  private def findingsSectionTitle = I18n.text("diagnostics.tab.findings")
  private def patchSourcesSectionTitle = I18n.text("diagnostics.tab.patchSources")
  private def targetReferencesSectionTitle = I18n.text("diagnostics.tab.targetReferences")
  private val patchTableModel =
    UiTableSupport.readOnlyTableModel(patchSourceColumnLabels.toArray[AnyRef])
  private def patchSourceEffectiveFilterLabel = I18n.text("diagnostics.patchSources.filter.hideWithoutEffectiveAssignments")
  private var allPatchRows = Vector.empty[PatchSourceTableRow]
  private var patchRows = Vector.empty[PatchSourceTableRow]
  private var patchSourceDetailsPlainText = DetailTextGuidance.noPatchSourceSelected
  private var patchSourceSplit: Option[JSplitPane] = None
  private var hidePatchRowsWithoutEffectiveAssignments = initialPreferences.filters.hidePatchRowsWithoutEffectiveAssignments
  private var userPatchSourceDividerLocation = initialPreferences.patchSourceDividerLocation
  private val patchSourceBar = SearchFilterBar(
    placeholder = I18n.text("diagnostics.patchSources.search.placeholder"),
    initialStatus = I18n.text("diagnostics.patchSources.status.none"),
    onSearchChanged = () => {
      applyPatchRowProjection()
      notifyPreferencesChanged()
    },
    onFiltersRequested = anchor => showPatchSourceFilterPopup(anchor),
    searchTooltip = Some(HtmlTooltips.simple(I18n.text("diagnostics.patchSources.search.tooltip.title"), I18n.text("diagnostics.patchSources.search.tooltip.text"))),
    filterTooltip = Some(
      HtmlTooltips.simple(
        I18n.text("diagnostics.patchSources.filters.tooltip.title"),
        I18n.text("diagnostics.patchSources.filters.tooltip.text")
      )
    ),
    statusTooltip = Some(HtmlTooltips.simple(I18n.text("diagnostics.patchSources.status.tooltip.title"), I18n.text("diagnostics.patchSources.status.tooltip.text")))
  )
  private val patchTable = new JTable(patchTableModel):
    override def getToolTipText(event: MouseEvent): String =
      patchTableToolTip(event).orNull
  private val targetTableModel =
    UiTableSupport.readOnlyTableModel(targetReferenceColumnLabels.toArray[AnyRef])
  private val targetDetailsPane = RichDetailsPane(openFileReference, resolveFileTarget)
  private var allTargetRows = Vector.empty[TargetReferenceTableRow]
  private var targetRows = Vector.empty[TargetReferenceTableRow]
  private var targetDetailsPlainText = DetailTextGuidance.noTargetReferenceSelected
  private var targetReferenceSplit: Option[JSplitPane] = None
  private var hideInstalledTargetReferences = initialPreferences.filters.hideInstalledTargetReferences
  private var hideNotInstalledTargetReferences = initialPreferences.filters.hideNotInstalledTargetReferences
  private var hideOverwrittenTargetReferences = initialPreferences.filters.hideOverwrittenTargetReferences
  private var userTargetReferenceDividerLocation = initialPreferences.targetReferenceDividerLocation
  private var applyingPreferences = false
  private var applyingDividerAlignment = false
  private val detailsResizeTracker = SplitPaneResizeTracker()
  private val targetBar = SearchFilterBar(
    placeholder = I18n.text("diagnostics.target.search.placeholder"),
    initialStatus = I18n.text("diagnostics.target.status.none"),
    onSearchChanged = () => {
      applyTargetRowProjection()
      notifyPreferencesChanged()
    },
    onFiltersRequested = anchor => showTargetReferenceFilterPopup(anchor),
    searchTooltip = Some(
      HtmlTooltips.simple(
        I18n.text("diagnostics.target.search.tooltip.title"),
        I18n.text("diagnostics.target.search.tooltip.text")
      )
    ),
    filterTooltip = Some(
      HtmlTooltips.simple(
        I18n.text("diagnostics.target.filters.tooltip.title"),
        I18n.text("diagnostics.target.filters.tooltip.text")
      )
    ),
    statusTooltip = Some(HtmlTooltips.simple(I18n.text("diagnostics.target.status.tooltip.title"), I18n.text("diagnostics.target.status.tooltip.text")))
  )
  private val targetTable = new JTable(targetTableModel):
    override def getToolTipText(event: MouseEvent): String =
      targetTableToolTip(event).orNull
  private val tabs = JTabbedPane()

  setBackground(UIManager.getColor("Panel.background"))
  UiTableSupport.configureDarkTable(patchTable)
  UiTableSupport.configureDarkTable(targetTable)
  configurePatchTable()
  configureTargetTable()
  installTooltips()
  installActions()
  installPatchPopup()
  installPatchSelection()
  installTargetPopup()
  installTargetSelection()

  tabs.setOpaque(true)
  tabs.setBackground(UIManager.getColor("TabbedPane.background"))
  tabs.addTab(overviewSectionTitle, section(AutoHideScrollPane(overviewPane)))
  UiTabIds.setTabId(tabs, 0, UiTabIds.Overview)
  tabs.addTab(findingsSectionTitle, section(AutoHideScrollPane(findingsPane)))
  UiTabIds.setTabId(tabs, 1, UiTabIds.Findings)
  tabs.addTab(patchSourcesSectionTitle, patchSourcesPanel())
  UiTabIds.setTabId(tabs, 2, UiTabIds.PatchSources)
  tabs.addTab(targetReferencesSectionTitle, targetReferencesPanel())
  UiTabIds.setTabId(tabs, 3, UiTabIds.TargetReferences)
  installSectionTooltips()
  tabs.addChangeListener(_ => notifyPreferencesChanged())
  add(tabs, BorderLayout.CENTER)
  refreshLocalizedTexts()
  applyPreferences(initialPreferences)

  def refreshLocalizedTexts(): Unit =
    analyzeTargetsButton.setText(I18n.text("diagnostics.target.refreshAnalysis"))
    setTabTitle(UiTabIds.Overview, overviewSectionTitle)
    setTabTitle(UiTabIds.Findings, findingsSectionTitle)
    setTabTitle(UiTabIds.PatchSources, patchSourcesSectionTitle)
    setTabTitle(UiTabIds.TargetReferences, targetReferencesSectionTitle)
    patchTableModel.setColumnIdentifiers(patchSourceColumnLabels.toArray[AnyRef])
    targetTableModel.setColumnIdentifiers(targetReferenceColumnLabels.toArray[AnyRef])
    configurePatchTable()
    configureTargetTable()
    patchSourceBar.setTexts(
      I18n.text("diagnostics.patchSources.search.placeholder"),
      searchTooltip = Some(HtmlTooltips.simple(I18n.text("diagnostics.patchSources.search.tooltip.title"), I18n.text("diagnostics.patchSources.search.tooltip.text"))),
      filterTooltip = Some(HtmlTooltips.simple(I18n.text("diagnostics.patchSources.filters.tooltip.title"), I18n.text("diagnostics.patchSources.filters.tooltip.text"))),
      statusTooltip = Some(HtmlTooltips.simple(I18n.text("diagnostics.patchSources.status.tooltip.title"), I18n.text("diagnostics.patchSources.status.tooltip.text")))
    )
    targetBar.setTexts(
      I18n.text("diagnostics.target.search.placeholder"),
      searchTooltip = Some(HtmlTooltips.simple(I18n.text("diagnostics.target.search.tooltip.title"), I18n.text("diagnostics.target.search.tooltip.text"))),
      filterTooltip = Some(HtmlTooltips.simple(I18n.text("diagnostics.target.filters.tooltip.title"), I18n.text("diagnostics.target.filters.tooltip.text"))),
      statusTooltip = Some(HtmlTooltips.simple(I18n.text("diagnostics.target.status.tooltip.title"), I18n.text("diagnostics.target.status.tooltip.text")))
    )
    installTooltips()
    installSectionTooltips()
    updatePatchSourceDetails()
    updatePatchSourceStatus()
    updateTargetReferenceDetails()
    updateTargetReferenceStatus()

  private def setTabTitle(id: String, title: String): Unit =
    (0 until tabs.getTabCount)
      .find(index => UiTabIds.tabId(tabs, index).contains(id))
      .foreach(index => tabs.setTitleAt(index, title))

  def setOverviewText(text: String): Unit =
    overviewPane.setPlainText(text)

  def setFindingsText(text: String): Unit =
    findingsPane.setPlainText(text)

  def setPatchRows(rows: Vector[PatchSourceTableRow]): Unit =
    allPatchRows = rows
    applyPatchRowProjection()

  def clearOverview(): Unit =
    overviewPane.setPlainText("")

  def clearFindings(): Unit =
    findingsPane.setPlainText("")

  def clearPatchRows(): Unit =
    allPatchRows = Vector.empty
    patchRows = Vector.empty
    patchTableModel.setRowCount(0)
    updatePatchSourceDetails()
    updatePatchSourceStatus()

  def clearTargetReferences(status: String = I18n.text("diagnostics.status.notAnalyzed")): Unit =
    allTargetRows = Vector.empty
    targetRows = Vector.empty
    targetTableModel.setRowCount(0)
    targetStatusLabel.setText(status)
    targetBar.setActiveFilterCount(0)
    targetBar.setStatus(I18n.text("diagnostics.target.status.none"), busy = false)
    updateTargetReferenceDetails()

  def setTargetRows(rows: Vector[TargetReferenceTableRow]): Unit =
    allTargetRows = rows
    applyTargetRowProjection()

  def setTargetStatus(text: String): Unit =
    targetStatusLabel.setText(text)
    targetStatusLabel.setToolTipText(HtmlTooltips.simple(I18n.text("diagnostics.target.analysisStatus.tooltip.title"), text))

  def setTargetStatus(details: TargetReferenceStatusDetails): Unit =
    targetStatusLabel.setText(details.compactText)
    targetStatusLabel.setToolTipText(details.tooltip)

  def sectionTitles: Vector[String] =
    (0 until tabs.getTabCount).map(tabs.getTitleAt).toVector

  def isTargetReferencesSelected: Boolean =
    tabs.getSelectedIndex >= 0 && UiTabIds.tabId(tabs, tabs.getSelectedIndex).contains(UiTabIds.TargetReferences)

  def currentPreferences: DiagnosticsPanelPreferences =
    DiagnosticsPanelPreferences(
      selectedTab = selectedSectionTitle,
      filters = DiagnosticsFilterPreferences(
        hidePatchRowsWithoutEffectiveAssignments = hidePatchRowsWithoutEffectiveAssignments,
        hideInstalledTargetReferences = hideInstalledTargetReferences,
        hideNotInstalledTargetReferences = hideNotInstalledTargetReferences,
        hideOverwrittenTargetReferences = hideOverwrittenTargetReferences
      ),
      patchSourceSearchText = patchSourceBar.searchText,
      targetReferenceSearchText = targetBar.searchText,
      patchSourceDividerLocation = patchSourceSplit.map(_.getDividerLocation).filter(_ > 0),
      targetReferenceDividerLocation = targetReferenceSplit.map(_.getDividerLocation).filter(_ > 0)
    )

  def applyPreferences(preferences: DiagnosticsPanelPreferences): Unit =
    applyingPreferences = true
    try
      hidePatchRowsWithoutEffectiveAssignments = preferences.filters.hidePatchRowsWithoutEffectiveAssignments
      hideInstalledTargetReferences = preferences.filters.hideInstalledTargetReferences
      hideNotInstalledTargetReferences = preferences.filters.hideNotInstalledTargetReferences
      hideOverwrittenTargetReferences = preferences.filters.hideOverwrittenTargetReferences
      userPatchSourceDividerLocation = preferences.patchSourceDividerLocation
      userTargetReferenceDividerLocation = preferences.targetReferenceDividerLocation
      patchSourceBar.setSearchText(preferences.patchSourceSearchText)
      targetBar.setSearchText(preferences.targetReferenceSearchText)
      patchSourceSplit.foreach { split =>
        applyAlignedDividerLocation(split, preferredDividerLocation(split, preferences.patchSourceDividerLocation))
      }
      targetReferenceSplit.foreach { split =>
        applyAlignedDividerLocation(split, preferredDividerLocation(split, preferences.targetReferenceDividerLocation))
      }
      preferences.selectedTab match
        case Some(title) => selectSection(title)
        case None if tabs.getTabCount > 0 => tabs.setSelectedIndex(0)
        case None =>
      applyPatchRowProjection()
      applyTargetRowProjection()
    finally applyingPreferences = false

  def patchRowCount: Int =
    patchTableModel.getRowCount

  def targetRowCount: Int =
    targetTableModel.getRowCount

  private def selectedSectionTitle: Option[String] =
    val index = tabs.getSelectedIndex
    Option.when(index >= 0 && index < tabs.getTabCount) {
      UiTabIds.tabId(tabs, index).getOrElse(UiTabIds.diagnosticsTabId(tabs.getTitleAt(index)))
    }

  private def selectSection(title: String): Unit =
    val id = UiTabIds.diagnosticsTabId(title)
    (0 until tabs.getTabCount)
      .find(index => UiTabIds.tabId(tabs, index).contains(id) || tabs.getTitleAt(index) == title)
      .foreach(tabs.setSelectedIndex)

  private[ui] def targetReferenceFilterState: (Boolean, Boolean, Boolean) =
    (hideInstalledTargetReferences, hideNotInstalledTargetReferences, hideOverwrittenTargetReferences)

  private[ui] def targetReferenceDetailsText: String =
    targetDetailsPlainText

  private[ui] def patchSourceEffectiveFilterState: (String, Boolean) =
    patchSourceEffectiveFilterLabel -> hidePatchRowsWithoutEffectiveAssignments

  private[ui] def patchSourceDetailsText: String =
    patchSourceDetailsPlainText

  private[ui] def patchNumericColumnAlignments: Vector[Int] =
    Vector(2, 3).map { columnIndex =>
      patchTable.getColumnModel.getColumn(columnIndex).getCellRenderer match
        case renderer: DefaultTableCellRenderer => renderer.getHorizontalAlignment
        case _                                  => Int.MinValue
    }

  def realignPatchSourceDivider(): Unit =
    patchSourceSplit.foreach(realignPatchSourceDivider)
    targetReferenceSplit.foreach(realignPatchSourceDivider)

  private def patchSourceColumnLabels: Vector[String] =
    Vector(
      I18n.text("diagnostics.patchSources.column.file"),
      I18n.text("diagnostics.patchSources.column.menuAssignments"),
      I18n.text("diagnostics.patchSources.column.cohorts"),
      I18n.text("diagnostics.patchSources.column.targets")
    )

  private def targetReferenceColumnLabels: Vector[String] =
    Vector(
      I18n.text("diagnostics.target.column.target"),
      I18n.text("diagnostics.target.column.kind"),
      I18n.text("diagnostics.target.column.status")
    )

  private def notifyPreferencesChanged(): Unit =
    if !applyingPreferences then onPreferencesChanged(currentPreferences)

  private def installActions(): Unit =
    analyzeTargetsButton.addActionListener(_ => analyzeTargetReferences())

  private def configurePatchTable(): Unit =
    patchTable.setSelectionMode(javax.swing.ListSelectionModel.SINGLE_SELECTION)
    val columns = patchTable.getColumnModel
    columns.getColumn(0).setPreferredWidth(360)
    columns.getColumn(1).setPreferredWidth(420)
    columns.getColumn(2).setPreferredWidth(64)
    columns.getColumn(2).setMaxWidth(84)
    columns.getColumn(3).setPreferredWidth(64)
    columns.getColumn(3).setMaxWidth(84)
    val numberRenderer = DefaultTableCellRenderer()
    numberRenderer.setHorizontalAlignment(SwingConstants.RIGHT)
    columns.getColumn(2).setCellRenderer(numberRenderer)
    columns.getColumn(3).setCellRenderer(numberRenderer)

  private def configureTargetTable(): Unit =
    targetTable.setSelectionMode(javax.swing.ListSelectionModel.SINGLE_SELECTION)
    val columns = targetTable.getColumnModel
    columns.getColumn(0).setPreferredWidth(420)
    columns.getColumn(1).setPreferredWidth(96)
    columns.getColumn(1).setMaxWidth(120)
    columns.getColumn(2).setPreferredWidth(120)
    columns.getColumn(2).setMaxWidth(150)

  private def patchTableToolTip(event: MouseEvent): Option[String] =
    patchRowAt(event).flatMap { row =>
      patchTable.columnAtPoint(event.getPoint) match
        case 0 => Some(row.fileTooltip)
        case 1 => Some(row.assignmentTooltip)
        case _ => None
    }

  private def targetTableToolTip(event: MouseEvent): Option[String] =
    targetRowAt(event).flatMap { row =>
      targetTable.columnAtPoint(event.getPoint) match
        case 0 => Some(row.targetTooltip)
        case 2 => Some(row.statusTooltip)
        case _ => None
    }

  private def patchRowAt(event: MouseEvent): Option[PatchSourceTableRow] =
    val viewRow = patchTable.rowAtPoint(event.getPoint)
    if viewRow < 0 then None
    else
      val modelRow = patchTable.convertRowIndexToModel(viewRow)
      patchRows.lift(modelRow)

  private def selectedPatchRow(): Option[PatchSourceTableRow] =
    val viewRow = patchTable.getSelectedRow
    if viewRow < 0 then None
    else patchRows.lift(patchTable.convertRowIndexToModel(viewRow))

  private def targetRowAt(event: MouseEvent): Option[TargetReferenceTableRow] =
    val viewRow = targetTable.rowAtPoint(event.getPoint)
    if viewRow < 0 then None
    else
      val modelRow = targetTable.convertRowIndexToModel(viewRow)
      targetRows.lift(modelRow)

  private def selectedTargetRow(): Option[TargetReferenceTableRow] =
    val viewRow = targetTable.getSelectedRow
    if viewRow < 0 then None
    else targetRows.lift(targetTable.convertRowIndexToModel(viewRow))

  private def installPatchPopup(): Unit =
    patchTable.addMouseListener(new MouseAdapter:
      override def mousePressed(event: MouseEvent): Unit = maybeShowPatchPopup(event)
      override def mouseReleased(event: MouseEvent): Unit = maybeShowPatchPopup(event)
    )

  private def installPatchSelection(): Unit =
    patchTable.getSelectionModel.addListSelectionListener((event: ListSelectionEvent) =>
      if !event.getValueIsAdjusting then updatePatchSourceDetails()
    )

  private def installTargetPopup(): Unit =
    targetTable.addMouseListener(new MouseAdapter:
      override def mousePressed(event: MouseEvent): Unit = maybeShowTargetPopup(event)
      override def mouseReleased(event: MouseEvent): Unit = maybeShowTargetPopup(event)
    )

  private def installTargetSelection(): Unit =
    targetTable.getSelectionModel.addListSelectionListener((event: ListSelectionEvent) =>
      if !event.getValueIsAdjusting then updateTargetReferenceDetails()
    )

  private def maybeShowPatchPopup(event: MouseEvent): Unit =
    if !event.isPopupTrigger then return
    val viewRow = patchTable.rowAtPoint(event.getPoint)
    if viewRow >= 0 then patchTable.setRowSelectionInterval(viewRow, viewRow)
    selectedPatchRow().foreach { row =>
      patchContextMenu(row).show(event.getComponent, event.getX, event.getY)
    }

  private def maybeShowTargetPopup(event: MouseEvent): Unit =
    if !event.isPopupTrigger then return
    val viewRow = targetTable.rowAtPoint(event.getPoint)
    if viewRow >= 0 then targetTable.setRowSelectionInterval(viewRow, viewRow)
    selectedTargetRow().foreach { row =>
      targetContextMenu(row).show(event.getComponent, event.getX, event.getY)
    }

  private[ui] def patchContextMenu(row: PatchSourceTableRow): JPopupMenu =
    val popup = JPopupMenu()
    val showContents = JMenuItem(I18n.text("diagnostics.context.showContentsInEntries"))
    showContents.setToolTipText(
      HtmlTooltips.simple(
        I18n.text("diagnostics.context.showContents.title"),
        I18n.text("diagnostics.context.showPatchContents.tooltip")
      )
    )
    showContents.setEnabled(row.contentFilter.exists(_.parentIds.nonEmpty))
    showContents.addActionListener(_ => showPatchSourceContents(row))
    popup.add(showContents)

    val open = JMenuItem(I18n.text("diagnostics.context.openSourceFolder"))
    open.setToolTipText(HtmlTooltips.simple(I18n.text("diagnostics.context.openSourceFolder.title"), I18n.text("diagnostics.context.openSourceFolder.tooltip")))
    open.addActionListener(_ => openFileReference(row.absoluteFile.orElse(resolveFileTarget(row.file.toString)).getOrElse(row.file)))
    popup.add(open)
    popup

  private[ui] def targetContextMenu(row: TargetReferenceTableRow): JPopupMenu =
    val popup = JPopupMenu()
    val open = JMenuItem(I18n.text("diagnostics.context.openSourceFolder"))
    open.setToolTipText(
      HtmlTooltips.simple(
        I18n.text("diagnostics.context.openSourceFolder.title"),
        I18n.text("diagnostics.context.openSourceFolder.tooltip")
      )
    )
    open.setEnabled(row.referenceSourceFile.nonEmpty)
    row.referenceSourceFile.foreach(file => open.addActionListener(_ => openFileReference(resolveFileTarget(file.toString).getOrElse(file))))
    popup.add(open)
    popup

  private def patchSourcesPanel(): JComponent =
    val panel = JPanel(BorderLayout())
    panel.setBackground(UIManager.getColor("Table.background"))
    panel.add(patchSourceBar, BorderLayout.NORTH)
    patchDetailsPane.setBackground(UIManager.getColor("TextArea.background"))
    patchDetailsPane.setForeground(UIManager.getColor("TextArea.foreground"))
    patchDetailsPane.setPlainText(patchSourceDetailsPlainText)
    val detailsScroll = AutoHideScrollPane(patchDetailsPane)
    detailsScroll.setPreferredSize(Dimension(160, 140))
    val split = JSplitPane(JSplitPane.VERTICAL_SPLIT, AutoHideScrollPane(patchTable), detailsScroll)
    UiSplitPaneSupport.installThinDetailDivider(split)
    split.setResizeWeight(0.72)
    split.setDividerLocation(patchSourceSplitDefaultDividerLocation)
    patchSourceSplit = Some(split)
    detailsResizeTracker.remember(split)
    installPatchSourceDividerAlignment(split)
    split.addPropertyChangeListener(JSplitPane.DIVIDER_LOCATION_PROPERTY, _ =>
      val location = split.getDividerLocation
      val resized = detailsResizeTracker.resizedSinceLastCheck(split)
      if location > 0 && !applyingPreferences && !applyingDividerAlignment then
        if !resized then
          userPatchSourceDividerLocation = Some(location)
          notifyPreferencesChanged()
    )
    panel.add(split, BorderLayout.CENTER)
    section(panel)

  private def installPatchSourceDividerAlignment(split: JSplitPane): Unit =
    SplitPaneAlignmentSupport.install(
      split,
      split => patchSourceDividerAlignment(split).orElse(userDividerLocation(split)),
      patchSourceSplitDefaultDividerLocation,
      patchSourceMinimumTableHeight,
      patchSourceMinimumDetailsHeight,
      applyDividerLocation = applyAlignedDividerLocation
    )

  private def realignPatchSourceDivider(split: JSplitPane): Unit =
    SplitPaneAlignmentSupport.realign(
      split,
      split => patchSourceDividerAlignment(split).orElse(userDividerLocation(split)),
      patchSourceSplitDefaultDividerLocation,
      patchSourceMinimumTableHeight,
      patchSourceMinimumDetailsHeight,
      applyDividerLocation = applyAlignedDividerLocation
    )

  private def userDividerLocation(split: JSplitPane): Option[Int] =
    if patchSourceSplit.contains(split) then userPatchSourceDividerLocation
    else if targetReferenceSplit.contains(split) then userTargetReferenceDividerLocation
    else None

  private def preferredDividerLocation(split: JSplitPane, savedLocation: Option[Int]): Int =
    val liveAlignment =
      Option.when(split.isShowing)(patchSourceDividerAlignment(split)).flatten
    liveAlignment
      .orElse(savedLocation)
      .getOrElse(patchSourceSplitDefaultDividerLocation)

  private def applyAlignedDividerLocation(split: JSplitPane, location: Int): Unit =
    applyingDividerAlignment = true
    try split.setDividerLocation(location)
    finally applyingDividerAlignment = false

  private def applyPatchRowProjection(): Unit =
    val selectedFile = selectedPatchRow().map(_.file)
    val query = SearchTextQuery.fromUserInput(patchSourceBar.searchText)
    val filtered =
      allPatchRows.filter { row =>
        val assignmentVisible = !hidePatchRowsWithoutEffectiveAssignments || row.hasEffectiveMenuAssignments
        val queryVisible = query.matchesNormalized(row.searchText)
        assignmentVisible && queryVisible
      }
    patchRows = filtered
    UiTableSupport.replaceRows(patchTableModel, filtered.map(_.tableValues))
    restorePatchSourceSelection(selectedFile)
    updatePatchSourceStatus()

  private def restorePatchSourceSelection(previous: Option[Path]): Unit =
    val modelIndex =
      previous.flatMap(file => patchRows.indexWhere(row => PatchSourceContentFilter.sameRelativePath(row.file, file)) match
        case -1    => None
        case index => Some(index)
      ).orElse(Option.when(patchRows.nonEmpty)(0))
    modelIndex match
      case Some(index) =>
        val viewIndex = patchTable.convertRowIndexToView(index)
        if viewIndex >= 0 then patchTable.setRowSelectionInterval(viewIndex, viewIndex)
        else updatePatchSourceDetails()
      case None =>
        patchTable.clearSelection()
        updatePatchSourceDetails()

  private def updatePatchSourceDetails(): Unit =
    val text = selectedPatchRow()
      .map(_.detailsText)
      .getOrElse(DetailTextGuidance.noPatchSourceSelected)
    patchSourceDetailsPlainText = text
    patchDetailsPane.setPlainText(text)

  private def updatePatchSourceStatus(): Unit =
    val hiddenWithoutAssignments = allPatchRows.count(row => !row.hasEffectiveMenuAssignments)
    val activeFilters = FilterBadgeSupport.selectedAvailable(hidePatchRowsWithoutEffectiveAssignments -> (hiddenWithoutAssignments > 0))
    patchSourceBar.setActiveFilterCount(activeFilters)
    val suffix =
      if hidePatchRowsWithoutEffectiveAssignments && hiddenWithoutAssignments > 0 then I18n.text("diagnostics.patchSources.status.hiddenWithoutAssignments", hiddenWithoutAssignments)
      else ""
    patchSourceBar.setStatus(I18n.text("diagnostics.patchSources.status.count", patchRows.size, allPatchRows.size, suffix), busy = false)

  private def showPatchSourceFilterPopup(anchor: JComponent): Unit =
    val popup = JPopupMenu()
    popup.setBorder(BorderFactory.createLineBorder(java.awt.Color(0x4f455f)))
    val hideInactive = JCheckBox(patchSourceEffectiveFilterLabel, hidePatchRowsWithoutEffectiveAssignments)
    val hidden = allPatchRows.count(row => !row.hasEffectiveMenuAssignments)
    hideInactive.setOpaque(false)
    hideInactive.setForeground(UIManager.getColor("Label.foreground"))
    FilterOptionTooltips.configure(
      hideInactive,
      I18n.text("diagnostics.patchSources.filter.hideUnrelated.title"),
      I18n.text("diagnostics.patchSources.filter.hideUnrelated.tooltip"),
      enabled = hidden > 0,
      disabledReason = Some(I18n.text("diagnostics.patchSources.filter.hideUnrelated.disabled"))
    )
    hideInactive.addActionListener { _ =>
      hidePatchRowsWithoutEffectiveAssignments = hideInactive.isSelected
      applyPatchRowProjection()
      notifyPreferencesChanged()
      FilterPopupSupport.reopen(anchor, popup)(showPatchSourceFilterPopup)
    }
    popup.add(hideInactive)
    popup.addSeparator()
    val reset = JMenuItem(I18n.text("common.resetFilters"))
    reset.setEnabled(hidePatchRowsWithoutEffectiveAssignments != DiagnosticsFilterPreferences().hidePatchRowsWithoutEffectiveAssignments)
    reset.setToolTipText(HtmlTooltips.simple(I18n.text("common.resetFilters"), I18n.text("diagnostics.patchSources.filter.reset.tooltip")))
    reset.addActionListener { _ =>
      hidePatchRowsWithoutEffectiveAssignments = DiagnosticsFilterPreferences().hidePatchRowsWithoutEffectiveAssignments
      applyPatchRowProjection()
      notifyPreferencesChanged()
      FilterPopupSupport.reopen(anchor, popup)(showPatchSourceFilterPopup)
    }
    popup.add(reset)
    val clear = JMenuItem(I18n.text("common.clearFilters"))
    clear.setEnabled(hidePatchRowsWithoutEffectiveAssignments)
    clear.setToolTipText(HtmlTooltips.simple(I18n.text("common.clearFilters.title"), I18n.text("common.clearFilters.tooltip")))
    clear.addActionListener { _ =>
      hidePatchRowsWithoutEffectiveAssignments = false
      applyPatchRowProjection()
      notifyPreferencesChanged()
      FilterPopupSupport.reopen(anchor, popup)(showPatchSourceFilterPopup)
    }
    popup.add(clear)
    popup.show(anchor, 0, anchor.getHeight)

  private def applyTargetRowProjection(): Unit =
    val selectedTarget = selectedTargetRow().map(_.targetTgi)
    val query = SearchTextQuery.fromUserInput(targetBar.searchText)
    val filtered =
      allTargetRows.filter { row =>
        val categoryVisible =
          (!hideInstalledTargetReferences || !row.installed || row.overwritten) &&
            (!hideNotInstalledTargetReferences || !row.cleanupCandidate) &&
            (!hideOverwrittenTargetReferences || !row.overwritten)
        val queryVisible = query.matchesNormalized(row.searchText)
        categoryVisible && queryVisible
      }
    targetRows = filtered
    UiTableSupport.replaceRows(targetTableModel, filtered.map(_.tableValues))
    restoreTargetReferenceSelection(selectedTarget)
    updateTargetReferenceStatus()

  private def restoreTargetReferenceSelection(previous: Option[String]): Unit =
    val modelIndex =
      previous.flatMap(tgi => targetRows.indexWhere(_.targetTgi == tgi) match
        case -1    => None
        case index => Some(index)
      ).orElse(Option.when(targetRows.nonEmpty)(0))
    modelIndex match
      case Some(index) =>
        val viewIndex = targetTable.convertRowIndexToView(index)
        if viewIndex >= 0 then targetTable.setRowSelectionInterval(viewIndex, viewIndex)
        else updateTargetReferenceDetails()
      case None =>
        targetTable.clearSelection()
        updateTargetReferenceDetails()

  private def updateTargetReferenceDetails(): Unit =
    val text = selectedTargetRow()
      .map(_.detailsText)
      .getOrElse(DetailTextGuidance.noTargetReferenceSelected)
    targetDetailsPlainText = text
    targetDetailsPane.setPlainText(text)

  private def updateTargetReferenceStatus(): Unit =
    targetBar.setActiveFilterCount(activeTargetFilterCount)
    val suffix =
      if activeTargetFilterCount == 0 then ""
      else I18n.text("diagnostics.target.status.hidden", allTargetRows.size - targetRows.size)
    targetBar.setStatus(I18n.text("diagnostics.target.status.count", targetRows.size, allTargetRows.size, suffix), busy = false)

  private def activeTargetFilterCount: Int =
    val installedCount = allTargetRows.count(row => row.installed && !row.overwritten)
    val notInstalledCount = allTargetRows.count(_.cleanupCandidate)
    val overwrittenCount = allTargetRows.count(_.overwritten)
    FilterBadgeSupport.selectedAvailable(
      hideInstalledTargetReferences -> (installedCount > 0),
      hideNotInstalledTargetReferences -> (notInstalledCount > 0),
      hideOverwrittenTargetReferences -> (overwrittenCount > 0)
    )

  private def showTargetReferenceFilterPopup(anchor: JComponent): Unit =
    val popup = JPopupMenu()
    popup.setBorder(BorderFactory.createLineBorder(java.awt.Color(0x4f455f)))
    addTargetFilterItem(
      popup,
      anchor,
      label = I18n.text("diagnostics.target.filter.hideCleanInstalled", allTargetRows.count(row => row.installed && !row.overwritten)),
      selected = hideInstalledTargetReferences,
      enabled = allTargetRows.exists(row => row.installed && !row.overwritten),
      tooltipTitle = I18n.text("diagnostics.target.filter.hideCleanInstalled.title"),
      tooltip = I18n.text("diagnostics.target.filter.hideCleanInstalled.tooltip"),
      disabledReason = I18n.text("diagnostics.target.filter.hideCleanInstalled.disabled"),
      update = value => hideInstalledTargetReferences = value
    )
    addTargetFilterItem(
      popup,
      anchor,
      label = I18n.text("diagnostics.target.filter.hideNotInstalled", allTargetRows.count(_.cleanupCandidate)),
      selected = hideNotInstalledTargetReferences,
      enabled = allTargetRows.exists(_.cleanupCandidate),
      tooltipTitle = I18n.text("diagnostics.target.filter.hideNotInstalled.title"),
      tooltip = I18n.text("diagnostics.target.filter.hideNotInstalled.tooltip"),
      disabledReason = I18n.text("diagnostics.target.filter.hideNotInstalled.disabled"),
      update = value => hideNotInstalledTargetReferences = value
    )
    addTargetFilterItem(
      popup,
      anchor,
      label = I18n.text("diagnostics.target.filter.hideOverwritten", allTargetRows.count(_.overwritten)),
      selected = hideOverwrittenTargetReferences,
      enabled = allTargetRows.exists(_.overwritten),
      tooltipTitle = I18n.text("diagnostics.target.filter.hideOverwritten.title"),
      tooltip = I18n.text("diagnostics.target.filter.hideOverwritten.tooltip"),
      disabledReason = I18n.text("diagnostics.target.filter.hideOverwritten.disabled"),
      update = value => hideOverwrittenTargetReferences = value
    )
    popup.addSeparator()
    val clear = JMenuItem(I18n.text("common.clearFilters"))
    clear.setEnabled(hideInstalledTargetReferences || hideNotInstalledTargetReferences || hideOverwrittenTargetReferences)
    clear.setToolTipText(HtmlTooltips.simple(I18n.text("common.clearFilters.title"), I18n.text("common.clearFilters.tooltip")))
    clear.addActionListener { _ =>
      hideInstalledTargetReferences = false
      hideNotInstalledTargetReferences = false
      hideOverwrittenTargetReferences = false
      applyTargetRowProjection()
      notifyPreferencesChanged()
      FilterPopupSupport.reopen(anchor, popup)(showTargetReferenceFilterPopup)
    }
    popup.add(clear)
    popup.show(anchor, 0, anchor.getHeight)

  private def addTargetFilterItem(
      popup: JPopupMenu,
      anchor: JComponent,
      label: String,
      selected: Boolean,
      enabled: Boolean,
      tooltipTitle: String,
      tooltip: String,
      disabledReason: String,
      update: Boolean => Unit
  ): Unit =
    val item = JCheckBox(label, selected)
    item.setOpaque(false)
    item.setForeground(UIManager.getColor("Label.foreground"))
    FilterOptionTooltips.configure(
      item,
      tooltipTitle,
      tooltip,
      enabled = enabled,
      disabledReason = Some(disabledReason)
    )
    item.addActionListener { _ =>
      update(item.isSelected)
      applyTargetRowProjection()
      notifyPreferencesChanged()
      FilterPopupSupport.reopen(anchor, popup)(showTargetReferenceFilterPopup)
    }
    popup.add(item)

  private def targetReferencesPanel(): JComponent =
    val panel = JPanel(BorderLayout())
    panel.setBackground(UIManager.getColor("Table.background"))
    val top = JPanel(BorderLayout())
    top.setOpaque(false)
    top.add(targetReferenceActions(), BorderLayout.NORTH)
    top.add(targetBar, BorderLayout.SOUTH)
    panel.add(top, BorderLayout.NORTH)
    targetDetailsPane.setBackground(UIManager.getColor("TextArea.background"))
    targetDetailsPane.setForeground(UIManager.getColor("TextArea.foreground"))
    targetDetailsPane.setPlainText(targetDetailsPlainText)
    val detailsScroll = AutoHideScrollPane(targetDetailsPane)
    detailsScroll.setPreferredSize(Dimension(160, 140))
    val split = JSplitPane(JSplitPane.VERTICAL_SPLIT, AutoHideScrollPane(targetTable), detailsScroll)
    UiSplitPaneSupport.installThinDetailDivider(split)
    split.setResizeWeight(0.72)
    split.setDividerLocation(patchSourceSplitDefaultDividerLocation)
    targetReferenceSplit = Some(split)
    detailsResizeTracker.remember(split)
    installPatchSourceDividerAlignment(split)
    split.addPropertyChangeListener(JSplitPane.DIVIDER_LOCATION_PROPERTY, _ =>
      val location = split.getDividerLocation
      val resized = detailsResizeTracker.resizedSinceLastCheck(split)
      if location > 0 && !applyingPreferences && !applyingDividerAlignment then
        if !resized then
          userTargetReferenceDividerLocation = Some(location)
          notifyPreferencesChanged()
    )
    panel.add(split, BorderLayout.CENTER)
    section(panel)

  private def targetReferenceActions(): JComponent =
    val actions = JPanel(BorderLayout(8, 0))
    actions.setOpaque(false)
    actions.setBorder(BorderFactory.createEmptyBorder(0, 0, 8, 0))
    val buttons = JPanel(FlowLayout(FlowLayout.LEFT, 8, 0))
    buttons.setOpaque(false)
    buttons.add(analyzeTargetsButton)
    actions.add(buttons, BorderLayout.WEST)
    targetStatusLabel.setHorizontalAlignment(SwingConstants.RIGHT)
    actions.add(targetStatusLabel, BorderLayout.CENTER)
    actions

  private def section(component: JComponent): JComponent =
    val panel = JPanel(BorderLayout())
    panel.setBackground(UIManager.getColor("Table.background"))
    panel.add(component, BorderLayout.CENTER)
    panel

  private def installTooltips(): Unit =
    analyzeTargetsButton.setToolTipText(
      HtmlTooltips.simple(
        I18n.text("diagnostics.target.refreshAnalysis"),
        I18n.text("diagnostics.target.refreshAnalysis.tooltip")
      )
    )
    targetStatusLabel.setToolTipText(
      HtmlTooltips.simple(I18n.text("diagnostics.target.analysisStatus.tooltip.title"), I18n.text("diagnostics.target.analysisStatus.tooltip.text"))
    )
    UiTableSupport.installHeaderTooltips(
      patchTable,
      Vector(
        HtmlTooltips.simple(I18n.text("diagnostics.patchSources.column.file"), I18n.text("diagnostics.patchSources.column.file.tooltip")),
        HtmlTooltips.simple(
          I18n.text("diagnostics.patchSources.column.menuAssignments"),
          I18n.text("diagnostics.patchSources.column.menuAssignments.tooltip")
        ),
        HtmlTooltips.simple(I18n.text("diagnostics.patchSources.column.cohorts"), I18n.text("diagnostics.patchSources.column.cohorts.tooltip")),
        HtmlTooltips.simple(I18n.text("diagnostics.patchSources.column.targets"), I18n.text("diagnostics.patchSources.column.targets.tooltip"))
      )
    )
    UiTableSupport.installHeaderTooltips(
      targetTable,
      Vector(
        HtmlTooltips.simple(I18n.text("diagnostics.target.column.target"), I18n.text("diagnostics.target.column.target.tooltip")),
        HtmlTooltips.simple(I18n.text("diagnostics.target.column.kind"), I18n.text("diagnostics.target.column.kind.tooltip")),
        HtmlTooltips.simple(I18n.text("diagnostics.target.column.status"), I18n.text("diagnostics.target.column.status.tooltip"))
      )
    )

  private def installSectionTooltips(): Unit =
    val tooltips = Vector(
      HtmlTooltips.simple(I18n.text("diagnostics.tab.overview"), I18n.text("diagnostics.tab.overview.tooltip")),
      HtmlTooltips.simple(I18n.text("diagnostics.tab.findings"), I18n.text("diagnostics.tab.findings.tooltip")),
      HtmlTooltips.simple(I18n.text("diagnostics.tab.patchSources"), I18n.text("diagnostics.tab.patchSources.tooltip")),
      HtmlTooltips.simple(I18n.text("diagnostics.tab.targetReferences"), I18n.text("diagnostics.tab.targetReferences.tooltip"))
    )
    tooltips.zipWithIndex.foreach { case (tooltip, index) =>
      tabs.setToolTipTextAt(index, tooltip)
    }
end DiagnosticsPanel

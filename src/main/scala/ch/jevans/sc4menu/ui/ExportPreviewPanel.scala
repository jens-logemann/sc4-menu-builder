package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.ExportFilterPreferences
import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.managed.{
  ManagedChangeKind,
  ManagedChangeRemoval,
  ManagedChangeRemovalPreview,
  ManagedChangeScope,
  ManagedDisplayResourceEdit,
  ManagedGeneratedMenuButton,
  ManagedProjectHealth,
  ManagedProjectHealthIssue,
  ManagedProjectHealthState
}
import ch.jevans.sc4menu.menu.{MenuAssignmentIndex, MenuButtonExportPlan, MenuButtonExportTargetPlan, MenuButtonRef, MenuEntryRef, MenuExportPlan, MenuExportTargetPlan}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.resource.DisplayResourceOwnerKind

import java.awt.{BorderLayout, Color, Component, Cursor, FlowLayout, Font, GridBagConstraints, GridBagLayout, Insets}
import java.awt.event.{KeyEvent, MouseAdapter, MouseEvent}
import java.nio.file.Path
import javax.swing.*
import javax.swing.event.ListSelectionEvent
import javax.swing.table.DefaultTableCellRenderer

final class ExportPreviewPanel(
    onWriteRequested: MenuExportPlan => Unit = _ => (),
    previewManagedChangeRemoval: ManagedChangeRemoval => ManagedChangeRemovalPreview = _ => ManagedChangeRemovalPreview.Empty,
    onRemoveManagedChanges: (ManagedChangeRemoval, String) => Unit = (_, _) => (),
    onRemoveCreatedButton: (MenuButtonRef, String) => Unit = (_, _) => (),
    openFileReference: java.nio.file.Path => Unit = _ => (),
    resolveFileTarget: String => Option[java.nio.file.Path] = _ => None,
    onShowEntriesRequested: Vector[ExportEntryFocus] => Unit = _ => (),
    onShowButtonsInTreeRequested: Vector[ExportButtonFocus] => Unit = _ => (),
    onTurnEntriesIntoAliases: Vector[ExportPreviewRow] => Unit = _ => (),
    openProjectHealth: () => Unit = () => (),
    detailsDividerAlignment: JSplitPane => Option[Int] = _ => None,
    initialFilters: ExportFilterPreferences = ExportFilterPreferences(),
    initialSearchText: String = "",
    initialDetailsDividerLocation: Option[Int] = None,
    onPreferencesChanged: (ExportFilterPreferences, String, Option[Int]) => Unit = (_, _, _) => ()
) extends JPanel(BorderLayout()):
  private val accent = Color(0xae7cf4)
  private val addColor = Color(0x66e0d2)
  private val removeColor = Color(0xff9ca3)
  private val orderColor = Color(0xc69dff)
  private val issueColor = Color(0xffd166)
  private val satisfiedColor = Color(0x9aa3ad)
  private val dangerColor = Color(0xff7f9f)
  private val raised = Color(0x211d2b)
  private val muted = Color(0xa7a0ad)
  private val detailsSplitDefaultDividerLocation = 390
  private val detailsSplitMinimumTableHeight = 180
  private val detailsSplitMinimumDetailsHeight = 120

  private var preview = ExportPreviewModel.Empty
  private var currentPlan: Option[MenuExportPlan] = None
  private var displayedRows = Vector.empty[DisplayedExportPreviewRow]
  private var managedChangeCount = 0
  private var managedHealth = ManagedProjectHealth.Empty
  private var showAdditions = initialFilters.showAdditions
  private var showRemovals = initialFilters.showRemovals
  private var showOrderChanges = initialFilters.showOrderChanges
  private var showResourceEdits = initialFilters.showResourceEdits
  private var showIssues = initialFilters.showIssues
  private var showSatisfied = initialFilters.showSatisfied
  private var detailsSplit: Option[JSplitPane] = None
  private var userDetailsDividerLocation = initialDetailsDividerLocation
  private var applyingPreferences = false
  private var applyingDividerAlignment = false
  private val detailsResizeTracker = SplitPaneResizeTracker()

  private final case class ExportRemovalTarget(
      label: String,
      scopeLabel: String,
      scope: Option[ManagedChangeScope] = None,
      entries: Vector[MenuEntryRef] = Vector.empty,
      createdButton: Option[(MenuButtonRef, String)] = None
  )

  private val searchBar = SearchFilterBar(
    placeholder = I18n.text("export.search.placeholder"),
    initialStatus = I18n.text("export.status.noPendingDbpfChanges"),
    onSearchChanged = () => {
      refreshRows(selectFirst = false)
      notifyPreferencesChanged()
    },
    onFiltersRequested = anchor => showFilterPopup(anchor),
    searchTooltip = Some(
      HtmlTooltips.simple(
        I18n.text("export.search.tooltip.title"),
        I18n.text("export.search.tooltip.text")
      )
    ),
    filterTooltip = Some(
      HtmlTooltips.simple(
        I18n.text("export.filters.tooltip.title"),
        I18n.text("export.filters.tooltip.text")
      )
    )
  )
  private val targetBadge = metricLabel(I18n.text("export.metric.pending"), accent)
  private val managedBadge = metricLabel(I18n.text("export.metric.managed"), muted)
  private val stateBadge = stateMetricButton(I18n.text("export.metric.state"), muted)
  private val satisfiedBadge = metricButton(exportMetricLabel(ExportMetricFilter.Satisfied), satisfiedColor, ExportMetricFilter.Satisfied)
  private val addBadge = metricButton(exportMetricLabel(ExportMetricFilter.Additions), addColor, ExportMetricFilter.Additions)
  private val removeBadge = metricButton(exportMetricLabel(ExportMetricFilter.Removals), removeColor, ExportMetricFilter.Removals)
  private val orderBadge = metricButton(exportMetricLabel(ExportMetricFilter.OrderChanges), orderColor, ExportMetricFilter.OrderChanges)
  private val resourceBadge = metricButton(exportMetricLabel(ExportMetricFilter.ResourceEdits), accent, ExportMetricFilter.ResourceEdits)
  private val issueBadge = metricButton(exportMetricLabel(ExportMetricFilter.Issues), issueColor, ExportMetricFilter.Issues)
  private val writeButton = JButton(I18n.text("export.writeDbpf"))
  private val tableModel =
    UiTableSupport.readOnlyTableModel(exportColumnLabels.toArray[AnyRef])
  private val table = new JTable(tableModel):
    override def getToolTipText(event: MouseEvent): String =
      exportTableToolTip(event).orNull
  private val detailsArea = RichDetailsPane(openFileReference, resolveFileTarget)

  setBackground(UIManager.getColor("Table.background"))
  searchBar.installFindShortcut(this)
  add(headerPanel(), BorderLayout.NORTH)
  add(bodyPanel(), BorderLayout.CENTER)
  applyPreferences(initialFilters, initialSearchText, initialDetailsDividerLocation)
  refreshLocalizedTexts()
  updateMetrics()

  def refreshLocalizedTexts(): Unit =
    searchBar.setTexts(
      I18n.text("export.search.placeholder"),
      searchTooltip = Some(HtmlTooltips.simple(I18n.text("export.search.tooltip.title"), I18n.text("export.search.tooltip.text"))),
      filterTooltip = Some(HtmlTooltips.simple(I18n.text("export.filters.tooltip.title"), I18n.text("export.filters.tooltip.text")))
    )
    writeButton.setText(I18n.text("export.writeDbpf"))
    writeButton.setToolTipText(
      HtmlTooltips.simple(
        I18n.text("export.writeDbpf.tooltip.title"),
        I18n.text("export.writeDbpf.tooltip.text")
      )
    )
    tableModel.setColumnIdentifiers(exportColumnLabels.toArray[AnyRef])
    configureTableColumns()
    updateMetrics()

  def setPlan(
      plan: MenuExportPlan,
      entryLabel: MenuEntryRef => String,
      parentLabel: String => String,
      intentLabels: MenuExportTargetPlan => Vector[String] = _ => Vector.empty,
      unmanagedBase: Option[MenuAssignmentIndex] = None,
      resourceEdits: Vector[ManagedDisplayResourceEdit] = Vector.empty,
      generatedButtons: Vector[ManagedGeneratedMenuButton] = Vector.empty,
      managedChangeCount: Int = 0,
      managedHealth: ManagedProjectHealth = ManagedProjectHealth.Empty,
      buttonPlan: MenuButtonExportPlan = MenuButtonExportPlan.Empty,
      buttonLabel: MenuButtonExportTargetPlan => String = target => target.buttonId.getOrElse(target.targetTgi.display)
  ): Unit =
    setPreview(
      ExportPreviewModel.fromPlan(plan, entryLabel, parentLabel, intentLabels, unmanagedBase, resourceEdits, generatedButtons, managedHealth, buttonPlan, buttonLabel),
      plan,
      managedChangeCount,
      managedHealth
    )

  def setPreview(
      nextPreview: ExportPreviewModel,
      plan: MenuExportPlan,
      managedChangeCount: Int = 0,
      managedHealth: ManagedProjectHealth = ManagedProjectHealth.Empty
  ): Unit =
    preview = nextPreview
    if preview.stats.satisfiedTargets == 0 then showSatisfied = false
    currentPlan = Some(plan)
    this.managedChangeCount = managedChangeCount
    this.managedHealth = managedHealth
    updateMetrics()
    refreshRows(selectFirst = true)

  def refreshEntryLabels(entryLabel: MenuEntryRef => String): Unit =
    if preview.rows.nonEmpty then
      val viewport = TableViewportPreserver.capture(table, displayedRowKeys)
      val selection = TableSelectionPreserver.capture(table, displayedRowKeys)
      preview = preview.withEntryLabels(entryLabel)
      refreshRows(selectFirst = false)
      TableSelectionPreserver.restoreLater(table, selection, displayedRowKeys)
      TableViewportPreserver.restoreLater(table, viewport, displayedRowKeys)

  def clear(): Unit =
    preview = ExportPreviewModel.Empty
    currentPlan = None
    displayedRows = Vector.empty
    managedChangeCount = 0
    managedHealth = ManagedProjectHealth.Empty
    UiTableSupport.replaceRows(tableModel, Vector.empty)
    searchBar.setStatus(I18n.text("export.status.noMenuData"), busy = false)
    setDetails(ExportPreviewDetailsText.empty(managedHealth))
    updateMetrics()

  def setStatus(text: String, busy: Boolean): Unit =
    searchBar.setStatus(text, busy)

  def requestTableFocus(): Unit =
    table.requestFocusInWindow()

  def selectAllVisibleRows(): Unit =
    TableSelectionActions.selectAll(table)

  def realignDetailsDivider(): Unit =
    detailsSplit.foreach { split =>
      SplitPaneAlignmentSupport.realign(
        split,
        detailsDividerLocation,
        detailsSplitDefaultDividerLocation,
        detailsSplitMinimumTableHeight,
        detailsSplitMinimumDetailsHeight,
        applyDividerLocation = applyAlignedDetailsDividerLocation
      )
    }

  def currentPreferences: (ExportFilterPreferences, String, Option[Int]) =
    (currentFilters, searchBar.searchText, currentDetailsDividerLocation)

  private[ui] def metricTexts: Vector[String] =
    Vector(
      targetBadge.getText,
      managedBadge.getText,
      satisfiedBadge.getText,
      stateBadge.getText,
      addBadge.getText,
      removeBadge.getText,
      orderBadge.getText,
      resourceBadge.getText,
      issueBadge.getText
    )

  private[ui] def activateMetricFilter(filter: ExportMetricFilter): Unit =
    applyMetricFilter(filter)

  private[ui] def resetFiltersForTest(): Unit =
    updateFilters {
      resetMetricFilters()
    }

  private[ui] def clearFiltersForTest(): Unit =
    updateFilters {
      clearMetricFilters()
    }

  private[ui] def visibleRowCount: Int =
    tableModel.getRowCount

  private[ui] def visibleEntryLabels: Vector[String] =
    displayedRows.map(_.entryLabel)

  private[ui] def hasPendingWork: Boolean =
    preview.stats.changedTargets > 0 || preview.stats.resourceEdits > 0 || managedHealth.canRebuildOutput

  private[ui] def firstStateCellRenderedText: Option[String] =
    Option.when(table.getRowCount > 0) {
      val value = tableModel.getValueAt(0, 0)
      val component = table
        .getCellRenderer(0, 0)
        .getTableCellRendererComponent(table, value, false, false, 0, 0)
        .asInstanceOf[JLabel]
      component.getText
    }

  private[ui] def visibleEntryFocusTargets: Vector[ExportEntryFocus] =
    displayedRows.flatMap(_.entryFocus)

  private[ui] def visibleEntriesForLabelResolution: Vector[MenuEntryRef] =
    visibleEntryFocusTargets.flatMap(_.entry).distinct

  private[ui] def currentPlanForLabelResolution: Option[MenuExportPlan] =
    currentPlan

  private[ui] def visibleButtonFocusTargets: Vector[ExportButtonFocus] =
    displayedRows.flatMap(_.buttonFocus)

  private[ui] def metricFilterEnabled(filter: ExportMetricFilter): Boolean =
    metricButtonFor(filter).isEnabled

  private[ui] def stateMetricTooltipText: String =
    stateBadge.getToolTipText

  private[ui] def activateStateMetric(): Unit =
    stateBadge.doClick()

  private[ui] def contextMenuTopLevelTextsForVisibleRow(row: Int): Vector[String] =
    if row >= 0 && row < table.getRowCount then table.setRowSelectionInterval(row, row)
    val menu = managedContextMenu()
    (0 until menu.getComponentCount).toVector.map(menu.getComponent).collect {
      case item: JMenuItem => item.getText
    }

  private[ui] def selectVisibleRowForTests(row: Int): Unit =
    if row >= 0 && row < table.getRowCount then table.setRowSelectionInterval(row, row)

  private[ui] def triggerDeleteActionForTests(): Unit =
    val actionName = table.getInputMap(JComponent.WHEN_ANCESTOR_OF_FOCUSED_COMPONENT)
      .get(KeyStroke.getKeyStroke(KeyEvent.VK_DELETE, 0))
    Option(actionName)
      .flatMap(name => Option(table.getActionMap.get(name)))
      .foreach(_.actionPerformed(java.awt.event.ActionEvent(table, java.awt.event.ActionEvent.ACTION_PERFORMED, "delete")))

  private[ui] def triggerWriteActionForTests(): Unit =
    writeButton.doClick()

  private[ui] def hasDeleteKeyBindingForTests: Boolean =
    table.getInputMap(JComponent.WHEN_ANCESTOR_OF_FOCUSED_COMPONENT)
      .get(KeyStroke.getKeyStroke(KeyEvent.VK_DELETE, 0)) == "remove-selected-export-row"

  private[ui] def currentFilterCounts: ExportFilterCounts =
    exportFilterCounts

  private[ui] def currentFilterButtonText: String =
    searchBar.filterButton.getText

  def applyPreferences(filters: ExportFilterPreferences, searchText: String, detailsDividerLocation: Option[Int]): Unit =
    applyingPreferences = true
    try
      showAdditions = filters.showAdditions
      showRemovals = filters.showRemovals
      showOrderChanges = filters.showOrderChanges
      showResourceEdits = filters.showResourceEdits
      showIssues = filters.showIssues
      showSatisfied = filters.showSatisfied
      userDetailsDividerLocation = detailsDividerLocation
      searchBar.setSearchText(searchText)
      detailsSplit.foreach { split =>
        applyAlignedDetailsDividerLocation(split, preferredDetailsDividerLocation(split, detailsDividerLocation))
      }
      refreshRows(selectFirst = false)
      updateMetrics()
    finally applyingPreferences = false

  private def headerPanel(): JComponent =
    val panel = JPanel(BorderLayout())
    panel.setBackground(UIManager.getColor("Table.background"))
    panel.add(searchBar, BorderLayout.NORTH)

    val primaryMetrics = metricPanel(Vector(targetBadge, managedBadge, satisfiedBadge, stateBadge), bottomInset = 2)
    val secondaryMetrics = metricPanel(Vector(addBadge, removeBadge, orderBadge, resourceBadge, issueBadge), bottomInset = 8)

    writeButton.setToolTipText(
      HtmlTooltips.simple(
        I18n.text("export.writeDbpf.tooltip.title"),
        I18n.text("export.writeDbpf.tooltip.text")
      )
    )
    writeButton.addActionListener(_ => currentPlan.foreach(onWriteRequested))
    val actions = JPanel(FlowLayout(FlowLayout.RIGHT, 8, 2))
    actions.setBorder(BorderFactory.createEmptyBorder(0, 8, 2, 8))
    actions.setBackground(UIManager.getColor("Table.background"))
    actions.add(writeButton)

    val bottom = JPanel(BorderLayout())
    bottom.setBackground(UIManager.getColor("Table.background"))
    val primaryRow = JPanel(GridBagLayout())
    primaryRow.setBackground(UIManager.getColor("Table.background"))
    val c = GridBagConstraints()
    c.gridx = 0
    c.gridy = 0
    c.weightx = 1.0
    c.fill = GridBagConstraints.HORIZONTAL
    c.anchor = GridBagConstraints.WEST
    primaryRow.add(primaryMetrics, c)
    c.gridx = 1
    c.weightx = 0.0
    c.fill = GridBagConstraints.NONE
    c.anchor = GridBagConstraints.EAST
    primaryRow.add(actions, c)
    bottom.add(primaryRow, BorderLayout.NORTH)
    bottom.add(secondaryMetrics, BorderLayout.SOUTH)
    panel.add(bottom, BorderLayout.SOUTH)
    panel

  private def bodyPanel(): JComponent =
    UiTableSupport.configureDarkTable(table)
    table.setSelectionMode(ListSelectionModel.MULTIPLE_INTERVAL_SELECTION)
    table.setRowHeight(34)
    configureTableColumns()
    table.getSelectionModel.addListSelectionListener((event: ListSelectionEvent) =>
      if !event.getValueIsAdjusting then updateDetails()
    )
    installContextMenu()
    installDeleteKey()
    UiDialogSupport.setAccessible(
      table,
      I18n.text("export.table.accessible.name"),
      I18n.text("export.table.accessible.description")
    )

    detailsArea.setBackground(UIManager.getColor("TextArea.background"))
    detailsArea.setForeground(UIManager.getColor("TextArea.foreground"))

    val split = JSplitPane(JSplitPane.VERTICAL_SPLIT, AutoHideScrollPane(table), AutoHideScrollPane(detailsArea))
    UiSplitPaneSupport.installThinDetailDivider(split)
    split.setResizeWeight(0.68)
    split.setDividerLocation(detailsSplitDefaultDividerLocation)
    detailsSplit = Some(split)
    detailsResizeTracker.remember(split)
    SplitPaneAlignmentSupport.install(
      split,
      detailsDividerLocation,
      detailsSplitDefaultDividerLocation,
      detailsSplitMinimumTableHeight,
      detailsSplitMinimumDetailsHeight,
      applyDividerLocation = applyAlignedDetailsDividerLocation
    )
    split.addPropertyChangeListener(JSplitPane.DIVIDER_LOCATION_PROPERTY, _ =>
      val location = split.getDividerLocation
      val resized = detailsResizeTracker.resizedSinceLastCheck(split)
      if location > 0 && !applyingPreferences && !applyingDividerAlignment then
        if !resized then
          userDetailsDividerLocation = Some(location)
          notifyPreferencesChanged()
    )
    split

  private def detailsDividerLocation(split: JSplitPane): Option[Int] =
    detailsDividerAlignment(split).orElse(userDetailsDividerLocation)

  private def applyAlignedDetailsDividerLocation(split: JSplitPane, location: Int): Unit =
    applyingDividerAlignment = true
    try split.setDividerLocation(location)
    finally applyingDividerAlignment = false

  private def preferredDetailsDividerLocation(split: JSplitPane, savedLocation: Option[Int]): Int =
    val liveAlignment =
      Option.when(split.isShowing)(detailsDividerAlignment(split)).flatten
    liveAlignment
      .orElse(savedLocation)
      .getOrElse(detailsSplitDefaultDividerLocation)

  private def showFilterPopup(anchor: JComponent): Unit =
    val popup = JPopupMenu()
    popup.setBorder(BorderFactory.createLineBorder(Color(0x4f455f)))
    val content = JPanel(GridBagLayout())
    content.setBackground(UIManager.getColor("Panel.background"))
    content.setBorder(BorderFactory.createEmptyBorder(12, 12, 10, 12))

    val counts = exportFilterCounts
    val addCount = counts.additions
    val removeCount = counts.removals
    val orderCount = counts.orderChanges
    val resourceCount = counts.resourceEdits
    val issueCount = counts.issues
    val satisfiedCount = counts.satisfied
    val filters =
      Vector(
        Option.when(addCount > 0 || !showAdditions)(filterCheckBox(I18n.text("export.filter.showAdditions", addCount), ExportMetricFilter.Additions, showAdditions, enabled = true) { selected =>
          updateFilters {
            setMetricFilterIncluded(ExportMetricFilter.Additions, selected)
          }
          FilterPopupSupport.reopen(anchor, popup)(showFilterPopup)
        }),
        Option.when(removeCount > 0 || !showRemovals)(filterCheckBox(I18n.text("export.filter.showUnassignments", removeCount), ExportMetricFilter.Removals, showRemovals, enabled = true) { selected =>
          updateFilters {
            setMetricFilterIncluded(ExportMetricFilter.Removals, selected)
          }
          FilterPopupSupport.reopen(anchor, popup)(showFilterPopup)
        }),
        Option.when(orderCount > 0 || !showOrderChanges)(filterCheckBox(I18n.text("export.filter.showOrderChanges", orderCount), ExportMetricFilter.OrderChanges, showOrderChanges, enabled = true) { selected =>
          updateFilters {
            setMetricFilterIncluded(ExportMetricFilter.OrderChanges, selected)
          }
          FilterPopupSupport.reopen(anchor, popup)(showFilterPopup)
        }),
        Option.when(resourceCount > 0 || !showResourceEdits)(filterCheckBox(I18n.text("export.filter.showDisplayResourceEdits", resourceCount), ExportMetricFilter.ResourceEdits, showResourceEdits, enabled = true) { selected =>
          updateFilters {
            setMetricFilterIncluded(ExportMetricFilter.ResourceEdits, selected)
          }
          FilterPopupSupport.reopen(anchor, popup)(showFilterPopup)
        }),
        Option.when(issueCount > 0 || !showIssues)(filterCheckBox(I18n.text("export.filter.showIssues", issueCount), ExportMetricFilter.Issues, showIssues, enabled = true) { selected =>
          updateFilters {
            setMetricFilterIncluded(ExportMetricFilter.Issues, selected)
          }
          FilterPopupSupport.reopen(anchor, popup)(showFilterPopup)
        }),
        Option.when(satisfiedCount > 0 || showSatisfied)(filterCheckBox(I18n.text("export.filter.showSatisfied", satisfiedCount), ExportMetricFilter.Satisfied, showSatisfied, enabled = true) { selected =>
          updateFilters {
            setMetricFilterIncluded(ExportMetricFilter.Satisfied, selected)
          }
          FilterPopupSupport.reopen(anchor, popup)(showFilterPopup)
        })
      ).flatten

    val reset = JButton(I18n.text("common.resetFilters"))
    reset.setToolTipText(HtmlTooltips.simple(I18n.text("export.filter.reset.tooltip.title"), I18n.text("export.filter.reset.tooltip.text")))
    reset.addActionListener { _ =>
      updateFilters {
        resetMetricFilters()
      }
      FilterPopupSupport.reopen(anchor, popup)(showFilterPopup)
    }
    val clearFilters = JButton(I18n.text("common.clearFilters"))
    clearFilters.setToolTipText(HtmlTooltips.simple(I18n.text("common.clearFilters.title"), I18n.text("common.clearFilters.tooltip")))
    clearFilters.addActionListener { _ =>
      updateFilters {
        clearMetricFilters()
      }
      FilterPopupSupport.reopen(anchor, popup)(showFilterPopup)
    }

    val c = GridBagConstraints()
    c.gridx = 0
    c.gridy = 0
    c.anchor = GridBagConstraints.WEST
    c.insets = Insets(0, 0, 8, 0)
    content.add(sectionLabel(I18n.text("export.filter.section")), c)
    if filters.isEmpty then
      c.gridy += 1
      c.insets = Insets(1, 0, 1, 0)
      val empty = JLabel(I18n.text("common.noFiltersAvailable"))
      empty.setForeground(UIManager.getColor("Label.disabledForeground"))
      content.add(empty, c)
    else
      filters.foreach { checkbox =>
        c.gridy += 1
        c.insets = Insets(1, 0, 1, 0)
        content.add(checkbox, c)
      }
    c.gridy += 1
    c.insets = Insets(10, 0, 0, 0)
    c.fill = GridBagConstraints.HORIZONTAL
    content.add(reset, c)
    c.gridy += 1
    c.insets = Insets(6, 0, 0, 0)
    content.add(clearFilters, c)

    popup.add(content)
    popup.show(anchor, 0, anchor.getHeight + 4)

  private def filterCheckBox(label: String, filter: ExportMetricFilter, selected: Boolean, enabled: Boolean)(onChange: Boolean => Unit): JCheckBox =
    val checkbox = JCheckBox(label)
    checkbox.setOpaque(false)
    checkbox.setForeground(UIManager.getColor("CheckBox.foreground"))
    checkbox.setSelected(selected)
    checkbox.setEnabled(enabled)
    checkbox.setToolTipText(exportFilterTooltip(label, filter))
    checkbox.addActionListener(_ => onChange(checkbox.isSelected))
    checkbox

  private def currentFilters: ExportFilterPreferences =
    ExportFilterPreferences(
      showAdditions = showAdditions,
      showRemovals = showRemovals,
      showOrderChanges = showOrderChanges,
      showResourceEdits = showResourceEdits,
      showIssues = showIssues,
      showSatisfied = showSatisfied
    )

  private def currentDetailsDividerLocation: Option[Int] =
    detailsSplit.map(_.getDividerLocation).filter(_ > 0)

  private def updateFilters(change: => Unit): Unit =
    change
    refreshRows(selectFirst = false)
    updateMetrics()
    notifyPreferencesChanged()

  private def applyMetricFilter(filter: ExportMetricFilter): Unit =
    updateFilters {
      showOnlyMetricFilter(filter)
    }

  private def setMetricFilterIncluded(filter: ExportMetricFilter, included: Boolean): Unit =
    filter match
      case ExportMetricFilter.Satisfied    => showSatisfied = included
      case ExportMetricFilter.Additions    => showAdditions = included
      case ExportMetricFilter.Removals     => showRemovals = included
      case ExportMetricFilter.OrderChanges => showOrderChanges = included
      case ExportMetricFilter.ResourceEdits => showResourceEdits = included
      case ExportMetricFilter.Issues       => showIssues = included

  private def showOnlyMetricFilter(filter: ExportMetricFilter): Unit =
    ExportMetricFilter.values.foreach(setMetricFilterIncluded(_, included = false))
    setMetricFilterIncluded(filter, included = true)

  private def resetMetricFilters(): Unit =
    ExportMetricFilter.values.foreach(setMetricFilterIncluded(_, included = true))
    showSatisfied = false

  private def clearMetricFilters(): Unit =
    ExportMetricFilter.values.foreach(setMetricFilterIncluded(_, included = true))

  private def isMetricFilterActive(filter: ExportMetricFilter): Boolean =
    filter match
      case ExportMetricFilter.Satisfied =>
        !showAdditions && !showRemovals && !showOrderChanges && !showResourceEdits && !showIssues && showSatisfied
      case ExportMetricFilter.Additions =>
        showAdditions && !showRemovals && !showOrderChanges && !showResourceEdits && !showIssues && !showSatisfied
      case ExportMetricFilter.Removals =>
        !showAdditions && showRemovals && !showOrderChanges && !showResourceEdits && !showIssues && !showSatisfied
      case ExportMetricFilter.OrderChanges =>
        !showAdditions && !showRemovals && showOrderChanges && !showResourceEdits && !showIssues && !showSatisfied
      case ExportMetricFilter.ResourceEdits =>
        !showAdditions && !showRemovals && !showOrderChanges && showResourceEdits && !showIssues && !showSatisfied
      case ExportMetricFilter.Issues =>
        !showAdditions && !showRemovals && !showOrderChanges && !showResourceEdits && showIssues && !showSatisfied

  private def notifyPreferencesChanged(): Unit =
    if !applyingPreferences then
      onPreferencesChanged(currentFilters, searchBar.searchText, currentDetailsDividerLocation)

  private def exportFilterTooltip(label: String, filter: ExportMetricFilter): String =
    HtmlTooltips.simple(label, I18n.text("export.filter.tooltip.counted", metricFilterDescription(filter)))

  private def sectionLabel(text: String): JLabel =
    val label = JLabel(text)
    label.setForeground(UIManager.getColor("Label.foreground"))
    label.setFont(label.getFont.deriveFont(Font.BOLD))
    label

  private def refreshRows(selectFirst: Boolean): Unit =
    val query = SearchTextQuery.fromUserInput(searchBar.searchText)
    def matchesQuery(row: DisplayedExportPreviewRow): Boolean =
      query.matchesNormalized(row.searchText)
    def matchesFilters(row: DisplayedExportPreviewRow): Boolean =
      if row.isSatisfied then showSatisfied
      else
        Vector(
          showAdditions && row.hasAddition,
          showRemovals && row.hasRemoval,
          showOrderChanges && row.hasOrderChange,
          showResourceEdits && row.hasResourceEdit,
          showIssues && row.hasIssue
        ).exists(identity)

    val allRows = allPreviewRows
    displayedRows = allRows.filter(row => matchesQuery(row) && matchesFilters(row))
    UiTableSupport.replaceRows(
      tableModel,
      displayedRows.map(row =>
        Array[AnyRef](
          row,
          row.intentLabel,
          row.entryLabel,
          row.unmanagedLocationLabel,
          row.managedLocationLabel,
          row.notesLabel
        )
      )
    )
    val counts = exportFilterCounts
    val activeFilterCount =
      FilterBadgeSupport.selectedAvailable(
        showAdditions -> (counts.additions > 0 || !showAdditions),
        showRemovals -> (counts.removals > 0 || !showRemovals),
        showOrderChanges -> (counts.orderChanges > 0 || !showOrderChanges),
        showResourceEdits -> (counts.resourceEdits > 0 || !showResourceEdits),
        showIssues -> (counts.issues > 0 || !showIssues),
        showSatisfied -> (counts.satisfied > 0 || showSatisfied)
      )
    searchBar.setActiveFilterCount(activeFilterCount)
    val status =
      if allRows.isEmpty then I18n.text("export.status.noRows")
      else I18n.text("export.status.rowsShown", displayedRows.size, allRows.size)
    searchBar.setStatus(status, busy = false)
    if selectFirst && displayedRows.nonEmpty then table.setRowSelectionInterval(0, 0)
    else updateDetails()

  private def displayedRowKeys: Vector[String] =
    displayedRows.map(_.stableKey)

  private def exportTableToolTip(event: MouseEvent): Option[String] =
    val viewRow = table.rowAtPoint(event.getPoint)
    if viewRow < 0 then None
    else
      val modelRow = table.convertRowIndexToModel(viewRow)
      displayedRows.lift(modelRow).map(exportRowToolTip)

  private def exportRowToolTip(row: DisplayedExportPreviewRow): String =
    HtmlTooltips.rich(
      title = row.entryLabel,
      paragraphs = Vector(row.intentLabel),
      facts = Vector(
        I18n.text("export.column.state") -> row.stateLabel,
        I18n.text("export.column.unmanagedLocation") -> row.unmanagedLocationLabel,
        I18n.text("export.column.managedLocation") -> row.managedLocationLabel,
        I18n.text("export.column.notes") -> row.notesLabel
      ),
      notes = Vector(
        if row.isSatisfied then I18n.text("export.tooltip.row.satisfied")
        else I18n.text("export.tooltip.row.pending")
      )
    )

  private def updateMetrics(): Unit =
    val stats = preview.stats
    targetBadge.setText(I18n.text("export.metric.value", I18n.text("export.metric.pending"), stats.changedTargets))
    managedBadge.setText(I18n.text("export.metric.value", I18n.text("export.metric.managed"), stats.managedRows))
    stateBadge.setText(I18n.text("export.metric.stateValue", I18n.text("export.metric.state"), managedHealth.summaryLabel))
    val stateAction = stateMetricActionAvailable
    styleMetricChip(stateBadge, stateColor(managedHealth.state), active = false)
    stateBadge.setCursor(Cursor.getPredefinedCursor(if stateAction then Cursor.HAND_CURSOR else Cursor.DEFAULT_CURSOR))
    satisfiedBadge.setText(I18n.text("export.metric.value", exportMetricLabel(ExportMetricFilter.Satisfied), stats.satisfiedTargets))
    addBadge.setText(I18n.text("export.metric.value", exportMetricLabel(ExportMetricFilter.Additions), stats.addedAssignments))
    removeBadge.setText(I18n.text("export.metric.value", exportMetricLabel(ExportMetricFilter.Removals), stats.removedAssignments))
    orderBadge.setText(I18n.text("export.metric.value", exportMetricLabel(ExportMetricFilter.OrderChanges), stats.orderHints))
    resourceBadge.setText(I18n.text("export.metric.value", exportMetricLabel(ExportMetricFilter.ResourceEdits), stats.resourceEdits))
    val issueCount = exportFilterCounts.issues
    issueBadge.setText(I18n.text("export.metric.value", exportMetricLabel(ExportMetricFilter.Issues), issueCount))
    issueBadge.setForeground(if issueCount > 0 then issueColor else muted)
    targetBadge.setToolTipText(HtmlTooltips.simple(I18n.text("export.metric.pending"), I18n.text("export.metric.pending.tooltip")))
    managedBadge.setToolTipText(HtmlTooltips.simple(I18n.text("export.metric.managed"), I18n.text("export.metric.managed.tooltip")))
    stateBadge.setToolTipText(stateMetricTooltip)
    UiDialogSupport.setAccessible(stateBadge, I18n.text("export.metric.state"), stateMetricAccessibleDescription)
    updateMetricButton(satisfiedBadge, ExportMetricFilter.Satisfied, satisfiedColor, stats.satisfiedTargets)
    updateMetricButton(addBadge, ExportMetricFilter.Additions, addColor, stats.addedAssignments)
    updateMetricButton(removeBadge, ExportMetricFilter.Removals, removeColor, stats.removedAssignments)
    updateMetricButton(orderBadge, ExportMetricFilter.OrderChanges, orderColor, stats.orderHints)
    updateMetricButton(resourceBadge, ExportMetricFilter.ResourceEdits, accent, stats.resourceEdits)
    updateMetricButton(issueBadge, ExportMetricFilter.Issues, if issueCount > 0 then issueColor else muted, issueCount)
    writeButton.setEnabled(stats.changedTargets > 0 || stats.resourceEdits > 0 || managedHealth.canRebuildOutput)

  private def updateMetricButton(button: JButton, filter: ExportMetricFilter, color: Color, count: Int): Unit =
    val active = isMetricFilterActive(filter)
    button.setEnabled(count > 0)
    styleMetricChip(button, color, active)
    button.setToolTipText(
      HtmlTooltips.simple(
        button.getAccessibleContext.getAccessibleName,
        I18n.text("export.filter.tooltip.counted", metricFilterDescription(filter))
      )
    )

  private def installContextMenu(): Unit =
    table.addMouseListener(new MouseAdapter:
      override def mousePressed(event: MouseEvent): Unit = showPopup(event)
      override def mouseReleased(event: MouseEvent): Unit = showPopup(event)

      private def showPopup(event: MouseEvent): Unit =
        if event.isPopupTrigger then
          val row = table.rowAtPoint(event.getPoint)
          if row >= 0 && !table.isRowSelected(row) then table.setRowSelectionInterval(row, row)
          managedContextMenu().show(table, event.getX, event.getY)
    )
    UiDialogSupport.bindContextMenuKey(table)(showKeyboardContextMenu())

  private def installDeleteKey(): Unit =
    val actionName = "remove-selected-export-row"
    table.getInputMap(JComponent.WHEN_ANCESTOR_OF_FOCUSED_COMPONENT).put(KeyStroke.getKeyStroke(KeyEvent.VK_DELETE, 0), actionName)
    table.getInputMap(JComponent.WHEN_ANCESTOR_OF_FOCUSED_COMPONENT).put(KeyStroke.getKeyStroke(KeyEvent.VK_BACK_SPACE, 0), actionName)
    table.getActionMap.put(
      actionName,
      new AbstractAction:
        override def actionPerformed(event: java.awt.event.ActionEvent): Unit =
          removeSelectedRowsFromShortcut()
    )

  private def showKeyboardContextMenu(): Unit =
    if table.getSelectedRow < 0 && table.getRowCount > 0 then table.setRowSelectionInterval(0, 0)
    val row = table.getSelectedRow
    val rect =
      if row >= 0 then table.getCellRect(row, 0, true)
      else java.awt.Rectangle(8, 8, 1, 1)
    managedContextMenu().show(table, rect.x + 24, rect.y + rect.height / 2)

  private def managedContextMenu(): JPopupMenu =
    val menu = JPopupMenu()
    val rows = selectedRows
    addMenuGroup(menu, entryFocusMenuItems(rows))
    addMenuGroup(menu, buttonFocusMenuItems(rows))
    addMenuGroup(menu, entryAliasMenuItems(rows))
    addMenuGroup(menu, TableSelectionActions.nonEmptyMenuItems(table))
    addMenuGroup(menu, fileNavigationMenuItems(rows))
    if managedChangeCount <= 0 then
      if menu.getComponentCount == 0 then
        menu.add(UiShortcuts.menuItem(I18n.text("export.context.noManagedChanges"), None, enabled = false)(()))
    else
      addManagedRemovalGroups(menu, rows)
    menu

  private def addManagedRemovalGroups(menu: JPopupMenu, rows: Vector[DisplayedExportPreviewRow]): Unit =
    val scopedMenus = selectedRemovalTargets(rows).flatMap(removalMenuForTarget)
    val wholeMenu =
      if wholeGameRemovalDuplicatesSelectedScope(rows) then None
      else
        removalScopeMenu(
          I18n.text("export.context.removeWholeGame"),
          ManagedChangeScope.WholeGame,
          I18n.text("export.context.wholeGameScope")
        )
    if scopedMenus.isEmpty && wholeMenu.isEmpty then
      addMenuGroup(menu, Vector(UiShortcuts.menuItem(I18n.text("export.context.noMatchingManagedChanges"), None, enabled = false)(())))
    else
      addMenuGroup(menu, scopedMenus)
      addMenuGroup(menu, wholeMenu.toVector)

  private def addMenuGroup(menu: JPopupMenu, items: Vector[JMenuItem]): Unit =
    if items.nonEmpty then
      if menu.getComponentCount > 0 then menu.addSeparator()
      items.foreach(menu.add)

  private def removeSelectedRowsFromShortcut(): Unit =
    val selectedTarget =
      selectedRemovalTargets(selectedRows).flatMap { target =>
        removalOptionsForTarget(target).collectFirst {
          case option if option.removal.kinds != ManagedChangeKind.All => target -> option
        }
      }.headOption
    selectedTarget.foreach { case (target, option) => executeRemovalOption(target, option) }

  private def selectedRemovalTargets(rows: Vector[DisplayedExportPreviewRow]): Vector[ExportRemovalTarget] =
    rows match
      case Vector(DisplayedExportPreviewRow.Menu(selected)) =>
        Vector(ExportRemovalTarget(
          label = I18n.text("export.context.removeEntry"),
          scopeLabel = selected.entryLabel,
          scope = Some(ManagedChangeScope.Entry(selected.target.key.entry))
        ))
      case Vector(DisplayedExportPreviewRow.Button(selected)) =>
        Vector(ExportRemovalTarget(
          label = I18n.text("export.context.removeButton"),
          scopeLabel = selected.buttonLabel,
          scope = Some(ManagedChangeScope.MenuButton(selected.target.button))
        ))
      case Vector(DisplayedExportPreviewRow.GeneratedButton(selected)) =>
        val buttonRef = MenuButtonRef(selected.generated.button.entryTgi)
        Vector(ExportRemovalTarget(
          label = I18n.text("export.context.removeButton"),
          scopeLabel = selected.entryLabel,
          scope = Some(ManagedChangeScope.MenuButton(buttonRef)),
          createdButton = Some(buttonRef -> selected.entryLabel)
        ))
      case Vector(DisplayedExportPreviewRow.Resource(selected)) =>
        Vector(ExportRemovalTarget(
          label = I18n.text("export.context.removeDisplayResource"),
          scopeLabel = selected.entryLabel,
          scope = Some(ManagedChangeScope.ResourceTarget(selected.edit.target))
        ))
      case Vector(DisplayedExportPreviewRow.HealthIssue(_)) =>
        Vector.empty
      case many =>
        val menuRows = many.collect { case DisplayedExportPreviewRow.Menu(row) => row }
        if many.size > 1 && menuRows.size == many.size then
          val entries = menuRows.map(_.target.key.entry)
          Vector(ExportRemovalTarget(
            label = I18n.text("export.context.removeSelectedEntries"),
            scopeLabel = I18n.text("entryEdit.scope.selectedEntries.count", entries.distinct.size),
            entries = entries
          ))
        else Vector.empty

  private def removalMenuForTarget(target: ExportRemovalTarget): Option[JMenuItem] =
    if target.entries.nonEmpty then removalEntriesMenu(target.label, target.entries, target.scopeLabel)
    else
      target.scope.flatMap { scope =>
        target.createdButton match
          case Some((buttonRef, buttonLabel)) =>
            buttonRemovalScopeMenu(target.label, buttonRef, buttonLabel)
          case None =>
            removalScopeMenu(target.label, scope, target.scopeLabel)
      }

  private def removalOptionsForTarget(target: ExportRemovalTarget): Vector[ManagedChangeUi.RemovalOption] =
    if target.entries.nonEmpty then ManagedChangeUi.removalOptionsForEntries(target.entries, previewManagedChangeRemoval)
    else target.scope.toVector.flatMap(ManagedChangeUi.removalOptions(_, previewManagedChangeRemoval))

  private def executeRemovalOption(target: ExportRemovalTarget, option: ManagedChangeUi.RemovalOption): Unit =
    target.createdButton match
      case Some((buttonRef, buttonLabel))
          if option.removal.kinds.contains(ManagedChangeKind.ButtonCreate) && isManagedCreatedButton(buttonRef) =>
        onRemoveCreatedButton(buttonRef, buttonLabel)
      case _ =>
        onRemoveManagedChanges(option.removal, target.scopeLabel)

  private def entryFocusMenuItems(rows: Vector[DisplayedExportPreviewRow]): Vector[JMenuItem] =
    val targets = rows.flatMap(_.entryFocus).distinct
    targets match
      case Vector() =>
        Vector.empty
      case Vector(target) =>
        Vector(
          UiShortcuts.menuItem(
            I18n.text("export.context.showEntryInEntries"),
            None,
            enabled = true,
            Some(HtmlTooltips.simple(I18n.text("export.context.showEntryInEntries"), I18n.text("export.context.showEntryInEntries.tooltip")))
          ) {
            onShowEntriesRequested(Vector(target))
          }
        )
      case many =>
        Vector(
          UiShortcuts.menuItem(
            I18n.text("export.context.showEntriesInEntries", many.size),
            None,
            enabled = true,
            Some(HtmlTooltips.simple(I18n.text("export.context.showEntriesInEntries.title"), I18n.text("export.context.showEntriesInEntries.tooltip")))
          ) {
            onShowEntriesRequested(many)
          }
        )

  private def buttonFocusMenuItems(rows: Vector[DisplayedExportPreviewRow]): Vector[JMenuItem] =
    val targets = rows.flatMap(_.buttonFocus).distinct
    targets match
      case Vector() =>
        Vector.empty
      case Vector(target) =>
        Vector(
          UiShortcuts.menuItem(
            I18n.text("export.context.showButtonInTree"),
            None,
            enabled = true,
            Some(HtmlTooltips.simple(I18n.text("export.context.showButtonInTree"), I18n.text("export.context.showButtonInTree.tooltip")))
          ) {
            onShowButtonsInTreeRequested(Vector(target))
          }
        )
      case many =>
        Vector(
          UiShortcuts.menuItem(
            I18n.text("export.context.showButtonsInTree", many.size),
            None,
            enabled = true,
            Some(HtmlTooltips.simple(I18n.text("export.context.showButtonsInTree.title"), I18n.text("export.context.showButtonsInTree.tooltip")))
          ) {
            onShowButtonsInTreeRequested(many)
          }
        )

  private def entryAliasMenuItems(rows: Vector[DisplayedExportPreviewRow]): Vector[JMenuItem] =
    val convertibleRows =
      rows.collect { case DisplayedExportPreviewRow.Menu(row) if ExportWriteFailureRepair.canTurnIntoAlias(row) => row }
        .distinctBy(_.target.key)
    convertibleRows match
      case Vector() =>
        Vector.empty
      case Vector(row) =>
        Vector(turnIntoAliasItem(I18n.text("export.context.turnCopyIntoAlias"), Vector(row)))
      case many =>
        Vector(turnIntoAliasItem(I18n.text("export.context.turnCopiesIntoAliases", many.size), many))

  private def turnIntoAliasItem(label: String, rows: Vector[ExportPreviewRow]): JMenuItem =
    UiShortcuts.menuItem(
      label,
      None,
      enabled = true,
      Some(HtmlTooltips.simple(
        I18n.text("export.context.turnCopyIntoAlias.tooltip.title"),
        I18n.text("export.context.turnCopyIntoAlias.tooltip.text")
      ))
    ) {
      onTurnEntriesIntoAliases(rows)
    }

  private def fileNavigationMenuItems(rows: Vector[DisplayedExportPreviewRow]): Vector[JMenuItem] =
    val sourceFiles = rows.flatMap(sourceFilesForRow).distinctBy(normalizedPathKey)
    val outputFiles =
      if rows.nonEmpty then managedHealth.expectedOutputFiles.distinctBy(normalizedPathKey)
      else Vector.empty
    Vector(
      fileNavigationItem(I18n.text("export.context.openSourceFolder"), I18n.text("export.context.openSourceFolders"), sourceFiles),
      fileNavigationItem(I18n.text("export.context.openOutputFolder"), I18n.text("export.context.openOutputFolders"), outputFiles)
    ).flatten

  private def sourceFilesForRow(row: DisplayedExportPreviewRow): Vector[Path] =
    row match
      case DisplayedExportPreviewRow.Menu(value) =>
        value.target.sourcePatchFiles
      case DisplayedExportPreviewRow.Button(value) =>
        Vector(value.target.sourceFile)
      case DisplayedExportPreviewRow.GeneratedButton(_) =>
        Vector.empty
      case DisplayedExportPreviewRow.Resource(_) =>
        Vector.empty
      case DisplayedExportPreviewRow.HealthIssue(_) =>
        Vector.empty

  private def fileNavigationItem(singleLabel: String, multiLabel: String, files: Vector[Path]): Option[JMenuItem] =
    files match
      case Vector() =>
        None
      case Vector(file) =>
        Some(UiShortcuts.menuItem(
          singleLabel,
          None,
          enabled = true,
          Some(HtmlTooltips.simple(singleLabel, resolvedFile(file).toString))
        )(openFileReference(resolvedFile(file))))
      case many =>
        val menu = JMenu(s"$multiLabel (${many.size})")
        menu.setToolTipText(HtmlTooltips.simple(multiLabel, I18n.text("export.context.openFolderList.tooltip")))
        many.take(12).foreach { file =>
          menu.add(UiShortcuts.menuItem(
            file.getFileName.toString,
            None,
            enabled = true,
            Some(HtmlTooltips.simple(I18n.text("common.openFolder"), resolvedFile(file).toString))
          )(openFileReference(resolvedFile(file))))
        }
        if many.size > 12 then
          val overflow = JMenuItem(I18n.text("common.moreRows", many.size - 12))
          overflow.setEnabled(false)
          menu.add(overflow)
        Some(menu)

  private def resolvedFile(path: Path): Path =
    resolveFileTarget(path.toString).getOrElse(path)

  private def normalizedPathKey(path: Path): String =
    path.normalize().toString

  private def removalScopeMenu(label: String, scope: ManagedChangeScope, scopeLabel: String): Option[JMenuItem] =
    ManagedChangeUi.removalScopeMenu(label, scope, scopeLabel, previewManagedChangeRemoval, onRemoveManagedChanges)

  private def buttonRemovalScopeMenu(label: String, buttonRef: MenuButtonRef, buttonLabel: String): Option[JMenuItem] =
    ManagedChangeUi.removalScopeMenuWithOptionHandler(
      label,
      ManagedChangeScope.MenuButton(buttonRef),
      buttonLabel,
      previewManagedChangeRemoval,
      (option, scopeLabel) =>
        if option.removal.kinds.contains(ManagedChangeKind.ButtonCreate) && isManagedCreatedButton(buttonRef) then
          onRemoveCreatedButton(buttonRef, buttonLabel)
        else onRemoveManagedChanges(option.removal, scopeLabel)
    )

  private def isManagedCreatedButton(buttonRef: MenuButtonRef): Boolean =
    previewManagedChangeRemoval(
      ManagedChangeRemoval(ManagedChangeScope.MenuButton(buttonRef), Set(ManagedChangeKind.ButtonCreate))
    ).matchingChanges > 0

  private def removalEntriesMenu(label: String, entries: Vector[MenuEntryRef], scopeLabel: String): Option[JMenuItem] =
    ManagedChangeUi.removalEntriesMenu(label, entries, scopeLabel, previewManagedChangeRemoval, onRemoveManagedChanges)

  private def wholeGameRemovalDuplicatesSelectedScope(rows: Vector[DisplayedExportPreviewRow]): Boolean =
    singleSelectedRemovalScope(rows).exists { scope =>
      val scopedOptions = ManagedChangeUi.removalOptions(scope, previewManagedChangeRemoval)
      val wholeOptions = ManagedChangeUi.removalOptions(ManagedChangeScope.WholeGame, previewManagedChangeRemoval)
      removalOptionsHaveSameEffect(scopedOptions, wholeOptions)
    }

  private def singleSelectedRemovalScope(rows: Vector[DisplayedExportPreviewRow]): Option[ManagedChangeScope] =
    rows match
      case Vector(DisplayedExportPreviewRow.Menu(selected)) =>
        Some(ManagedChangeScope.Entry(selected.target.key.entry))
      case Vector(DisplayedExportPreviewRow.Button(selected)) =>
        Some(ManagedChangeScope.MenuButton(selected.target.button))
      case Vector(DisplayedExportPreviewRow.GeneratedButton(selected)) =>
        Some(ManagedChangeScope.MenuButton(MenuButtonRef(selected.generated.button.entryTgi)))
      case Vector(DisplayedExportPreviewRow.Resource(selected)) =>
        Some(ManagedChangeScope.ResourceTarget(selected.edit.target))
      case Vector(DisplayedExportPreviewRow.HealthIssue(_)) =>
        None
      case _ =>
        None

  private def removalOptionsHaveSameEffect(
      scopedOptions: Vector[ManagedChangeUi.RemovalOption],
      wholeOptions: Vector[ManagedChangeUi.RemovalOption]
  ): Boolean =
    scopedOptions.nonEmpty &&
      scopedOptions.size == wholeOptions.size &&
      scopedOptions.zip(wholeOptions).forall { case (scoped, whole) =>
        scoped.removal.kinds == whole.removal.kinds &&
          scoped.affectedChanges == whole.affectedChanges &&
          scoped.label == whole.label
      }

  private def updateDetails(): Unit =
    val rows = selectedRows
    rows match
      case Vector() =>
        setDetails(managedHealthDetailLines)
      case Vector(DisplayedExportPreviewRow.Menu(row)) =>
        updateMenuDetails(row)
      case Vector(DisplayedExportPreviewRow.Button(row)) =>
        updateButtonDetails(row)
      case Vector(DisplayedExportPreviewRow.GeneratedButton(row)) =>
        updateGeneratedButtonDetails(row)
      case Vector(DisplayedExportPreviewRow.Resource(row)) =>
        updateResourceDetails(row)
      case Vector(DisplayedExportPreviewRow.HealthIssue(row)) =>
        updateHealthIssueDetails(row)
      case many =>
        updateManyDetails(many)

  private def updateMenuDetails(row: ExportPreviewRow): Unit =
    setDetails(ExportPreviewDetailsText.menu(row, managedHealth))

  private def updateResourceDetails(row: ExportPreviewResourceRow): Unit =
    setDetails(ExportPreviewDetailsText.resource(row, managedHealth))

  private def updateHealthIssueDetails(row: ExportPreviewHealthIssueRow): Unit =
    setDetails(ExportPreviewDetailsText.healthIssue(row, managedHealth))

  private def updateButtonDetails(row: ExportPreviewButtonRow): Unit =
    setDetails(ExportPreviewDetailsText.button(row, managedHealth))

  private def updateGeneratedButtonDetails(row: ExportPreviewGeneratedButtonRow): Unit =
    setDetails(ExportPreviewDetailsText.generatedButton(row, managedHealth))

  private def updateManyDetails(many: Vector[DisplayedExportPreviewRow]): Unit =
    setDetails(ExportPreviewDetailsText.many(many))

  private def setDetails(lines: Vector[String]): Unit =
    detailsArea.setPlainText(lines.mkString(System.lineSeparator()))

  private def selectedRows: Vector[DisplayedExportPreviewRow] =
    table.getSelectedRows.toVector.flatMap { viewRow =>
      val modelRow = table.convertRowIndexToModel(viewRow)
      displayedRows.lift(modelRow)
    }

  private def managedHealthDetailLines: Vector[String] =
    ExportPreviewDetailsText.empty(managedHealth)

  private def stateColor(state: ManagedProjectHealthState): Color =
    state match
      case ManagedProjectHealthState.NoManagedChanges => muted
      case ManagedProjectHealthState.Current          => addColor
      case ManagedProjectHealthState.OutputStale      => issueColor
      case ManagedProjectHealthState.OutputMissing    => issueColor
      case ManagedProjectHealthState.ExternalOverride => dangerColor
      case ManagedProjectHealthState.ExportSetConflict => dangerColor
      case ManagedProjectHealthState.NeedsAttention   => dangerColor

  private def exportFilterCounts: ExportFilterCounts =
    ExportFilterCounts.from(allPreviewRows)

  private def allPreviewRows: Vector[DisplayedExportPreviewRow] =
    preview.rows.map(DisplayedExportPreviewRow.Menu.apply) ++
      preview.buttonRows.map(DisplayedExportPreviewRow.Button.apply) ++
      preview.generatedButtonRows.map(DisplayedExportPreviewRow.GeneratedButton.apply) ++
      preview.resourceRows.map(DisplayedExportPreviewRow.Resource.apply) ++
      ExportPreviewHealthIssueRow.fromHealth(managedHealth).map(DisplayedExportPreviewRow.HealthIssue.apply)

  private def metricLabel(label: String, color: Color): JLabel =
    val badge = JLabel(I18n.text("export.metric.value", label, 0))
    styleMetricChip(badge, color, active = false)
    badge

  private def stateMetricButton(label: String, color: Color): JButton =
    val badge = JButton(I18n.text("export.metric.value", label, 0))
    badge.setFocusPainted(false)
    badge.setContentAreaFilled(false)
    badge.setHorizontalAlignment(SwingConstants.LEFT)
    badge.addActionListener(_ =>
      if stateMetricActionAvailable then openProjectHealth()
    )
    UiDialogSupport.setAccessible(badge, label, I18n.text("export.metric.state.tooltip"))
    styleMetricChip(badge, color, active = false)
    badge

  private def metricButton(label: String, color: Color, filter: ExportMetricFilter): JButton =
    val badge = JButton(I18n.text("export.metric.value", label, 0))
    badge.setFocusPainted(false)
    badge.setContentAreaFilled(false)
    badge.setCursor(Cursor.getPredefinedCursor(Cursor.HAND_CURSOR))
    badge.setHorizontalAlignment(SwingConstants.LEFT)
    badge.addActionListener(_ => applyMetricFilter(filter))
    UiDialogSupport.setAccessible(badge, label, metricFilterDescription(filter))
    styleMetricChip(badge, color, active = false)
    badge

  private def styleMetricChip(component: JComponent, color: Color, active: Boolean): Unit =
    component.setOpaque(true)
    component.setBackground(raised)
    component.setForeground(color)
    component.setBorder(BorderFactory.createCompoundBorder(
      BorderFactory.createLineBorder(if active then color else Color(0x3c3448)),
      BorderFactory.createEmptyBorder(4, 9, 4, 9)
    ))

  private def stateMetricActionAvailable: Boolean =
    managedHealth.state match
      case ManagedProjectHealthState.NoManagedChanges | ManagedProjectHealthState.Current => false
      case _                                                                              => true

  private def stateMetricTooltip: String =
    val paragraphs =
      Vector(I18n.text("export.metric.state.tooltip")) ++
        (managedHealth.state match
          case ManagedProjectHealthState.OutputStale =>
            Vector(I18n.text("export.metric.state.outputStale.tooltip"))
          case ManagedProjectHealthState.NoManagedChanges | ManagedProjectHealthState.Current =>
            Vector.empty
          case _ =>
            Vector(I18n.text("maintenance.projectHealth.tooltip"))
        )
    val notes =
      Option.when(stateMetricActionAvailable)(I18n.text("export.metric.state.openHealth.tooltip")).toVector
    HtmlTooltips.rich(
      title = stateBadge.getText,
      paragraphs = paragraphs,
      notes = notes
    )

  private def stateMetricAccessibleDescription: String =
    HtmlTooltips.plainText(stateMetricTooltip)

  private def metricPanel(badges: Vector[JComponent], bottomInset: Int): JPanel =
    val panel = JPanel(FlowLayout(FlowLayout.LEFT, 8, 2))
    panel.setBorder(BorderFactory.createEmptyBorder(0, 8, bottomInset, 8))
    panel.setBackground(UIManager.getColor("Table.background"))
    badges.foreach(panel.add)
    panel

  private def metricFilterDescription(filter: ExportMetricFilter): String =
    filter match
      case ExportMetricFilter.Satisfied =>
        I18n.text("export.metric.satisfied.description")
      case ExportMetricFilter.Additions =>
        I18n.text("export.metric.additions.description")
      case ExportMetricFilter.Removals =>
        I18n.text("export.metric.removals.description")
      case ExportMetricFilter.OrderChanges =>
        I18n.text("export.metric.order.description")
      case ExportMetricFilter.ResourceEdits =>
        I18n.text("export.metric.resources.description")
      case ExportMetricFilter.Issues =>
        I18n.text("export.metric.issues.description")

  private def metricButtonFor(filter: ExportMetricFilter): JButton =
    filter match
      case ExportMetricFilter.Satisfied    => satisfiedBadge
      case ExportMetricFilter.Additions    => addBadge
      case ExportMetricFilter.Removals     => removeBadge
      case ExportMetricFilter.OrderChanges => orderBadge
      case ExportMetricFilter.ResourceEdits => resourceBadge
      case ExportMetricFilter.Issues       => issueBadge

  private def exportMetricLabel(filter: ExportMetricFilter): String =
    filter match
      case ExportMetricFilter.Satisfied     => I18n.text("export.metric.satisfied")
      case ExportMetricFilter.Additions     => I18n.text("export.metric.additions")
      case ExportMetricFilter.Removals      => I18n.text("export.metric.unassigns")
      case ExportMetricFilter.OrderChanges  => I18n.text("export.metric.order")
      case ExportMetricFilter.ResourceEdits => I18n.text("export.metric.resources")
      case ExportMetricFilter.Issues        => I18n.text("export.metric.issues")

  private def exportColumnLabels: Vector[String] =
    Vector(
      I18n.text("export.column.state"),
      I18n.text("export.column.intent"),
      I18n.text("export.column.entry"),
      I18n.text("export.column.unmanagedLocation"),
      I18n.text("export.column.managedLocation"),
      I18n.text("export.column.notes")
    )

  private def installHeaderTooltips(): Unit =
    val headerTooltips = Vector(
      HtmlTooltips.simple(I18n.text("export.column.state"), I18n.text("export.column.state.tooltip")),
      HtmlTooltips.simple(I18n.text("export.column.intent"), I18n.text("export.column.intent.tooltip")),
      HtmlTooltips.simple(I18n.text("export.column.entry"), I18n.text("export.column.entry.tooltip")),
      HtmlTooltips.simple(I18n.text("export.column.unmanagedLocation"), I18n.text("export.column.unmanagedLocation.tooltip")),
      HtmlTooltips.simple(I18n.text("export.column.managedLocation"), I18n.text("export.column.managedLocation.tooltip")),
      HtmlTooltips.simple(I18n.text("export.column.notes"), I18n.text("export.column.notes.tooltip"))
    )
    UiTableSupport.installHeaderTooltips(table, headerTooltips)

  private def configureTableColumns(): Unit =
    val columns = table.getColumnModel
    if columns.getColumnCount >= 6 then
      columns.getColumn(0).setPreferredWidth(104)
      columns.getColumn(0).setMaxWidth(145)
      columns.getColumn(0).setCellRenderer(ExportStateRenderer)
      columns.getColumn(1).setPreferredWidth(155)
      columns.getColumn(1).setMaxWidth(230)
      columns.getColumn(2).setPreferredWidth(280)
      columns.getColumn(3).setPreferredWidth(210)
      columns.getColumn(4).setPreferredWidth(210)
      columns.getColumn(5).setPreferredWidth(210)
      installHeaderTooltips()

private[ui] final case class ExportEntryFocus(
    entry: Option[MenuEntryRef],
    targetTgi: TgiKey,
    label: String,
    preferredParentIds: Vector[String] = Vector.empty
)

private[ui] final case class ExportButtonFocus(
    buttonTgi: TgiKey,
    label: String,
    preferredParentIds: Vector[String] = Vector.empty,
    buttonId: Option[String] = None
)

private[ui] final case class ExportPreviewHealthIssueRow(
    issue: ManagedProjectHealthIssue,
    healthState: ManagedProjectHealthState
):
  def stateLabel: String = I18n.text("export.state.needsReview")
  def intentLabel: String =
    if rebuildable then I18n.text("health.dialog.rebuildOutput")
    else I18n.text("health.details.title")
  def entryLabel: String = I18n.text("health.details.title")
  def unmanagedLocationLabel: String = I18n.text("common.notAvailable")
  def managedLocationLabel: String = healthState.label
  def issueLabel: String = issue.summary
  def actionLabel: String =
    if rebuildable then I18n.text("health.details.repair.rebuildOutput")
    else I18n.text("export.status.needsReviewSeeHealth")
  def notesLabel: String = s"$issueLabel. $actionLabel"
  def searchText: String =
    Vector(stateLabel, intentLabel, entryLabel, unmanagedLocationLabel, managedLocationLabel, notesLabel)
      .mkString(" ")
      .toLowerCase(java.util.Locale.ROOT)
  def stableKey: String =
    s"health:${issue.productPrefix}:$issueLabel"

  private def rebuildable: Boolean =
    issue match
      case ManagedProjectHealthIssue.MissingOutput(_) | ManagedProjectHealthIssue.StaleGeneratedEntryAliasOutput(_) |
          ManagedProjectHealthIssue.ExtraOutputTargets(_) | ManagedProjectHealthIssue.ExtraOutputResources(_) |
          ManagedProjectHealthIssue.ExtraGeneratedButtons(_) | ManagedProjectHealthIssue.ExtraGeneratedEntryAliases(_) =>
        true
      case _ =>
        false

private[ui] object ExportPreviewHealthIssueRow:
  def fromHealth(health: ManagedProjectHealth): Vector[ExportPreviewHealthIssueRow] =
    health.issues.collect {
      case issue if isHealthOnlyOutputIssue(issue) =>
        ExportPreviewHealthIssueRow(issue, health.state)
    }

  private def isHealthOnlyOutputIssue(issue: ManagedProjectHealthIssue): Boolean =
    issue match
      case ManagedProjectHealthIssue.MissingOutput(_) =>
        true
      case ManagedProjectHealthIssue.ProjectDiagnostic(_) | ManagedProjectHealthIssue.StaleGeneratedEntryAliasOutput(_) |
          ManagedProjectHealthIssue.ExternalOverride(_, _, _) | ManagedProjectHealthIssue.ExternalOrderOverride(_, _, _) |
          ManagedProjectHealthIssue.ExportSetConflict(_, _) | ManagedProjectHealthIssue.OrphanedManagedEntries(_) =>
        true
      case ManagedProjectHealthIssue.ExtraOutputTargets(_) | ManagedProjectHealthIssue.ExtraOutputResources(_) |
          ManagedProjectHealthIssue.ExtraGeneratedButtons(_) | ManagedProjectHealthIssue.ExtraGeneratedEntryAliases(_) =>
        true
      case _ =>
        false

private[ui] enum DisplayedExportPreviewRow:
  case Menu(row: ExportPreviewRow)
  case Button(row: ExportPreviewButtonRow)
  case GeneratedButton(row: ExportPreviewGeneratedButtonRow)
  case Resource(row: ExportPreviewResourceRow)
  case HealthIssue(row: ExportPreviewHealthIssueRow)

  def stateLabel: String =
    this match
      case Menu(row)     => row.stateLabel
      case Button(row)   => row.stateLabel
      case GeneratedButton(row) => row.stateLabel
      case Resource(row) => row.stateLabel
      case HealthIssue(row) => row.stateLabel

  def intentLabel: String =
    this match
      case Menu(row)     => row.intentLabel
      case Button(row)   => row.intentLabel
      case GeneratedButton(row) => row.intentLabel
      case Resource(row) => row.intentLabel
      case HealthIssue(row) => row.intentLabel

  def entryLabel: String =
    this match
      case Menu(row)     => row.entryLabel
      case Button(row)   => row.entryLabel
      case GeneratedButton(row) => row.entryLabel
      case Resource(row) => row.entryLabel
      case HealthIssue(row) => row.entryLabel

  def unmanagedLocationLabel: String =
    this match
      case Menu(row)     => row.unmanagedMenuLabel
      case Button(row)   => row.unmanagedLocationLabel
      case GeneratedButton(row) => row.unmanagedLocationLabel
      case Resource(row) => row.unmanagedLocationLabel
      case HealthIssue(row) => row.unmanagedLocationLabel

  def managedLocationLabel: String =
    this match
      case Menu(row)     => row.plannedMenuLabel
      case Button(row)   => row.plannedLocationLabel
      case GeneratedButton(row) => row.plannedLocationLabel
      case Resource(row) => row.plannedLocationLabel
      case HealthIssue(row) => row.managedLocationLabel

  def notesLabel: String =
    this match
      case Menu(row)     => row.notesLabel
      case Button(row)   => row.notesLabel
      case GeneratedButton(row) => row.notesLabel
      case Resource(row) => row.notesLabel
      case HealthIssue(row) => row.notesLabel

  def searchText: String =
    this match
      case Menu(row)     => row.searchText
      case Button(row)   => row.searchText
      case GeneratedButton(row) => row.searchText
      case Resource(row) => row.searchText
      case HealthIssue(row) => row.searchText

  def stableKey: String =
    this match
      case Menu(row) =>
        val key = row.target.key
        s"entry:${key.entry.itemKind}:${key.entry.targetTgi.display}:${key.sourcePropertyId}"
      case Button(row) =>
        s"button:${row.target.targetTgi.display}:${row.target.buttonId.getOrElse("")}"
      case GeneratedButton(row) =>
        s"generated-button:${row.generated.changeId}"
      case Resource(row) =>
        s"resource:${row.edit.changeId}"
      case HealthIssue(row) =>
        row.stableKey

  def isSatisfied: Boolean =
    this match
      case Menu(row)     => row.isSatisfied
      case Button(row)   => row.isSatisfied
      case GeneratedButton(row) => row.isSatisfied
      case Resource(row) => row.isSatisfied
      case HealthIssue(_) => false

  def hasAddition: Boolean =
    this match
      case Menu(row)     => row.hasAddition
      case Button(row)   => row.hasAddition
      case GeneratedButton(row) => row.hasAddition
      case Resource(row) => row.hasAddition
      case HealthIssue(_) => false

  def hasRemoval: Boolean =
    this match
      case Menu(row)     => row.hasRemoval
      case Button(row)   => row.hasRemoval
      case GeneratedButton(row) => row.hasRemoval
      case Resource(row) => row.hasRemoval
      case HealthIssue(_) => false

  def hasOrderChange: Boolean =
    this match
      case Menu(row)     => row.hasOrderChange
      case Button(row)   => row.hasOrderChange
      case GeneratedButton(row) => row.hasOrderChange
      case Resource(row) => row.hasOrderChange
      case HealthIssue(_) => false

  def hasIssue: Boolean =
    this match
      case Menu(row)     => row.hasIssue
      case Button(row)   => row.hasIssue
      case GeneratedButton(row) => row.hasIssue
      case Resource(row) => row.hasIssue
      case HealthIssue(_) => true

  def hasResourceEdit: Boolean =
    this match
      case Menu(_)       => false
      case Button(row)   => row.hasResourceEdit
      case GeneratedButton(row) => row.hasResourceEdit
      case Resource(row) => row.hasResourceEdit
      case HealthIssue(_) => false

  def entryFocus: Option[ExportEntryFocus] =
    this match
      case Menu(row) =>
        Some(
          ExportEntryFocus(
            entry = Some(row.target.key.entry),
            targetTgi = row.target.key.entry.targetTgi,
            label = row.entryLabel,
            preferredParentIds = (row.target.addedParents ++ row.target.desiredParents ++ row.target.baseParents).distinct
          )
        )
      case Resource(row) if row.edit.target.ownerKind == DisplayResourceOwnerKind.Entry =>
        Some(
          ExportEntryFocus(
            entry = None,
            targetTgi = row.edit.target.targetTgi,
            label = row.entryLabel,
            preferredParentIds = row.preferredParentIds
          )
        )
      case _ =>
        None

  def buttonFocus: Option[ExportButtonFocus] =
    this match
      case Button(row) =>
        Some(
          ExportButtonFocus(
            buttonTgi = row.target.targetTgi,
            label = row.entryLabel,
            preferredParentIds = Vector(row.target.desiredParentId, row.target.baseParentId).flatten.distinct,
            buttonId = row.target.buttonId
          )
        )
      case GeneratedButton(row) =>
        Some(
          ExportButtonFocus(
            buttonTgi = row.generated.button.entryTgi,
            label = row.entryLabel,
            preferredParentIds = Vector(row.plannedParent.id),
            buttonId = Some(row.generated.button.buttonIdHex)
          )
        )
      case Resource(row) if row.edit.target.ownerKind == DisplayResourceOwnerKind.MenuButton =>
        Some(
          ExportButtonFocus(
            buttonTgi = row.edit.target.targetTgi,
            label = row.entryLabel
          )
        )
      case _ =>
        None

private[ui] enum ExportMetricFilter:
  case Satisfied
  case Additions
  case Removals
  case OrderChanges
  case ResourceEdits
  case Issues

private[ui] final case class ExportFilterCounts(
    additions: Int,
    removals: Int,
    orderChanges: Int,
    resourceEdits: Int,
    issues: Int,
    satisfied: Int
)

private[ui] object ExportFilterCounts:
  val Empty: ExportFilterCounts =
    ExportFilterCounts(0, 0, 0, 0, 0, 0)

  def from(rows: Vector[DisplayedExportPreviewRow]): ExportFilterCounts =
    val pendingRows = rows.filterNot(_.isSatisfied)
    ExportFilterCounts(
      additions = pendingRows.count(_.hasAddition),
      removals = pendingRows.count(_.hasRemoval),
      orderChanges = pendingRows.count(_.hasOrderChange),
      resourceEdits = pendingRows.count(_.hasResourceEdit),
      issues = pendingRows.count(_.hasIssue),
      satisfied = rows.count(_.isSatisfied)
    )

private object ExportStateRenderer extends DefaultTableCellRenderer:
  private val addColor = Color(0x66e0d2)
  private val removeColor = Color(0xff9ca3)
  private val orderColor = Color(0xc69dff)
  private val issueColor = Color(0xffd166)
  private val satisfiedColor = Color(0x9aa3ad)

  override def getTableCellRendererComponent(
      table: JTable,
      value: Any,
      isSelected: Boolean,
      hasFocus: Boolean,
      row: Int,
      column: Int
  ): Component =
    val component =
      super.getTableCellRendererComponent(table, value, isSelected, hasFocus, row, column).asInstanceOf[JLabel]
    val previewRow = value.asInstanceOf[DisplayedExportPreviewRow]
    component.setText(previewRow.stateLabel)
    component.setHorizontalAlignment(SwingConstants.CENTER)
    component.setFont(table.getFont.deriveFont(Font.BOLD))
    if isSelected then
      component.setForeground(table.getSelectionForeground)
    else if previewRow.isSatisfied then
      component.setForeground(satisfiedColor)
    else if previewRow.hasIssue then
      component.setForeground(issueColor)
    else if previewRow.hasRemoval && !previewRow.hasAddition then
      component.setForeground(removeColor)
    else if previewRow.hasResourceEdit then
      component.setForeground(orderColor)
    else if previewRow.hasAddition then
      component.setForeground(addColor)
    else
      component.setForeground(orderColor)
    component.setBorder(BorderFactory.createEmptyBorder(2, 6, 2, 6))
    component

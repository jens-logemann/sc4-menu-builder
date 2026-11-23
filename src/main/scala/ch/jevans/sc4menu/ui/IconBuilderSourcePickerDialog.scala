package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n
import ch.jevans.sc4menu.model.TgiKey

import java.awt.{BorderLayout, Color, Component, Dialog, Dimension, GridBagConstraints, GridBagLayout, Insets, Window}
import java.awt.event.KeyEvent
import javax.swing.*
import scala.collection.mutable

final class IconBuilderSourcePickerDialog(
    owner: Window,
    initialSources: Vector[IconBuilderSource],
    context: IconBuilderSourceContext = IconBuilderSourceContext(),
    sourceProvider: Option[() => Vector[IconBuilderSource]] = None,
    preferredFilter: Option[IconBuilderSourceFilterPreference] = None
) extends JDialog(owner, I18n.text("iconSourcePicker.dialogTitle"), Dialog.ModalityType.APPLICATION_MODAL):
  private var selected: Option[IconBuilderSource] = None
  private var filterState = IconBuilderSourceFilterState(context.defaultFilters)
  private var filtersChangedByUser = false
  private var sources = IconBuilderSource.unique(initialSources)
  private var sourceSignature = IconBuilderSourceRefresh.signature(sources)
  private var sourceIndex = IconBuilderSourceIndex(sources)
  private val searchInput = ClearableSearchField(28)
  private val searchField = searchInput.field
  private val filterButton = JButton(I18n.text("common.filters"))
  private val countLabel = JLabel()
  private val listModel = new IconBuilderSourceListModel
  private val sourceList = JList(listModel)
  private val refreshTimer = Timer(80, _ => refreshList())
  private val sourceRefreshTimer = Timer(900, _ => refreshSourcesFromProvider())
  private val useButton = JButton(I18n.text("iconBuilder.useIcon"))
  private val cancelButton = JButton(I18n.text("common.cancel"))

  refreshTimer.setRepeats(false)
  sourceRefreshTimer.setRepeats(true)
  sourceRefreshTimer.setInitialDelay(250)
  setDefaultCloseOperation(WindowConstants.DISPOSE_ON_CLOSE)
  setContentPane(content())
  getRootPane.setDefaultButton(useButton)
  UiDialogSupport.bindEscape(this)(dispose())
  addWindowListener(new java.awt.event.WindowAdapter:
    override def windowClosed(event: java.awt.event.WindowEvent): Unit = stopTimers()
    override def windowClosing(event: java.awt.event.WindowEvent): Unit = stopTimers()
  )
  refreshList()

  private var preparedForDisplay = false

  def prepareForDisplay(): Unit =
    if !preparedForDisplay then
      pack()
      setMinimumSize(Dimension(560, 460))
      setLocationRelativeTo(owner)
      preparedForDisplay = true

  def showDialog(): Option[IconBuilderSource] =
    prepareForDisplay()
    SwingUtilities.invokeLater(() => searchField.requestFocusInWindow())
    if sourceProvider.nonEmpty then sourceRefreshTimer.start()
    setVisible(true)
    selected

  private def content(): JComponent =
    val panel = JPanel(BorderLayout(0, 12))
    panel.setBorder(BorderFactory.createEmptyBorder(16, 18, 14, 18))
    panel.setBackground(UIManager.getColor("Panel.background"))
    panel.add(header(), BorderLayout.NORTH)
    panel.add(listPane(), BorderLayout.CENTER)
    panel.add(buttons(), BorderLayout.SOUTH)
    panel

  private def header(): JComponent =
    val panel = JPanel(BorderLayout(0, 8))
    panel.setOpaque(false)
    val title = JLabel(I18n.text("iconSourcePicker.title"))
    title.setFont(title.getFont.deriveFont(java.awt.Font.BOLD, title.getFont.getSize2D + 2f))
    searchField.putClientProperty("JTextField.placeholderText", I18n.text("iconSourcePicker.search.placeholder"))
    UiDialogSupport.setAccessible(
      searchField,
      I18n.text("iconSourcePicker.search.accessible"),
      I18n.text("iconSourcePicker.search.accessible.description")
    )
    searchField.setToolTipText(
      HtmlTooltips.simple(
        I18n.text("iconSourcePicker.search.tooltip.title"),
        I18n.text("iconSourcePicker.search.tooltip.text")
      )
    )
    UiDialogSupport.onTextChanged(searchField)(scheduleRefresh())
    searchField.getInputMap(JComponent.WHEN_FOCUSED).put(KeyStroke.getKeyStroke(KeyEvent.VK_DOWN, 0), "focus-icon-results")
    searchField.getActionMap.put(
      "focus-icon-results",
      new AbstractAction:
        override def actionPerformed(event: java.awt.event.ActionEvent): Unit =
          if listModel.getSize > 0 then
            sourceList.requestFocusInWindow()
            if sourceList.getSelectedIndex < 0 then sourceList.setSelectedIndex(0)
    )
    filterButton.addActionListener(_ => showFilterPopup())
    UiDialogSupport.setAccessible(
      filterButton,
      I18n.text("iconSourcePicker.filters.accessible"),
      I18n.text("iconSourcePicker.filters.accessible.description")
    )
    countLabel.setForeground(UIManager.getColor("Label.disabledForeground"))
    UiDialogSupport.setAccessible(countLabel, I18n.text("iconSourcePicker.count.accessible"), I18n.text("iconSourcePicker.count.accessible.description"))
    panel.add(title, BorderLayout.NORTH)
    panel.add(searchRow(), BorderLayout.SOUTH)
    panel

  private def searchRow(): JComponent =
    val panel = JPanel(GridBagLayout())
    panel.setOpaque(false)
    val c = GridBagConstraints()
    c.gridy = 0
    c.gridx = 0
    c.weightx = 1.0
    c.fill = GridBagConstraints.HORIZONTAL
    c.insets = Insets(0, 0, 0, 8)
    panel.add(searchInput, c)
    c.gridx = 1
    c.weightx = 0.0
    c.fill = GridBagConstraints.NONE
    panel.add(filterButton, c)
    c.gridx = 2
    c.insets = Insets(0, 8, 0, 0)
    panel.add(countLabel, c)
    panel

  private def listPane(): JComponent =
    sourceList.setCellRenderer(new IconBuilderSourceRenderer)
    sourceList.setSelectionMode(ListSelectionModel.SINGLE_SELECTION)
    sourceList.addListSelectionListener(_ => useButton.setEnabled(sourceList.getSelectedValue != null))
    sourceList.getInputMap(JComponent.WHEN_FOCUSED).put(KeyStroke.getKeyStroke(KeyEvent.VK_ENTER, 0), "use-selected-icon")
    sourceList.getActionMap.put(
      "use-selected-icon",
      new AbstractAction:
        override def actionPerformed(event: java.awt.event.ActionEvent): Unit = acceptSelection()
    )
    sourceList.addMouseListener(new java.awt.event.MouseAdapter:
      override def mouseClicked(event: java.awt.event.MouseEvent): Unit =
        if event.getClickCount == 2 && SwingUtilities.isLeftMouseButton(event) then acceptSelection()
    )
    sourceList.setBackground(UIManager.getColor("Table.background"))
    sourceList.setForeground(UIManager.getColor("Table.foreground"))
    sourceList.setSelectionBackground(UIManager.getColor("Table.selectionBackground"))
    sourceList.setSelectionForeground(UIManager.getColor("Table.selectionForeground"))
    sourceList.setFixedCellHeight(52)
    UiDialogSupport.setAccessible(
      sourceList,
      I18n.text("iconSourcePicker.results.accessible"),
      I18n.text("iconSourcePicker.results.accessible.description")
    )
    sourceList.setToolTipText(
      HtmlTooltips.simple(
        I18n.text("iconSourcePicker.results.tooltip.title"),
        I18n.text("iconSourcePicker.results.tooltip.text")
      )
    )
    val pane = AutoHideScrollPane(sourceList)
    pane.setPreferredSize(Dimension(520, 330))
    pane.getViewport.setOpaque(true)
    pane.getViewport.setBackground(UIManager.getColor("Table.background"))
    pane.setBorder(BorderFactory.createLineBorder(borderColor))
    pane

  private def buttons(): JComponent =
    useButton.setEnabled(false)
    useButton.setToolTipText(HtmlTooltips.simple(I18n.text("iconBuilder.useIcon.title"), I18n.text("iconSourcePicker.useIcon.tooltip")))
    useButton.addActionListener(_ => acceptSelection())
    cancelButton.setToolTipText(HtmlTooltips.simple(I18n.text("common.cancel"), I18n.text("iconSourcePicker.cancel.tooltip")))
    cancelButton.addActionListener(_ => dispose())
    UiDialogSupport.actionRow(useButton, cancelButton)

  private def refreshList(): Unit =
    val previous = Option(sourceList.getSelectedValue)
    val previousIdentity = previous.map(IconBuilderSource.identityKey)
    applyPreferredFilter()
    val effectiveFilterState = sourceIndex.pruneState(filterState, context)
    val result = sourceIndex.filter(searchField.getText, filterState, context)
    listModel.setRows(result.sources)
    refreshHeader(result, effectiveFilterState)
    val restoredIndex =
      previous
        .map(listModel.indexOf)
        .filter(_ >= 0)
        .orElse(previousIdentity.flatMap(identity => listModel.indexOfIdentity(identity).filter(_ >= 0)))
        .orElse(Option.when(listModel.getSize > 0)(0))
    restoredIndex.foreach(sourceList.setSelectedIndex)
    useButton.setEnabled(sourceList.getSelectedValue != null)

  private def scheduleRefresh(): Unit =
    refreshTimer.restart()

  private def refreshSourcesFromProvider(): Unit =
    sourceProvider.foreach { provider =>
      val nextSources = IconBuilderSource.unique(provider())
      val nextSignature = IconBuilderSourceRefresh.signature(nextSources)
      if nextSignature != sourceSignature then
        sources = nextSources
        sourceSignature = nextSignature
        sourceIndex = IconBuilderSourceIndex(sources)
        refreshList()
    }

  private def refreshHeader(result: IconBuilderSourceFilterResult, effectiveFilterState: IconBuilderSourceFilterState): Unit =
    filterButton.setText(if effectiveFilterState.activeCount > 0 then I18n.text("common.filters.count", effectiveFilterState.activeCount) else I18n.text("common.filters"))
    filterButton.setEnabled(result.filterCounts.nonEmpty)
    filterButton.setToolTipText(
      if result.filterCounts.nonEmpty then I18n.text("iconSourcePicker.filters.tooltip")
      else I18n.text("iconSourcePicker.filters.none.tooltip")
    )
    countLabel.setText(I18n.text("iconSourcePicker.count", result.filteredCount, result.totalSourceCount))
    countLabel.setToolTipText(
      HtmlTooltips.simple(
        I18n.text("iconSourcePicker.count.tooltip.title"),
        I18n.text("iconSourcePicker.count.tooltip.text", result.filteredCount, result.totalSourceCount)
      )
    )

  private def showFilterPopup(): Unit =
    val popup = JPopupMenu()
    popup.setBorder(BorderFactory.createLineBorder(borderColor))
    val counts = sourceIndex.offeredFilterCounts(context)
    val availableFilters =
      IconBuilderSourceFilter.values.toVector.flatMap(filter => counts.get(filter).map(count => filter -> count))
    availableFilters.foreach { case (filter, count) =>
      val item = JCheckBoxMenuItem(s"${filter.label} ($count)", filterState.activeFilters.contains(filter))
      item.setToolTipText(HtmlTooltips.simple(filter.label, filter.tooltip))
      item.addActionListener(_ =>
        filtersChangedByUser = true
        filterState = filterState.withFilter(filter, item.isSelected)
        refreshList()
        FilterPopupSupport.reopen(popup)(showFilterPopup())
      )
      popup.add(item)
    }
    if availableFilters.isEmpty then
      val empty = JMenuItem(I18n.text("common.noUsefulFilters"))
      empty.setEnabled(false)
      popup.add(empty)
    popup.addSeparator()
    val reset = JMenuItem(I18n.text("common.resetFilters"))
    val defaultFilterState = preferredDefaultFilterState()
    reset.setEnabled(filterState != defaultFilterState)
    reset.setToolTipText(HtmlTooltips.simple(I18n.text("iconSourcePicker.resetFilters.title"), I18n.text("iconSourcePicker.resetFilters.tooltip")))
    reset.addActionListener(_ =>
      filtersChangedByUser = true
      filterState = defaultFilterState
      refreshList()
      FilterPopupSupport.reopen(popup)(showFilterPopup())
    )
    popup.add(reset)
    if defaultFilterState.activeFilters.nonEmpty then
      val clear = JMenuItem(I18n.text("common.clearFilters"))
      clear.setEnabled(filterState.activeFilters.nonEmpty)
      clear.setToolTipText(HtmlTooltips.simple(I18n.text("common.clearFilters.title"), I18n.text("common.clearFilters.tooltip")))
      clear.addActionListener(_ =>
        filtersChangedByUser = true
        filterState = IconBuilderSourceFilterState()
        refreshList()
        FilterPopupSupport.reopen(popup)(showFilterPopup())
      )
      popup.add(clear)
    popup.show(filterButton, 0, filterButton.getHeight)

  private def preferredDefaultFilterState(): IconBuilderSourceFilterState =
    val base = IconBuilderSourceFilterState(context.defaultFilters)
    preferredFilter
      .map(preference => sourceIndex.applyPreferredDefaultFilter(base, context, preference))
      .getOrElse(base)

  private def applyPreferredFilter(): Unit =
    if !filtersChangedByUser then
      filterState = preferredDefaultFilterState()

  private def acceptSelection(): Unit =
    Option(sourceList.getSelectedValue).foreach { value =>
      selected = Some(value)
      dispose()
    }

  private def stopTimers(): Unit =
    refreshTimer.stop()
    sourceRefreshTimer.stop()

  private def borderColor: Color =
    Option(UIManager.getColor("Component.borderColor")).getOrElse(Color(0x5f5969))
end IconBuilderSourcePickerDialog

object IconBuilderSourceRefresh:
  final case class SourceSignature(
      ownerTgi: Option[TgiKey],
      iconTgi: TgiKey,
      label: String,
      detail: String,
      iconByteSize: Int,
      iconWidth: Option[Int],
      iconHeight: Option[Int],
      kind: IconBuilderSourceKind,
      menuIds: Vector[String],
      sourcePaths: Vector[String],
      canonicalSourceIcon: Boolean
  )

  def signature(sources: Vector[IconBuilderSource]): Vector[SourceSignature] =
    sources.map { source =>
      SourceSignature(
        ownerTgi = source.ownerTgi,
        iconTgi = source.icon.entryTgi,
        label = source.label,
        detail = source.detail,
        iconByteSize = source.icon.byteSize,
        iconWidth = source.icon.width,
        iconHeight = source.icon.height,
        kind = source.kind,
        menuIds = source.normalizedMenuIds.toVector.sorted,
        sourcePaths = source.normalizedSourcePaths.toVector.sorted,
        canonicalSourceIcon = source.canonicalSourceIcon
      )
    }

private final class IconBuilderSourceListModel extends AbstractListModel[IconBuilderSource]:
  private var rows: Vector[IconBuilderSource] = Vector.empty

  override def getSize: Int = rows.size
  override def getElementAt(index: Int): IconBuilderSource = rows(index)

  def setRows(nextRows: Vector[IconBuilderSource]): Unit =
    val eventLast = math.max(rows.size, nextRows.size) - 1
    rows = nextRows
    fireContentsChanged(this, 0, math.max(eventLast, 0))

  def indexOf(value: IconBuilderSource): Int =
    rows.indexOf(value)

  def indexOfIdentity(identity: IconBuilderSource.IdentityKey): Option[Int] =
    rows.indexWhere(source => IconBuilderSource.identityKey(source) == identity) match
      case index if index >= 0 => Some(index)
      case _                   => None

private final class IconBuilderSourceRenderer extends DefaultListCellRenderer:
  private val iconCache = mutable.Map.empty[IconBuilderSource, Icon]

  override def getListCellRendererComponent(
      list: JList[?],
      value: Any,
      index: Int,
      isSelected: Boolean,
      cellHasFocus: Boolean
  ): Component =
    val label =
      super.getListCellRendererComponent(list, value, index, isSelected, cellHasFocus).asInstanceOf[JLabel]
    value match
      case source: IconBuilderSource =>
        label.setText(s"<html><b>${escape(source.label)}</b><br><span style='color:#9c96a8'>${escape(source.detail)}</span></html>")
        label.setIcon(previewIcon(source))
        label.setToolTipText(
          HtmlTooltips.rich(
            title = source.label,
            paragraphs = Vector(source.detail),
            facts = Vector(
              I18n.text("details.fact.icon.label") -> source.icon.entryTgi.display,
              I18n.text("details.fact.kind.label") -> sourceKindLabel(source.kind),
              I18n.text("details.fact.menus.label") -> source.menuIds.mkString(", "),
              I18n.text("details.fact.sourceFiles.label") -> source.allSourcePaths.map(_.toString).mkString(", ")
            ),
            notes = Vector(I18n.text("iconSourcePicker.renderer.note.normalFrame"))
          )
        )
      case other =>
        label.setText(String.valueOf(other))
        label.setIcon(EmptyIcon(28, 28))
        label.setToolTipText(null)
    label.setIconTextGap(10)
    label.setBorder(BorderFactory.createEmptyBorder(5, 6, 5, 6))
    label

  private def previewIcon(source: IconBuilderSource): Icon =
    iconCache.getOrElseUpdate(
      source,
      Sc4IconFactory
        .icon(source.icon, EntryNameRenderer.IconSize)
        .getOrElse(EmptyIcon(EntryNameRenderer.IconSize, EntryNameRenderer.IconSize))
    )

  private def sourceKindLabel(kind: IconBuilderSourceKind): String =
    kind match
      case IconBuilderSourceKind.MenuTree => I18n.text("iconSource.kind.menuTree")
      case IconBuilderSourceKind.Entry    => I18n.text("iconSource.kind.entry")

  private def escape(value: String): String =
    value
      .replace("&", "&amp;")
      .replace("<", "&lt;")
      .replace(">", "&gt;")
      .replace("\"", "&quot;")
end IconBuilderSourceRenderer

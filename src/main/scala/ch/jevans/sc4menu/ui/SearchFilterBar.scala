package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.i18n.I18n

import java.awt.{GridBagConstraints, GridBagLayout, Insets}
import java.awt.event.KeyEvent
import javax.swing.{AbstractAction, BorderFactory, JButton, JComponent, JPanel, JTextField, KeyStroke, SwingConstants, UIManager}

final class SearchFilterBar(
    placeholder: String,
    initialStatus: String,
    onSearchChanged: () => Unit,
    onFiltersRequested: JComponent => Unit,
    searchTooltip: Option[String] = None,
    filterTooltip: Option[String] = None,
    statusTooltip: Option[String] = None,
    leadingComponent: Option[JComponent] = None,
    contentInsets: Insets = Insets(8, 8, 6, 8),
    leadingComponentGap: Int = 8
) extends JPanel(GridBagLayout()):
  private val clearableSearchField = ClearableSearchField()
  val searchField: JTextField = clearableSearchField.field
  val filterButton: JButton = JButton(I18n.text("common.filters"))
  val statusLabel: PulsingLabel = PulsingLabel(initialStatus)
  private var filterLabel = I18n.text("common.filters")
  private var activeFilterCount = 0
  private var leading: Option[JComponent] = leadingComponent

  setBackground(UIManager.getColor("Table.background"))
  setBorder(BorderFactory.createEmptyBorder(contentInsets.top, contentInsets.left, contentInsets.bottom, contentInsets.right))

  searchField.putClientProperty("JTextField.placeholderText", placeholder)
  UiDialogSupport.setAccessible(
    searchField,
    placeholder,
    searchTooltip.map(HtmlTooltips.plainText).getOrElse(I18n.text("search.accessible.default"))
  )
  UiDialogSupport.onTextChanged(searchField) {
    onSearchChanged()
  }

  filterButton.addActionListener(_ => onFiltersRequested(filterButton))
  UiDialogSupport.setAccessible(
    filterButton,
    I18n.text("common.filters"),
    filterTooltip.map(HtmlTooltips.plainText).getOrElse(I18n.text("search.filters.accessible.default"))
  )
  searchTooltip.foreach(searchField.setToolTipText)
  filterTooltip.foreach(filterButton.setToolTipText)
  statusLabel.setHorizontalAlignment(SwingConstants.RIGHT)
  statusLabel.setMaximumPreferredWidth(260)
  statusLabel.setToolTipText(statusTooltip.getOrElse(initialStatus))
  UiDialogSupport.setAccessible(
    statusLabel,
    I18n.text("search.status.accessible"),
    statusTooltip.map(HtmlTooltips.plainText).getOrElse(initialStatus)
  )

  layoutComponents()

  def setLeadingComponent(component: JComponent): Unit =
    leading = Some(component)
    layoutComponents()

  def searchText: String =
    searchField.getText.trim

  def setSearchText(text: String): Unit =
    if searchField.getText != text then searchField.setText(text)

  def focusSearch(selectAll: Boolean = true): Unit =
    searchField.requestFocusInWindow()
    if selectAll then searchField.selectAll()

  def installFindShortcut(target: JComponent): Unit =
    val actionName = "focus-search-filter-bar"
    target.getInputMap(JComponent.WHEN_ANCESTOR_OF_FOCUSED_COMPONENT).put(
      KeyStroke.getKeyStroke(KeyEvent.VK_F, UiShortcuts.menuShortcutMask),
      actionName
    )
    target.getActionMap.put(
      actionName,
      new AbstractAction:
        override def actionPerformed(event: java.awt.event.ActionEvent): Unit = focusSearch()
    )

  def setStatus(text: String, busy: Boolean): Unit =
    statusLabel.setText(text)
    statusLabel.setToolTipText(text)
    statusLabel.getAccessibleContext.setAccessibleDescription(text)
    statusLabel.setBusy(busy)

  def setActiveFilterCount(count: Int): Unit =
    activeFilterCount = count
    refreshFilterButtonText()

  def setTexts(
      placeholder: String,
      filterLabel: String = I18n.text("common.filters"),
      searchTooltip: Option[String] = None,
      filterTooltip: Option[String] = None,
      statusTooltip: Option[String] = None
  ): Unit =
    this.filterLabel = filterLabel
    searchField.putClientProperty("JTextField.placeholderText", placeholder)
    UiDialogSupport.setAccessible(
      searchField,
      placeholder,
      searchTooltip.map(HtmlTooltips.plainText).getOrElse(I18n.text("search.accessible.default"))
    )
    searchTooltip.foreach(searchField.setToolTipText)
    filterTooltip.foreach(filterButton.setToolTipText)
    UiDialogSupport.setAccessible(
      filterButton,
      filterLabel,
      filterTooltip.map(HtmlTooltips.plainText).getOrElse(I18n.text("search.filters.accessible.default"))
    )
    statusTooltip.foreach { tooltip =>
      statusLabel.setToolTipText(tooltip)
      statusLabel.getAccessibleContext.setAccessibleDescription(HtmlTooltips.plainText(tooltip))
    }
    clearableSearchField.refreshLocalizedTexts()
    refreshFilterButtonText()

  private def refreshFilterButtonText(): Unit =
    filterButton.setText(if activeFilterCount > 0 then s"$filterLabel ($activeFilterCount)" else filterLabel)

  private def layoutComponents(): Unit =
    removeAll()
    val c = GridBagConstraints()
    c.gridy = 0
    c.gridx = 0
    c.insets = Insets(0, 0, 0, leadingComponentGap.max(0))
    c.weightx = 0.0
    c.fill = GridBagConstraints.NONE
    leading.foreach { component =>
      add(component, c)
      c.gridx += 1
    }

    c.weightx = 1.0
    c.fill = GridBagConstraints.HORIZONTAL
    add(clearableSearchField, c)

    c.gridx += 1
    c.weightx = 0.0
    c.fill = GridBagConstraints.NONE
    add(filterButton, c)

    c.gridx += 1
    c.insets = Insets(0, 0, 0, 0)
    add(statusLabel, c)
    revalidate()
    repaint()

  private[sc4menu] def setSearchHoverForTest(inside: Boolean): Unit =
    clearableSearchField.setHoverForTest(inside)

  private[sc4menu] def searchClearButtonForTest: JButton =
    clearableSearchField.clearButtonForTest

object SearchFilterBar:
  def apply(
      placeholder: String,
      initialStatus: String,
      onSearchChanged: () => Unit,
      onFiltersRequested: JComponent => Unit,
      searchTooltip: Option[String] = None,
      filterTooltip: Option[String] = None,
      statusTooltip: Option[String] = None,
      leadingComponent: Option[JComponent] = None,
      contentInsets: Insets = Insets(8, 8, 6, 8),
      leadingComponentGap: Int = 8
  ): SearchFilterBar =
    new SearchFilterBar(
      placeholder,
      initialStatus,
      onSearchChanged,
      onFiltersRequested,
      searchTooltip,
      filterTooltip,
      statusTooltip,
      leadingComponent,
      contentInsets,
      leadingComponentGap
    )

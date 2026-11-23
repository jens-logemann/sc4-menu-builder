package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.TreeFilterPreferences
import ch.jevans.sc4menu.i18n.I18n

import java.awt.{Color, GridBagConstraints, GridBagLayout, Insets}
import javax.swing.{BorderFactory, JButton, JLabel, JPanel, JPopupMenu, UIManager}

/** Popup presentation and bindings; preference persistence and tree refresh stay with the window. */
object TreeFilterPopup:
  def create(
      currentPreferences: () => TreeFilterPreferences,
      sourceFilter: Option[PatchSourceContentFilter],
      managedNodeCount: Int,
      updatePreferences: TreeFilterPreferences => Unit,
      clearSourceFilter: () => Unit,
      reopen: JPopupMenu => Unit
  ): JPopupMenu =
    val popup = JPopupMenu()
    popup.setBorder(BorderFactory.createLineBorder(Color(0x4f455f)))
    val content = JPanel(GridBagLayout())
    content.setBackground(UIManager.getColor("Panel.background"))
    content.setBorder(BorderFactory.createEmptyBorder(12, 12, 10, 12))
    val disabledByPatchSourceFilter =
      sourceFilter.map(_ => I18n.text("tree.filter.disabled.patchSource"))
    val disabledByCanonicalTree =
      Option.when(currentPreferences().showCanonicalOnly)(I18n.text("tree.filter.disabled.canonicalMode"))

    val canonicalOnly = FilterPopupControls.checkBox(
      label = I18n.text("tree.filter.showCanonicalTree"),
      selected = currentPreferences().showCanonicalOnly,
      tooltip =
        I18n.text("tree.filter.showCanonicalTree.tooltip"),
      enabled = sourceFilter.isEmpty,
      disabledReason = disabledByPatchSourceFilter
    ) { selected =>
      updatePreferences(currentPreferences().copy(showCanonicalOnly = selected))
      reopen(popup)
    }
    val showMenusWithInstalledEntries = FilterPopupControls.checkBox(
      label = I18n.text("tree.filter.showMenusWithInstalledEntries"),
      selected = currentPreferences().showMenusWithInstalledEntries,
      tooltip =
        I18n.text("tree.filter.showMenusWithInstalledEntries.tooltip"),
      enabled = sourceFilter.isEmpty && currentPreferences().showCanonicalOnly,
      disabledReason =
        disabledByPatchSourceFilter.orElse(Option.when(!currentPreferences().showCanonicalOnly)(I18n.text("tree.filter.disabled.enableCanonicalFirst")))
    ) { selected =>
      updatePreferences(currentPreferences().copy(showMenusWithInstalledEntries = selected))
      reopen(popup)
    }
    val hideNoEntries = FilterPopupControls.checkBox(
      label = I18n.text("tree.filter.hideNodesWithoutEntries"),
      selected = currentPreferences().hideNodesWithoutEntries,
      tooltip = I18n.text("tree.filter.hideNodesWithoutEntries.tooltip"),
      enabled = sourceFilter.isEmpty && !currentPreferences().showCanonicalOnly,
      disabledReason = disabledByPatchSourceFilter.orElse(disabledByCanonicalTree)
    ) { selected =>
      updatePreferences(currentPreferences().copy(hideNodesWithoutEntries = selected))
      reopen(popup)
    }
    val hideNoInstalled = FilterPopupControls.checkBox(
      label = I18n.text("tree.filter.hideNodesWithoutInstalledEntries"),
      selected = currentPreferences().hideNodesWithoutInstalledEntries,
      tooltip = I18n.text("tree.filter.hideNodesWithoutInstalledEntries.tooltip"),
      enabled = sourceFilter.isEmpty && !currentPreferences().showCanonicalOnly,
      disabledReason = disabledByPatchSourceFilter.orElse(disabledByCanonicalTree)
    ) { selected =>
      updatePreferences(currentPreferences().copy(hideNodesWithoutInstalledEntries = selected))
      reopen(popup)
    }
    val managedOnly = FilterPopupControls.checkBox(
      label = I18n.text("tree.filter.managedChangesOnly", managedNodeCount),
      selected = currentPreferences().showManagedOnly,
      tooltip = I18n.text("tree.filter.managedChangesOnly.tooltip"),
      enabled = sourceFilter.isEmpty && !currentPreferences().showCanonicalOnly,
      disabledReason = disabledByPatchSourceFilter.orElse(disabledByCanonicalTree)
    ) { selected =>
      updatePreferences(currentPreferences().copy(showManagedOnly = selected))
      reopen(popup)
    }
    val reset = JButton(I18n.text("common.resetFilters"))
    reset.setToolTipText(HtmlTooltips.simple(I18n.text("tree.filter.reset.title"), I18n.text("tree.filter.reset.tooltip")))
    reset.addActionListener { _ =>
      clearSourceFilter()
      updatePreferences(TreeFilterPreferences.Default)
      reopen(popup)
    }
    val clearFilters = JButton(I18n.text("common.clearFilters"))
    clearFilters.setToolTipText(HtmlTooltips.simple(I18n.text("common.clearFilters.title"), I18n.text("common.clearFilters.tooltip")))
    clearFilters.addActionListener { _ =>
      clearSourceFilter()
      updatePreferences(TreeFilterPreferences.Reveal)
      reopen(popup)
    }

    val c = GridBagConstraints()
    c.gridx = 0
    c.gridy = 0
    c.anchor = GridBagConstraints.WEST
    c.insets = Insets(0, 0, 8, 0)
    content.add(FilterPopupControls.sectionLabel(I18n.text("tree.filter.section.scope")), c)
    sourceFilter.foreach { filter =>
      c.gridy += 1
      c.insets = Insets(1, 0, 6, 0)
      val label = JLabel(I18n.text("filter.patchSource.label", filter.label))
      label.setForeground(UIManager.getColor("Label.foreground"))
      label.setToolTipText(HtmlTooltips.simple(I18n.text("filter.patchSource.active.title"), filter.relativePath.toString))
      content.add(label, c)
      c.gridy += 1
      c.insets = Insets(1, 0, 8, 0)
      val clear = JButton(I18n.text("filter.patchSource.clear"))
      clear.setToolTipText(HtmlTooltips.simple(I18n.text("filter.patchSource.clear.title"), I18n.text("filter.patchSource.clear.tree.tooltip")))
      clear.addActionListener { _ =>
        clearSourceFilter()
        reopen(popup)
      }
      content.add(clear, c)
    }
    val treeFilterCheckboxes =
      Vector(canonicalOnly) ++
        Option.when(currentPreferences().showCanonicalOnly)(showMenusWithInstalledEntries).toVector ++
        Vector(hideNoEntries, hideNoInstalled, managedOnly)
    treeFilterCheckboxes.foreach { checkbox =>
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
    popup

package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.EntryFilterPreferences
import ch.jevans.sc4menu.i18n.I18n

import java.awt.{Color, GridBagConstraints, GridBagLayout, Insets}
import javax.swing.{BorderFactory, JButton, JLabel, JPanel, JPopupMenu, UIManager}

/** Entries filter presentation; persistence, row readiness and admission remain window-owned. */
object EntryFilterPopup:
  enum Refresh:
    case Rows
    case Scope(selectFirst: Boolean)
    case ClearSource

  def create(
      currentPreferences: () => EntryFilterPreferences,
      sourceFilter: Option[PatchSourceContentFilter],
      counts: EntryFilterCounts,
      resetScope: () => Boolean,
      updatePreferences: EntryFilterPreferences => Unit,
      clearSourceFilter: () => Unit,
      refresh: (JPopupMenu, Refresh) => Unit
  ): JPopupMenu =
    val popup = JPopupMenu()
    popup.setBorder(BorderFactory.createLineBorder(Color(0x4f455f)))
    val content = JPanel(GridBagLayout())
    content.setBackground(UIManager.getColor("Panel.background"))
    content.setBorder(BorderFactory.createEmptyBorder(12, 12, 10, 12))

    val filters =
      Vector(
        Some(
          FilterPopupControls.checkBox(
            label = I18n.text("entries.filter.needsLocationReview", counts.needsLocationReview),
            selected = currentPreferences().showNeedsLocationReviewOnly,
            tooltip =
              I18n.text("entries.filter.needsLocationReview.tooltip")
          ) { selected =>
            updatePreferences(
              currentPreferences().copy(
                showNeedsLocationReviewOnly = selected
              )
            )
            refresh(popup, Refresh.Scope(selectFirst = true))
          }
        ),
        Option.when(counts.relatedFlora > 0 || currentPreferences().showRelatedFlora)(
          FilterPopupControls.checkBox(
            label = I18n.text("entries.filter.showRelatedFlora", counts.relatedFlora),
            selected = currentPreferences().showRelatedFlora,
            tooltip = I18n.text("entries.filter.showRelatedFlora.tooltip")
          ) { selected =>
            updatePreferences(currentPreferences().copy(showRelatedFlora = selected))
            refresh(popup, Refresh.Rows)
          }
        ),
        Option.when(counts.overridden > 0 || currentPreferences().showOverridden)(
          FilterPopupControls.checkBox(
            label = I18n.text("entries.filter.showOverridden", counts.overridden),
            selected = currentPreferences().showOverridden,
            tooltip = I18n.text("entries.filter.showOverridden.tooltip")
          ) { selected =>
            updatePreferences(currentPreferences().copy(showOverridden = selected))
            refresh(popup, Refresh.Rows)
          }
        ),
        Option.when(counts.blocked > 0 || currentPreferences().showBlocked)(
          FilterPopupControls.checkBox(
            label = I18n.text("entries.filter.showBlocked", counts.blocked),
            selected = currentPreferences().showBlocked,
            tooltip = I18n.text("entries.filter.showBlocked.tooltip")
          ) { selected =>
            updatePreferences(currentPreferences().copy(showBlocked = selected))
            refresh(popup, Refresh.Rows)
          }
        ),
        Option.when(counts.notInstalled > 0 || currentPreferences().showNotInstalled)(
          FilterPopupControls.checkBox(
            label = I18n.text("entries.filter.showNotInstalled", counts.notInstalled),
            selected = currentPreferences().showNotInstalled,
            tooltip = I18n.text("entries.filter.showNotInstalled.tooltip")
          ) { selected =>
            updatePreferences(currentPreferences().copy(showNotInstalled = selected))
            refresh(popup, Refresh.Rows)
          }
        ),
        Option.when(counts.managed > 0 || currentPreferences().showManagedOnly)(
          FilterPopupControls.checkBox(
            label = I18n.text("entries.filter.managedChangesOnly", counts.managed),
            selected = currentPreferences().showManagedOnly,
            tooltip = I18n.text("entries.filter.managedChangesOnly.tooltip")
          ) { selected =>
            updatePreferences(currentPreferences().copy(showManagedOnly = selected))
            refresh(popup, Refresh.Rows)
          }
        )
      ).flatten

    val reset = JButton(I18n.text("common.resetFilters"))
    reset.setToolTipText(HtmlTooltips.simple(I18n.text("entries.filter.reset.title"), I18n.text("entries.filter.reset.tooltip")))
    reset.addActionListener { _ =>
      val scopeAfterReset = resetScope()
      clearSourceFilter()
      updatePreferences(EntryFilterPreferences.defaultForEntryScope(scopeAfterReset))
      refresh(popup, Refresh.Scope(selectFirst = false))
    }
    val clearFilters = JButton(I18n.text("common.clearFilters"))
    clearFilters.setToolTipText(HtmlTooltips.simple(I18n.text("common.clearFilters.title"), I18n.text("common.clearFilters.tooltip")))
    clearFilters.addActionListener { _ =>
      val scopeAfterClear = resetScope()
      clearSourceFilter()
      updatePreferences(EntryFilterPreferences.Clear(filterBySelectedMenu = scopeAfterClear))
      refresh(popup, Refresh.Scope(selectFirst = false))
    }

    val c = GridBagConstraints()
    c.gridx = 0
    c.gridy = 0
    c.anchor = GridBagConstraints.WEST
    c.insets = Insets(0, 0, 8, 0)
    content.add(FilterPopupControls.sectionLabel(I18n.text("entries.filter.section")), c)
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
      clear.setToolTipText(HtmlTooltips.simple(I18n.text("filter.patchSource.clear.title"), I18n.text("filter.patchSource.clear.entries.tooltip")))
      clear.addActionListener { _ =>
        refresh(popup, Refresh.ClearSource)
      }
      content.add(clear, c)
    }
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
    popup

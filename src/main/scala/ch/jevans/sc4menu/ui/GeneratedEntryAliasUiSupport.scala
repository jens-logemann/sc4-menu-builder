package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.ManagedGeneratedEntryAlias
import ch.jevans.sc4menu.menu.{GeneratedEntryAlias, GeneratedEntryAliasReservations, GeneratedMenuButton}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.workspace.MenuBuilderSnapshot

object GeneratedEntryAliasUiSupport:
  def reservations(
      value: MenuBuilderSnapshot,
      generatedButtons: Vector[GeneratedMenuButton],
      generatedAliases: Vector[ManagedGeneratedEntryAlias]
  ): GeneratedEntryAliasReservations =
    val pluginTgis =
      value.loadedMenuMetadata.map(_.pluginTgiIndex.occurrencesByTgi.keySet).getOrElse(value.submenuTgiIndex.occurrencesByTgi.keySet)
    val coreTgis =
      value.coreMenuIconIndex.packages.iterator
        .flatMap(_.index.entries.iterator.map(_.tgi))
        .toSet
    val generatedButtonTgis =
      generatedButtons.flatMap(button => GeneratedMenuButton.generatedTgis(button.id))
    val aliasTgis =
      generatedAliases.map(_.alias.entryTgi)

    GeneratedEntryAliasReservations(pluginTgis ++ coreTgis ++ generatedButtonTgis ++ aliasTgis)

  def outputTgis(alias: GeneratedEntryAlias): Set[TgiKey] =
    Set(alias.entryTgi)

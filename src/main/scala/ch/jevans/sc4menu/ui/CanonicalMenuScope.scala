package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.model.TopLevelMenuIds
import ch.jevans.sc4menu.workspace.MenuBuilderSnapshot

import java.nio.file.Path
import java.util.Locale

object CanonicalMenuScope:
  def parentIds(value: MenuBuilderSnapshot, managedParentIds: Set[String]): Set[String] =
    coreGameParentIds ++
      configuredCanonicalTreeIds(value) ++
      standardSubmenusDllParentIds(value) ++
      managedParentIds

  private def coreGameParentIds: Set[String] =
    TopLevelMenuIds.LabelByHex.keySet

  private def configuredCanonicalTreeIds(value: MenuBuilderSnapshot): Set[String] =
    value.canonicalTree.map(_.knownButtonIds).getOrElse(Set.empty)

  private def standardSubmenusDllParentIds(value: MenuBuilderSnapshot): Set[String] =
    val effective = value.topology.buttons
    val duplicates = value.topology.duplicateButtonIds.valuesIterator.flatten.toVector
    (effective ++ duplicates)
      .iterator
      .filter(button => isStandardSubmenusDllPath(button.relativePath))
      .flatMap(_.id)
      .toSet

  private def isStandardSubmenusDllPath(path: Path): Boolean =
    val normalized = path.toString.replace('\\', '/').toLowerCase(Locale.ROOT)
    normalized.contains("memo.submenus-dll") || normalized.contains("submenus-dll")
end CanonicalMenuScope

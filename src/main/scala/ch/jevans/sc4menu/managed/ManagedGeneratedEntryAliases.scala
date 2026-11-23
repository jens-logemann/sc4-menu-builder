package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.menu.GeneratedEntryAlias
import ch.jevans.sc4menu.model.TgiKey

final case class ManagedGeneratedEntryAlias(changeId: String, alias: GeneratedEntryAlias):
  def label: String =
    alias.label

  def outputTgis: Set[TgiKey] =
    Set(alias.entryTgi)

object ManagedGeneratedEntryAliases:
  def fromProject(project: ManagedMenuProject, exportSetId: Option[String] = None): Vector[ManagedGeneratedEntryAlias] =
    project.enabledChanges(exportSetId).collect {
      case ManagedMenuChange(id, ManagedMenuOperation.CreateEntryAlias(alias), _, _) =>
        ManagedGeneratedEntryAlias(id, alias)
    }

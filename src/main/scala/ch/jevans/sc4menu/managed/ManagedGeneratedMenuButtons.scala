package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.dbpf.{DbpfLTextResource, DbpfPngResource}
import ch.jevans.sc4menu.menu.{GeneratedMenuButton, LocatedSubmenuButton}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.resource.DisplayResourcePlan

import java.time.Instant
import java.nio.file.Path

final case class ManagedGeneratedMenuButton(changeId: String, button: GeneratedMenuButton, updatedAt: Option[Instant] = None):
  def label: String =
    button.spec.name

  def outputTgis: Set[TgiKey] =
    GeneratedMenuButton.generatedTgis(button.id).toSet

  def located(relativePath: Path): LocatedSubmenuButton =
    LocatedSubmenuButton(button.definition, relativePath)

object ManagedGeneratedMenuButtons:
  def fromProject(project: ManagedMenuProject, exportSetId: Option[String] = None): Vector[ManagedGeneratedMenuButton] =
    project.enabledChanges(exportSetId).collect {
      case ManagedMenuChange(id, ManagedMenuOperation.CreateButton(button), _, metadata) =>
        ManagedGeneratedMenuButton(id, button, Some(metadata.updatedAt))
    }

  def toResourcePlan(buttons: Vector[ManagedGeneratedMenuButton]): DisplayResourcePlan =
    DisplayResourcePlan(
      patches = Vector.empty,
      ltexts = buttons.flatMap(button =>
        Vector(
          DbpfLTextResource(button.button.nameTgi, button.button.spec.name),
          DbpfLTextResource(button.button.descriptionTgi, button.button.spec.description)
        )
      ),
      pngs = buttons.map(button => DbpfPngResource(button.button.iconTgi, button.button.spec.iconPng.toArray))
    )

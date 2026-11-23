package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.dbpf.ImageResourceSnapshot
import ch.jevans.sc4menu.managed.{ManagedGeneratedMenuButton, ManagedMenuProject}
import ch.jevans.sc4menu.menu.{GeneratedMenuButton, GeneratedMenuButtonReservations, LocatedSubmenuButton, MenuDisplayOrdering}
import ch.jevans.sc4menu.model.{ResourceKind, TgiKey}
import ch.jevans.sc4menu.workspace.MenuBuilderSnapshot

import java.nio.file.Path

object GeneratedMenuButtonUiSupport:
  final case class TreeOverlay(
      childrenByParentId: Map[String, Vector[LocatedSubmenuButton]],
      buttonStates: Map[TgiKey, MenuTreeButtonState],
      pinnedParentIds: Set[String]
  )

  def outputRelativePath(pluginsFolder: Path, outputFolder: Path): Path =
    val output = outputFolder.resolve(ManagedMenuProject.DefaultOutputFileName).toAbsolutePath.normalize()
    val plugins = pluginsFolder.toAbsolutePath.normalize()
    try plugins.relativize(output).normalize()
    catch case _: IllegalArgumentException => output

  def locatedButtons(
      generatedButtons: Vector[ManagedGeneratedMenuButton],
      relativePath: Path
  ): Vector[LocatedSubmenuButton] =
    generatedButtons.map(_.located(relativePath))

  def treeOverlayFromEffectiveChildren(
      effectiveChildren: Map[String, Vector[LocatedSubmenuButton]],
      scannedChildren: Map[String, Vector[LocatedSubmenuButton]],
      generatedButtons: Vector[ManagedGeneratedMenuButton],
      relativePath: Path
  ): TreeOverlay =
    val scannedButtons = scannedChildren.valuesIterator.flatten.toVector
    val locatedGenerated = locatedButtons(generatedButtons, relativePath)
    val staleOutputButtons =
      scannedButtons.filter(button =>
        samePath(button.relativePath, relativePath) &&
          !locatedGenerated.exists(generated => sameButton(button, generated))
      )
    val children =
      effectiveChildren.view
        .mapValues(buttons => buttons.distinctBy(buttonIdentity).sortBy(MenuDisplayOrdering.buttonSortKey))
        .toMap
    if generatedButtons.isEmpty && staleOutputButtons.isEmpty then TreeOverlay(children, Map.empty, Set.empty)
    else
      val scannedIdentities = scannedButtons.map(buttonIdentity).toSet
      val states =
        staleOutputButtons.map(button => button.definition.entryTgi -> MenuTreeButtonState.ManagedStaleOutput).toMap ++
          generatedButtons.map { generated =>
            val state =
              if scannedIdentities.contains(buttonIdentity(generated.located(relativePath))) then MenuTreeButtonState.ManagedSaved
              else MenuTreeButtonState.ManagedPending
            generated.button.entryTgi -> state
          }.toMap
      TreeOverlay(
        childrenByParentId = children,
        buttonStates = states,
        pinnedParentIds = generatedButtons.map(_.button.buttonIdHex).toSet ++ staleOutputButtons.flatMap(_.id).toSet
      )

  private def sameButton(left: LocatedSubmenuButton, right: LocatedSubmenuButton): Boolean =
    buttonIdentity(left) == buttonIdentity(right)

  private def buttonIdentity(button: LocatedSubmenuButton): Either[TgiKey, String] =
    button.id match
      case Some(id) => Right(id)
      case None     => Left(button.definition.entryTgi)

  private def samePath(left: Path, right: Path): Boolean =
    left.normalize().toString == right.normalize().toString

  def iconSnapshot(button: GeneratedMenuButton): ImageResourceSnapshot =
    ImageResourceSnapshot(
      entryTgi = button.iconTgi,
      kind = ResourceKind.PngImage,
      byteSize = button.spec.iconPng.size,
      width = Some(176),
      height = Some(44),
      bytes = button.spec.iconPng.toArray
    )

  def reservations(
      value: MenuBuilderSnapshot,
      generatedButtons: Vector[ManagedGeneratedMenuButton]
  ): GeneratedMenuButtonReservations =
    val buttonIds =
      value.topology.buttons.flatMap(_.id.flatMap(ch.jevans.sc4menu.model.Hex.parseU32(_).toOption)).toSet ++
        generatedButtons.map(_.button.id)
    val existingPluginTgis =
      value.loadedMenuMetadata.map(_.pluginTgiIndex.occurrencesByTgi.keySet).getOrElse(value.submenuTgiIndex.occurrencesByTgi.keySet)
    val tgis =
      existingPluginTgis ++ generatedButtons.flatMap(_.outputTgis)
    GeneratedMenuButtonReservations(buttonIds = buttonIds, tgis = tgis)

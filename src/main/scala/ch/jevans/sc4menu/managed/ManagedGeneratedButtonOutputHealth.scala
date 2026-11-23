package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.dbpf.{DbpfIndexReader, DbpfPropertyValue, ExemplarPropertySnapshot}
import ch.jevans.sc4menu.menu.GeneratedMenuButton
import ch.jevans.sc4menu.model.{ExemplarTypes, Hex, ItemButtonClass, ResourceKind, Sc4SubmenuProperties, TgiKey}

import java.nio.file.{Files, Path}

final case class ManagedGeneratedButtonOutputFindings(
    staleButtons: Int,
    extraButtons: Int,
    staleChangeIds: Set[String],
    diagnostics: Vector[String]
)

object ManagedGeneratedButtonOutputFindings:
  val Empty: ManagedGeneratedButtonOutputFindings =
    ManagedGeneratedButtonOutputFindings(
      staleButtons = 0,
      extraButtons = 0,
      staleChangeIds = Set.empty,
      diagnostics = Vector.empty
    )

object ManagedGeneratedButtonOutputHealth:
  private val InterestingProperties: Set[Int] =
    Set(
      Sc4SubmenuProperties.ExemplarType,
      Sc4SubmenuProperties.ExemplarName,
      Sc4SubmenuProperties.ItemButtonClass,
      Sc4SubmenuProperties.ItemButtonId,
      Sc4SubmenuProperties.ItemSubmenuParentId,
      Sc4SubmenuProperties.ItemOrder,
      Sc4SubmenuProperties.ItemIcon,
      Sc4SubmenuProperties.UserVisibleNameKey,
      Sc4SubmenuProperties.ItemDescriptionKey
    )

  def evaluate(
      expectedButtons: Vector[ManagedGeneratedMenuButton],
      outputFiles: Vector[Path]
  ): ManagedGeneratedButtonOutputFindings =
    val existingOutputFiles = outputFiles.filter(Files.exists(_))
    if expectedButtons.isEmpty && existingOutputFiles.isEmpty then ManagedGeneratedButtonOutputFindings.Empty
    else if existingOutputFiles.isEmpty then
      ManagedGeneratedButtonOutputFindings(
        staleButtons = expectedButtons.size,
        extraButtons = 0,
        staleChangeIds = expectedButtons.map(_.changeId).toSet,
        diagnostics = Vector.empty
      )
    else
      val read = readOutput(existingOutputFiles)
      val staleIds =
        expectedButtons.collect {
          case expected if !matchesExpectedButton(read, expected.button) => expected.changeId
        }.toSet
      val expectedTgis = expectedButtons.map(_.button.entryTgi).toSet
      val extraButtons = read.buttons.keySet.diff(expectedTgis).size
      ManagedGeneratedButtonOutputFindings(
        staleButtons = staleIds.size,
        extraButtons = extraButtons,
        staleChangeIds = staleIds,
        diagnostics = read.diagnostics
      )

  private def readOutput(outputFiles: Vector[Path]): OutputRead =
    val buttons = scala.collection.mutable.LinkedHashMap.empty[TgiKey, ExemplarPropertySnapshot]
    val ltexts = scala.collection.mutable.LinkedHashMap.empty[TgiKey, String]
    val pngs = scala.collection.mutable.LinkedHashMap.empty[TgiKey, Vector[Byte]]
    val diagnostics = Vector.newBuilder[String]

    outputFiles.foreach { output =>
      DbpfIndexReader.readExemplarSnapshotsDetailed(output, InterestingProperties) match
        case Right(resources) =>
          diagnostics ++= resources.failures.map(f => s"${f.diagnostic(output).message}: $output")
          resources.snapshots
            .filter(snapshot =>
              snapshot.entryTgi.tid == TgiKey.ExemplarType &&
                snapshot.entryTgi.gid == GeneratedMenuButton.ExemplarGroupId &&
                !snapshot.isCohort
            )
            .foreach(snapshot => buttons += snapshot.entryTgi -> snapshot)
        case Left(diagnostic) =>
          diagnostics += s"${diagnostic.message}: $output"

      DbpfIndexReader.readLTextsDetailed(output) match
        case Right(resources) =>
          diagnostics ++= resources.failures.map(f => s"${f.diagnostic(output).message}: $output")
          resources.snapshots.foreach(resource => ltexts += resource.entryTgi -> resource.text)
        case Left(diagnostic) =>
          diagnostics += s"${diagnostic.message}: $output"

      DbpfIndexReader.readImageResourcesDetailed(output) match
        case Right(resources) =>
          diagnostics ++= resources.failures.map(f => s"${f.diagnostic(output).message}: $output")
          resources.snapshots
            .filter(_.kind == ResourceKind.PngImage)
            .foreach(resource => pngs += resource.entryTgi -> resource.bytes.toVector)
        case Left(diagnostic) =>
          diagnostics += s"${diagnostic.message}: $output"
    }

    OutputRead(buttons.toMap, ltexts.toMap, pngs.toMap, diagnostics.result())

  private def matchesExpectedButton(read: OutputRead, button: GeneratedMenuButton): Boolean =
    read.buttons.get(button.entryTgi).exists(exemplarMatches(_, button)) &&
      read.ltexts.get(button.nameTgi).contains(button.spec.name) &&
      read.ltexts.get(button.descriptionTgi).contains(button.spec.description) &&
      read.pngs.get(button.iconTgi).contains(button.spec.iconPng)

  private def exemplarMatches(snapshot: ExemplarPropertySnapshot, button: GeneratedMenuButton): Boolean =
    snapshot.parent == TgiKey(0, 0, 0) &&
      singleU32(snapshot, Sc4SubmenuProperties.ExemplarType).contains(ExemplarTypes.MiscCatalog) &&
      singleString(snapshot, Sc4SubmenuProperties.ExemplarName).contains(button.spec.name) &&
      singleU32(snapshot, Sc4SubmenuProperties.ItemButtonClass).contains(ItemButtonClass.SubmenuButton.id) &&
      singleU32(snapshot, Sc4SubmenuProperties.ItemButtonId).contains(button.id) &&
      singleU32(snapshot, Sc4SubmenuProperties.ItemSubmenuParentId).contains(button.spec.parentId) &&
      singleU32(snapshot, Sc4SubmenuProperties.ItemOrder).contains(button.spec.itemOrder) &&
      singleU32(snapshot, Sc4SubmenuProperties.ItemIcon).contains(button.id) &&
      multiU32(snapshot, Sc4SubmenuProperties.UserVisibleNameKey).contains(Vector(button.nameTgi.tid, button.nameTgi.gid, button.nameTgi.iid)) &&
      multiU32(snapshot, Sc4SubmenuProperties.ItemDescriptionKey).contains(Vector(button.descriptionTgi.tid, button.descriptionTgi.gid, button.descriptionTgi.iid))

  private def singleU32(snapshot: ExemplarPropertySnapshot, propertyId: Int): Option[Int] =
    snapshot.property(propertyId).collect {
      case DbpfPropertyValue.Single(value) => Hex.parseU32(value).toOption
    }.flatten

  private def multiU32(snapshot: ExemplarPropertySnapshot, propertyId: Int): Option[Vector[Int]] =
    snapshot.property(propertyId).collect {
      case DbpfPropertyValue.Multi(values) => values.map(Hex.parseU32(_).toOption)
    }.flatMap { values =>
      Option.when(values.forall(_.nonEmpty))(values.flatten)
    }

  private def singleString(snapshot: ExemplarPropertySnapshot, propertyId: Int): Option[String] =
    snapshot.property(propertyId).collect {
      case DbpfPropertyValue.Single(value) => value
    }

  private final case class OutputRead(
      buttons: Map[TgiKey, ExemplarPropertySnapshot],
      ltexts: Map[TgiKey, String],
      pngs: Map[TgiKey, Vector[Byte]],
      diagnostics: Vector[String]
  )

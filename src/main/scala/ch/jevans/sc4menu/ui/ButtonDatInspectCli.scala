package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.dbpf.{DbpfIndexReader, DbpfPropertyValue}
import ch.jevans.sc4menu.menu.{SubmenuDefinitions, SubmenuPackageDiscovery}
import ch.jevans.sc4menu.model.{ResourceKind, Sc4SubmenuProperties}

import java.nio.file.Path

object ButtonDatInspectCli:
  private val InspectProperties: Set[Int] =
    SubmenuPackageDiscovery.InterestingProperties ++
      Set(
        Sc4SubmenuProperties.ExemplarType,
        Sc4SubmenuProperties.ExemplarName,
        Sc4SubmenuProperties.OccupantGroups,
        Sc4SubmenuProperties.ItemSubmenu
      )

  def main(args: Array[String]): Unit =
    args.toVector match
      case Vector() =>
        println("Usage: runMain ch.jevans.sc4menu.ui.ButtonDatInspectCli <button-dat-path>")
      case rawPathParts =>
        inspect(Path.of(rawPathParts.mkString(" ")))

  private def inspect(path: Path): Unit =
    println(s"Button DAT: $path")

    DbpfIndexReader.readIndex(path) match
      case Right(index) =>
        println(s"Entries: ${index.entries.size}")
        index.entries.foreach { entry =>
          println(s"- ${entry.kind}: ${entry.tgi.display} label='${entry.label}'")
        }
      case Left(diagnostic) =>
        println(s"Index diagnostic: ${diagnostic.severity}/${diagnostic.code}: ${diagnostic.message}")

    println()
    println("Submenu exemplar/cohort properties:")
    DbpfIndexReader.readExemplarSnapshots(path, InspectProperties) match
      case Right(snapshots) if snapshots.nonEmpty =>
        snapshots.foreach { snapshot =>
          println(s"- ${kind(snapshot.isCohort)} ${snapshot.entryTgi.display} parent=${snapshot.parent.display}")
          SubmenuDefinitions.button(snapshot).foreach { button =>
            println(s"  decoded button id=${button.buttonId.getOrElse("?")} parent=${button.parentId.getOrElse("?")}")
          }
          Seq(
            Sc4SubmenuProperties.ExemplarPatchTargets -> "ExemplarPatchTargets",
            Sc4SubmenuProperties.ExemplarType -> "ExemplarType",
            Sc4SubmenuProperties.ExemplarName -> "ExemplarName",
            Sc4SubmenuProperties.OccupantGroups -> "OccupantGroups",
            Sc4SubmenuProperties.BuildingSubmenus -> "BuildingSubmenus",
            Sc4SubmenuProperties.ItemSubmenu -> "ItemSubmenu",
            Sc4SubmenuProperties.ItemButtonId -> "ItemButtonId",
            Sc4SubmenuProperties.ItemSubmenuParentId -> "ItemSubmenuParentId",
            Sc4SubmenuProperties.ItemButtonClass -> "ItemButtonClass",
            Sc4SubmenuProperties.ItemOrder -> "ItemOrder",
            Sc4SubmenuProperties.ItemIcon -> "ItemIcon",
            Sc4SubmenuProperties.UserVisibleNameKey -> "UserVisibleNameKey",
            Sc4SubmenuProperties.ItemDescriptionKey -> "ItemDescriptionKey"
          ).foreach { case (propertyId, name) =>
            snapshot.property(propertyId).foreach(value => println(s"  $name=${display(value)}"))
          }
        }
      case Right(_) =>
        println("- no exemplar/cohort entries")
      case Left(diagnostic) =>
        println(s"- diagnostic: ${diagnostic.severity}/${diagnostic.code}: ${diagnostic.message}")

    println()
    println("LText resources:")
    DbpfIndexReader.readLTextsDetailed(path) match
      case Right(read) =>
        if read.snapshots.isEmpty then println(if read.failures.isEmpty then "- none" else "- no readable LText resources")
        read.failures.foreach(f => println(s"- diagnostic: ${f.diagnostic(path).message}"))
        read.snapshots.foreach { text =>
          println(s"- ${text.entryTgi.display}: ${text.text}")
        }
      case Left(diagnostic) =>
        println(s"- diagnostic: ${diagnostic.severity}/${diagnostic.code}: ${diagnostic.message}")

    println()
    println("Image resources:")
    DbpfIndexReader.readImageResourcesDetailed(path) match
      case Right(read) =>
        if read.snapshots.isEmpty then println(if read.failures.isEmpty then "- none" else "- no readable image resources")
        read.failures.foreach(f => println(s"- diagnostic: ${f.diagnostic(path).message}"))
        read.snapshots.foreach { image =>
          val dimensions = (image.width, image.height) match
            case (Some(width), Some(height)) => s", ${width}x$height"
            case _                           => ""
          println(s"- ${image.kind} ${image.entryTgi.display}: ${image.byteSize} bytes$dimensions")
        }
      case Left(diagnostic) =>
        println(s"- diagnostic: ${diagnostic.severity}/${diagnostic.code}: ${diagnostic.message}")

  private def display(value: DbpfPropertyValue): String =
    value match
      case DbpfPropertyValue.Single(atom)  => atom
      case DbpfPropertyValue.Multi(values) => values.mkString("[", ", ", "]")

  private def kind(isCohort: Boolean): String =
    if isCohort then ResourceKind.Cohort.toString else ResourceKind.Exemplar.toString

package ch.jevans.sc4menu.managed

import ManagedProjectFields.{booleanProperty, entryProperty, instantProperty, intProperty, readCollection, required, writeEntry}
import java.util.Properties

/** Project schema envelope; stream ownership and filesystem persistence belong to ManagedProjectStore. */
private[managed] object ManagedProjectCodec:
  def decode(props: Properties): Either[String, ManagedMenuProject] =
    for
      schemaVersion <- intProperty(props, "schemaVersion")
      _ <- Either.cond(
        schemaVersion >= ManagedMenuProject.MinimumSupportedSchemaVersion && schemaVersion <= ManagedMenuProject.SchemaVersion,
        (),
        s"Unsupported managed project schema version $schemaVersion"
      )
      projectId <- required(props, "projectId")
      changes <- readChanges(props, schemaVersion)
      exportSets <- readExportSets(props)
      locationReviews <- readLocationReviews(props, schemaVersion)
      draftOverlay <- readDraftOverlay(props, schemaVersion)
    yield
      val project = ManagedMenuProject(ManagedMenuProject.SchemaVersion, projectId, changes, exportSets, locationReviews, draftOverlay)
      draftOverlay match
        case Some(overlay) => ManagedMenuProject.rebuildDraftOverlay(project, overlay)
        case None          => project.normalizedSemanticChanges

  def encode(project: ManagedMenuProject): Properties =
    val props = Properties()
    props.setProperty("schemaVersion", project.schemaVersion.toString)
    props.setProperty("projectId", project.projectId)
    writeChanges(props, "change", project.changes)
    writeExportSets(props, "exportSet", project.exportSets)
    project.draftOverlay match
      case Some(overlay) =>
        props.setProperty("draftOverlay.present", "true")
        writeChanges(props, "draftOverlay.baseline.change", overlay.baselineChanges)
        writeExportSets(props, "draftOverlay.baseline.exportSet", overlay.baselineExportSets)
        writeChanges(props, "draftOverlay.change", overlay.changes)
      case None =>
        props.setProperty("draftOverlay.present", "false")
    props.setProperty("locationReview.count", project.locationReviews.size.toString)
    project.locationReviews.zipWithIndex.foreach { case (review, index) =>
      val prefix = s"locationReview.$index"
      props.setProperty(s"$prefix.parentId", review.parentId)
      props.setProperty(s"$prefix.reviewedAt", review.reviewedAt.toString)
      props.setProperty(s"$prefix.sessionId", review.sessionId)
      writeEntry(props, s"$prefix.entry", review.entry)
    }
    props

  private def writeChanges(props: Properties, prefix: String, changes: Vector[ManagedMenuChange]): Unit =
    props.setProperty(s"$prefix.count", changes.size.toString)
    changes.zipWithIndex.foreach { case (change, index) =>
      val changePrefix = s"$prefix.$index"
      props.setProperty(s"$changePrefix.id", change.id)
      props.setProperty(s"$changePrefix.enabled", change.enabled.toString)
      props.setProperty(s"$changePrefix.createdAt", change.metadata.createdAt.toString)
      props.setProperty(s"$changePrefix.updatedAt", change.metadata.updatedAt.toString)
      props.setProperty(s"$changePrefix.sessionId", change.metadata.sessionId)
      ManagedProjectOperationCodec.writeOperation(props, changePrefix, change.operation)
    }

  private def writeExportSets(props: Properties, prefix: String, exportSets: Vector[ManagedExportSet]): Unit =
    props.setProperty(s"$prefix.count", exportSets.size.toString)
    exportSets.zipWithIndex.foreach { case (exportSet, index) =>
      val exportSetPrefix = s"$prefix.$index"
      props.setProperty(s"$exportSetPrefix.id", exportSet.id)
      props.setProperty(s"$exportSetPrefix.label", exportSet.label)
      props.setProperty(s"$exportSetPrefix.outputFileName", exportSet.outputFileName)
      props.setProperty(s"$exportSetPrefix.enabled", exportSet.enabled.toString)
      props.setProperty(s"$exportSetPrefix.change.count", exportSet.changeIds.size.toString)
      exportSet.changeIds.zipWithIndex.foreach { case (changeId, changeIndex) =>
        props.setProperty(s"$exportSetPrefix.change.$changeIndex.id", changeId)
      }
    }

  private def readChanges(props: Properties, schemaVersion: Int): Either[String, Vector[ManagedMenuChange]] =
    readChanges(props, "change", schemaVersion)

  private def readChanges(props: Properties, prefix: String, schemaVersion: Int): Either[String, Vector[ManagedMenuChange]] =
    readCollection(props, s"$prefix.count") { index =>
      val changePrefix = s"$prefix.$index"
      for
        id <- required(props, s"$changePrefix.id")
        enabled <- booleanProperty(props, s"$changePrefix.enabled")
        metadata <- readChangeMetadata(props, changePrefix, schemaVersion)
        operation <- ManagedProjectOperationCodec.readOperation(props, changePrefix, schemaVersion)
      yield ManagedMenuChange(id, operation, enabled, metadata)
    }

  private def readChangeMetadata(
      props: Properties,
      prefix: String,
      schemaVersion: Int
  ): Either[String, ManagedChangeMetadata] =
    if schemaVersion < 2 then
      Right(ManagedChangeMetadata.Legacy)
    else
      for
        createdAt <- instantProperty(props, s"$prefix.createdAt")
        updatedAt <- instantProperty(props, s"$prefix.updatedAt")
        sessionId <- required(props, s"$prefix.sessionId")
      yield ManagedChangeMetadata(createdAt, updatedAt, sessionId)

  private def readExportSets(props: Properties): Either[String, Vector[ManagedExportSet]] =
    readExportSets(props, "exportSet")

  private def readExportSets(props: Properties, prefix: String): Either[String, Vector[ManagedExportSet]] =
    readCollection(props, s"$prefix.count") { index =>
      val exportSetPrefix = s"$prefix.$index"
      for
        id <- required(props, s"$exportSetPrefix.id")
        label <- required(props, s"$exportSetPrefix.label")
        outputFileName <- required(props, s"$exportSetPrefix.outputFileName")
        enabled <- booleanProperty(props, s"$exportSetPrefix.enabled")
        changeIds <- readChangeIds(props, exportSetPrefix)
      yield ManagedExportSet(id, label, outputFileName, changeIds, enabled)
    }

  private def readDraftOverlay(props: Properties, schemaVersion: Int): Either[String, Option[ManagedDraftOverlay]] =
    if schemaVersion < 12 then Right(None)
    else
      booleanProperty(props, "draftOverlay.present").flatMap {
        case false => Right(None)
        case true =>
          for
            baselineChanges <- readChanges(props, "draftOverlay.baseline.change", schemaVersion)
            baselineExportSets <- readExportSets(props, "draftOverlay.baseline.exportSet")
            changes <- readChanges(props, "draftOverlay.change", schemaVersion)
          yield Some(ManagedDraftOverlay(baselineChanges, baselineExportSets, changes))
      }

  private def readLocationReviews(props: Properties, schemaVersion: Int): Either[String, Vector[ManagedEntryLocationReview]] =
    if schemaVersion < 10 then Right(Vector.empty)
    else
      readCollection(props, "locationReview.count") { index =>
        val prefix = s"locationReview.$index"
        for
          parentId <- required(props, s"$prefix.parentId")
          entry <- entryProperty(props, s"$prefix.entry")
          reviewedAt <- instantProperty(props, s"$prefix.reviewedAt")
          sessionId <- required(props, s"$prefix.sessionId")
        yield ManagedEntryLocationReview(parentId, entry, reviewedAt, sessionId)
      }

  private def readChangeIds(props: Properties, prefix: String): Either[String, Vector[String]] =
    readCollection(props, s"$prefix.change.count")(index => required(props, s"$prefix.change.$index.id"))

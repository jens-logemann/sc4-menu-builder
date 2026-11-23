package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.ManagedMenuProject

import java.nio.charset.StandardCharsets
import java.security.MessageDigest

object EntryRowSearchContextFingerprint:
  val Empty = "managed:none"

  def forProject(project: ManagedMenuProject): String =
    val digest = MessageDigest.getInstance("SHA-256")
    update(digest, "schema", project.schemaVersion.toString)
    update(digest, "project", project.projectId)
    project.changes.foreach { change =>
      update(digest, "change", change.enabled.toString)
      update(digest, "operation", change.operation.semanticKey)
    }
    project.exportSets.foreach { exportSet =>
      update(digest, "exportSet", exportSet.id)
      update(digest, "exportSetEnabled", exportSet.enabled.toString)
      update(digest, "exportSetFile", exportSet.outputFileName)
      exportSet.changeIds.foreach(update(digest, "exportSetChange", _))
    }
    // Location-review markers are projection state. Row snapshots do not persist
    // final review labels, so they can be safely reprojected with fresh markers.
    "managed:" + digest.digest().map(byte => f"${byte & 0xff}%02x").mkString

  private def update(digest: MessageDigest, label: String, value: String): Unit =
    digest.update(label.getBytes(StandardCharsets.UTF_8))
    digest.update(0.toByte)
    digest.update(value.getBytes(StandardCharsets.UTF_8))
    digest.update(0.toByte)
end EntryRowSearchContextFingerprint

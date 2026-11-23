package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.{ManagedEntryLocationReview, ManagedMenuProject}
import ch.jevans.sc4menu.menu.{MenuEntryRef, PatchTargetReference, PatchedItemKind}
import ch.jevans.sc4menu.ui.EntryRowSearchContextFingerprint

import java.time.Instant

class EntryRowSearchContextFingerprintSuite extends munit.FunSuite:
  test("location-review markers do not invalidate reusable all-entry row snapshots") {
    val project = emptyProject
    val reviewed =
      project.copy(
        locationReviews = Vector(
          ManagedEntryLocationReview(
            parentId = "0x00000003",
            entry = MenuEntryRef(PatchedItemKind.Building, PatchTargetReference(0x11111111, 0x22222222), None),
            reviewedAt = Instant.parse("2026-06-30T12:00:00Z"),
            sessionId = "review"
          )
        )
      )

    assertEquals(
      EntryRowSearchContextFingerprint.forProject(reviewed),
      EntryRowSearchContextFingerprint.forProject(project)
    )
  }

  test("managed export context still invalidates all-entry row snapshots") {
    val project = emptyProject
    val withExportSet = project.withDefaultExportSet(outputFileName = "alternate-output.dat")

    assertNotEquals(
      EntryRowSearchContextFingerprint.forProject(withExportSet),
      EntryRowSearchContextFingerprint.forProject(project)
    )
  }

  private def emptyProject: ManagedMenuProject =
    ManagedMenuProject(
      schemaVersion = ManagedMenuProject.SchemaVersion,
      projectId = "project",
      changes = Vector.empty,
      exportSets = Vector.empty
    )

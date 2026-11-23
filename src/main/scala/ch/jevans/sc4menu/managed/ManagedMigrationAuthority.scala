package ch.jevans.sc4menu.managed

import java.nio.file.Path

/** Tokens and stable output declarations only; ordinary draft saves may advance current load. */
private[sc4menu] final class ManagedMigrationAuthority private[managed] (
    private[managed] val owner: ManagedProjectSession,
    private[managed] val lifetime: AnyRef,
    private[managed] val sessionId: String,
    private[managed] val projectId: String,
    val projectFile: Path,
    private[managed] val root: Path,
    private[managed] val declarations: Vector[(String, String, Boolean)]
)

private[managed] object ManagedMigrationAuthority:
  def declarations(project: ManagedMenuProject): Vector[(String, String, Boolean)] =
    project.exportSets.map(set => (set.id, Option(Path.of(set.outputFileName.trim).getFileName).fold("")(_.toString), set.enabled))
      .sortBy(value => (value._1, value._2, value._3))

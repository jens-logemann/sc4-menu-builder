package ch.jevans.sc4menu.managed

import java.nio.file.Path

/** Retained or uncertain artifact; destination describes the intended recovery location. */
final case class ManagedMigrationRecoveryArtifact(path: Path, destination: Option[Path], problem: String)

enum ManagedOutputFolderMigrationOutcome:
  case Succeeded(result: ManagedOutputFolderMigrationResult)
  case Failed(message: String)
  case RecoveryRequired(message: String, artifacts: Vector[ManagedMigrationRecoveryArtifact])

  def toEither: Either[String, ManagedOutputFolderMigrationResult] = this match
    case Succeeded(result) => Right(result)
    case Failed(message) => Left(message)
    case RecoveryRequired(message, artifacts) =>
      Left(s"$message; recovery required: ${artifacts.map(a => s"${a.path}${a.destination.fold("")(p => s" -> $p")}: ${a.problem}").mkString("; ")}")

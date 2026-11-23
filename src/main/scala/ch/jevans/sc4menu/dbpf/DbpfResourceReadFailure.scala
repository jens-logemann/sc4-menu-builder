package ch.jevans.sc4menu.dbpf

import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.scan.{DiagnosticCode, DiagnosticSeverity, ScanDiagnostic}
import java.nio.file.Path

enum DbpfResourceReadStage:
  case PayloadRead, Decompression, BufferedRead, ResourceDecode

final case class DbpfResourceReadFailure(
    entryTgi: TgiKey,
    entryOrdinal: Int,
    stage: DbpfResourceReadStage,
    message: String
):
  def diagnostic(path: Path): ScanDiagnostic =
    ScanDiagnostic(Some(path), DiagnosticSeverity.Warning,
      s"Could not read resource ${entryTgi.display} at index $entryOrdinal ($stage): $message",
      DiagnosticCode.DbpfDecodeFailed)

final case class TextAndImageResourceSnapshots(
    ltexts: Vector[LTextSnapshot],
    images: Vector[ImageResourceSnapshot],
    failures: Vector[DbpfResourceReadFailure] = Vector.empty
):
  // A warning-bearing key is not persisted as known absent or complete raw data.
  def failedTgis: Set[TgiKey] = failures.iterator.map(_.entryTgi).toSet

final case class DbpfResourceSnapshots[A](
    snapshots: Vector[A],
    failures: Vector[DbpfResourceReadFailure] = Vector.empty
):
  def failedTgis: Set[TgiKey] = failures.iterator.map(_.entryTgi).toSet

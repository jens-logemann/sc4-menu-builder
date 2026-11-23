package ch.jevans.sc4menu.dbpf

import ch.jevans.sc4menu.scan.{DiagnosticCode, ScanDiagnostic}

/** Full-coverage caches must not certify facts derived from an incomplete source read. */
object DbpfReadCompleteness:
  def isComplete(diagnostics: IterableOnce[ScanDiagnostic]): Boolean =
    !diagnostics.iterator.exists(diagnostic =>
      diagnostic.code == DiagnosticCode.DbpfReadFailed || diagnostic.code == DiagnosticCode.DbpfDecodeFailed
    )

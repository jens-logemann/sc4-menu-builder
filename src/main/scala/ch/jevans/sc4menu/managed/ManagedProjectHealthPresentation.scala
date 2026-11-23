package ch.jevans.sc4menu.managed

import ch.jevans.sc4menu.i18n.I18n

/** Health labels and detail text; domain findings retain their typed values. */
private[managed] object ManagedProjectHealthPresentation:
  def stateLabel(state: ManagedProjectHealthState): String =
    I18n.text(labelKey(state))

  private def labelKey(state: ManagedProjectHealthState): String =
    import ManagedProjectHealthState.*
    state match
      case NoManagedChanges => "managedHealth.state.noManagedChanges"
      case Current          => "managedHealth.state.current"
      case OutputMissing    => "managedHealth.state.outputMissing"
      case OutputStale      => "managedHealth.state.outputStale"
      case ExternalOverride => "managedHealth.state.externalOverride"
      case ExportSetConflict => "managedHealth.state.exportSetConflict"
      case NeedsAttention   => "managedHealth.state.needsAttention"

  def issueSummary(issue: ManagedProjectHealthIssue): String =
    import ManagedProjectHealthIssue.*
    issue match
      case ProjectDiagnostic(message) =>
        message
      case MissingOutput(path) =>
        s"Generated output is missing: $path"
      case StaleOutput(pendingTargets) =>
        s"Generated output is stale: $pendingTargets pending DBPF target${if pendingTargets == 1 then "" else "s"}"
      case StaleResourceOutput(resourceCount) =>
        s"Generated LTEXT/PNG output is stale: $resourceCount resource${if resourceCount == 1 then "" else "s"} missing or different"
      case StaleGeneratedButtonOutput(buttonCount) =>
        s"Generated submenu button output is stale: $buttonCount button${if buttonCount == 1 then "" else "s"} missing or different"
      case StaleGeneratedEntryAliasOutput(aliasCount) =>
        s"Generated entry alias output is stale: $aliasCount alias${if aliasCount == 1 then "" else "es"} missing or different"
      case ExtraOutputTargets(count) =>
        s"Generated output still contains $count patch target${if count == 1 then "" else "s"} no longer tracked by the managed project"
      case ExtraOutputResources(count) =>
        s"Generated output contains $count LTEXT/PNG resource${if count == 1 then "" else "s"} outside the current managed resource plan"
      case ExtraGeneratedButtons(count) =>
        s"Generated output contains $count submenu button${if count == 1 then "" else "s"} outside the current managed plan"
      case ExtraGeneratedEntryAliases(count) =>
        s"Generated output contains $count entry alias${if count == 1 then "" else "es"} outside the current managed plan"
      case ExternalOverride(key, managedFiles, effectiveFiles) =>
        s"Managed output for ${key.target.exemplarTgi.display} is overridden by ${effectiveFiles.map(_.toString).mkString(", ")}; " +
          s"managed source${if managedFiles.size == 1 then "" else "s"}: ${managedFiles.map(_.toString).mkString(", ")}"
      case ExternalOrderOverride(targetTgi, managedFiles, effectiveFiles) =>
        s"Managed Item Order output for ${targetTgi.display} is overridden by ${effectiveFiles.map(_.toString).mkString(", ")}; " +
          s"managed source${if managedFiles.size == 1 then "" else "s"}: ${managedFiles.map(_.toString).mkString(", ")}"
      case ExternalResourceOverride(key, managedFiles, effectiveFiles) =>
        s"Managed ${key.label} output is overridden by ${effectiveFiles.map(_.toString).mkString(", ")}; " +
          s"managed source${if managedFiles.size == 1 then "" else "s"}: ${managedFiles.map(_.toString).mkString(", ")}"
      case ExportSetConflict(key, exportSets) =>
        val labels = exportSets.map(set => s"${set.label} -> ${set.outputFileName}").mkString(", ")
        s"Multiple export sets would write ${key.target.exemplarTgi.display}: $labels"
      case OrphanedManagedEntries(count) =>
        s"Managed project contains $count orphaned entry intent${if count == 1 then "" else "s"} needing reattachment"
      case InvalidGeneratedButtonIcon(buttonTgi, reason) =>
        s"Generated submenu button ${buttonTgi.display} has an invalid icon: $reason"
      case ConflictingDisplayResources(conflicts) =>
        conflicts.map(_.message).mkString("; ")

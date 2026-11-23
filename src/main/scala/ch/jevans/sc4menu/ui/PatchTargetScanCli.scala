package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.cache.{PluginDirectoryCache, PluginExemplarMetadataCache}
import ch.jevans.sc4menu.config.AppConfigStore
import ch.jevans.sc4menu.dbpf.TgiIndex
import ch.jevans.sc4menu.menu.{FloraCycleIndex, MenuAssignmentIndex, PatchTargetResolver, PatchedItemKind}
import ch.jevans.sc4menu.model.TgiKey
import ch.jevans.sc4menu.scan.PluginScanner
import ch.jevans.sc4menu.workspace.PluginMenuMetadataAnalysis

import java.nio.file.{Files, Path}
import scala.concurrent.duration.Duration

object PatchTargetScanCli:
  def main(args: Array[String]): Unit =
    val options = PatchTargetScanOptions.parse(args.toVector)
    val config = AppConfigStore.load().config
    val pluginsRoot = config.pluginsFolder
    val patchRoot = options.patchRoot.getOrElse(config.outputFolder)
    val directoryCache = PluginDirectoryCache(parallelism = options.parallelism)
    val exemplarCache = PluginExemplarMetadataCache(parallelism = options.parallelism)
    if options.rebuildCache then
      directoryCache.clear()
      exemplarCache.clear()

    val started = System.nanoTime()
    val fileScan = PluginScanner().scan(pluginsRoot, includeDisabled = true)
    val analysis =
      PluginMenuMetadataAnalysis.build(
        pluginFiles = fileScan.files,
        includeDisabled = true,
        parallelism = options.parallelism,
        directoryCache = Some(directoryCache),
        exemplarCache = Some(exemplarCache),
        progress = message => if options.progress then println(message)
      )
    val indexScan = analysis.pluginIndex
    val tgiIndex = TgiIndex.fromPackages(indexScan.packages)
    val patchPackages = indexScan.packages.filter(pkg => startsWith(pkg.file.path, patchRoot))
    val facts = analysis.submenuFacts.filter(fact => startsWith(fact.packageIndex.file.path, patchRoot))
    val patchCohorts = facts.flatMap(_.patchCohorts)
    val assignmentIndex = MenuAssignmentIndex.fromFacts(facts)
    val resolution = PatchTargetResolver.resolveAssignments(assignmentIndex.assignments, tgiIndex)
    val elapsed = Duration.fromNanos(System.nanoTime() - started)

    println(s"Plugins root: $pluginsRoot")
    println(s"Patch root:   $patchRoot")
    println(s"Cache:        ${if options.rebuildCache then "rebuilt" else "enabled"}")
    println(s"Plugin files: ${fileScan.files.size}")
    println(s"DBPF packages indexed: ${indexScan.packages.size}")
    println(s"Unique TGIs indexed: ${tgiIndex.size}")
    println(s"Patch packages: ${patchPackages.size}")
    println(
      s"Directory cache: ${analysis.directoryStats.cacheHits} hits/${analysis.directoryStats.cacheMisses} misses; " +
        s"exemplar cache: ${analysis.exemplarStats.cacheHits} hits/${analysis.exemplarStats.cacheMisses} misses"
    )
    println(s"Patch cohorts: ${patchCohorts.size}")
    println(s"Patch target assignments: ${resolution.targets.size}")
    println(s"Overridden patch assignments: ${assignmentIndex.overriddenAssignments.size}")
    println(s"Installed targets: ${resolution.installedCount}")
    println(s"Not installed targets: ${resolution.notInstalledCount}")
    println(s"Cleanup candidates: ${resolution.cleanupCandidates.size}")
    println(s"Targets with source overrides: ${resolution.overwrittenTargetCount}")
    println(s"Unparseable targets: ${resolution.unparseableTargets.size}")
    println(s"Elapsed: ${elapsed.toMillis} ms")

    printRequestedTargets(options.targets, resolution, assignmentIndex, tgiIndex, analysis.floraCycleIndex)

    println()
    println("Patch target assignments by kind:")
    PatchedItemKind.values.foreach { kind =>
      val targets = resolution.byKind.getOrElse(kind, Vector.empty)
      if targets.nonEmpty then
        println(s"- $kind: installed=${targets.count(_.isInstalled)}, notInstalled=${targets.count(_.isNotInstalled)}")
    }

    val notInstalled = resolution.targets.filter(_.isNotInstalled).take(20)
    if notInstalled.nonEmpty then
      println()
      println("Representative not installed patch targets:")
      notInstalled.foreach { target =>
        println(
          s"- ${target.targetTgi.display} | ${target.assignment.itemKind}@${target.assignment.parentId} " +
            s"| patch=${target.patchTgi.display} | cleanupCandidate=yes"
        )
      }

    val overwritten = resolution.targets.filter(_.isOverwritten).take(20)
    if overwritten.nonEmpty then
      println()
      println("Representative patch targets whose source exemplar is overridden:")
      overwritten.foreach { target =>
        val chain = target.overrideChain.get
        println(
          s"- ${target.targetTgi.display} | ${target.assignment.itemKind}@${target.assignment.parentId} " +
            s"| effective=${chain.effective.file.relativePath} | overwritten=${chain.overwriteCount}"
        )
      }

    val overriddenAssignments = assignmentIndex.overriddenAssignments.take(20)
    if overriddenAssignments.nonEmpty then
      println()
      println("Representative overridden patch assignments:")
      overriddenAssignments.foreach { assignment =>
        println(
          s"- ${assignment.targetTgi.display} | ${assignment.itemKind}@${assignment.parentId} " +
            s"| patch=${assignment.patchTgi.display} | file=${assignment.patchFile}"
        )
      }

    val diagnostics = fileScan.diagnostics ++ analysis.diagnostics ++ facts.flatMap(_.diagnostics)
    if diagnostics.nonEmpty then
      println()
      println(s"Diagnostics: ${diagnostics.size}")
      diagnostics.groupBy(_.code).toVector.sortBy(_._1.toString).foreach { case (code, values) =>
        println(s"- $code: ${values.size}")
      }

  private def startsWith(path: Path, root: Path): Boolean =
    Files.exists(root) && path.normalize().startsWith(root.normalize())

  private def printRequestedTargets(
      targets: Set[TgiKey],
      resolution: ch.jevans.sc4menu.menu.PatchTargetResolution,
      assignmentIndex: MenuAssignmentIndex,
      tgiIndex: TgiIndex,
      floraCycleIndex: FloraCycleIndex
  ): Unit =
    if targets.nonEmpty then
      println()
      println("Requested patch targets:")
      targets.toVector.sortBy(_.display).foreach { targetTgi =>
        val matches = resolution.targets.filter(_.targetTgi == targetTgi)
        val overriddenMatches = assignmentIndex.overriddenAssignments.filter(_.targetTgi == targetTgi)
        val occurrences = tgiIndex.occurrences(targetTgi)
        val floraCycle = floraCycleIndex.cycleFor(targetTgi)
        println(s"- ${targetTgi.display}")
        floraCycle match
          case Some(cycle) =>
            println(s"  Flora primary: ${cycle.primary.display}; members=${cycle.members.map(_.display).mkString(", ")}")
          case None =>
            println("  Flora primary: none")
        if matches.isEmpty then println("  Effective assignments: none")
        else
          println(s"  Effective assignments: ${matches.size}")
          matches.foreach { target =>
            val source =
              target.effectiveOccurrence
                .map(occurrence => s"${occurrence.file.relativePath} (entry ${occurrence.entryOrdinal})")
                .getOrElse("not installed")
            println(
              s"    ${target.assignment.itemKind}@${target.assignment.parentId} " +
                s"buttonClass=${target.assignment.buttonClass.map(_.toString).getOrElse("-")} " +
                s"patch=${target.patchTgi.display} file=${target.patchFile.getOrElse(Path.of("-"))} source=$source"
            )
          }
        if overriddenMatches.nonEmpty then
          println(s"  Overridden assignments: ${overriddenMatches.size}")
          overriddenMatches.foreach { assignment =>
            println(
              s"    ${assignment.itemKind}@${assignment.parentId} " +
                s"buttonClass=${assignment.buttonClass.map(_.toString).getOrElse("-")} " +
                s"patch=${assignment.patchTgi.display} file=${assignment.patchFile}"
            )
          }
        if occurrences.isEmpty then println("  Source occurrences: none")
        else
          println(s"  Source occurrences: ${occurrences.size}")
          occurrences.foreach { occurrence =>
            println(s"    ${occurrence.file.relativePath} entry=${occurrence.entryOrdinal} kind=${occurrence.kind}")
          }
      }
    end if
  end printRequestedTargets
end PatchTargetScanCli

private[ui] final case class PatchTargetScanOptions(
    patchRoot: Option[Path],
    targets: Set[TgiKey],
    rebuildCache: Boolean,
    progress: Boolean,
    parallelism: Int
)

private[ui] object PatchTargetScanOptions:
  def parse(args: Vector[String]): PatchTargetScanOptions =
    val defaultParallelism = PluginDirectoryCache.defaultParallelism
    var options = PatchTargetScanOptions(None, Set.empty, rebuildCache = false, progress = false, parallelism = defaultParallelism)
    val positional = Vector.newBuilder[String]
    args.foreach {
      case "--rebuild-cache" =>
        options = options.copy(rebuildCache = true)
      case "--progress" =>
        options = options.copy(progress = true)
      case value if value.startsWith("--parallelism=") =>
        val parallelism = value.stripPrefix("--parallelism=").toIntOption.filter(_ > 0)
          .getOrElse(throw IllegalArgumentException("Parallelism must be a positive integer."))
        options = options.copy(parallelism = parallelism)
      case value if value.startsWith("--patch-root=") =>
        val root = value.stripPrefix("--patch-root=")
        require(root.nonEmpty && options.patchRoot.isEmpty, "Provide one non-empty patch root.")
        options = options.copy(patchRoot = Some(Path.of(root)))
      case value if value.startsWith("--target=") =>
        val target = parseTargetTgi(value.stripPrefix("--target=").trim)
          .getOrElse(throw IllegalArgumentException("Invalid target TGI."))
        options = options.copy(targets = options.targets + target)
      case value if value.startsWith("--") =>
        throw IllegalArgumentException(s"Unknown option: $value")
      case value =>
        positional += value
    }
    val positionalValues = positional.result()
    require(positionalValues.size <= 1 && !(options.patchRoot.isDefined && positionalValues.nonEmpty),
      "Provide one quoted patch root, either positional or --patch-root=PATH.")
    require(positionalValues.forall(_.nonEmpty), "Patch root must not be empty.")
    positionalValues.headOption.map(value => options.copy(patchRoot = Some(Path.of(value)))).getOrElse(options)

  private def parseTargetTgi(value: String): Option[TgiKey] =
    TgiKey.parseHex(value).toOption

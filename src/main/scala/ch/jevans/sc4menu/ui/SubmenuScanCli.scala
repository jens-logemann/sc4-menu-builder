package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.AppConfigStore
import ch.jevans.sc4menu.dbpf.TgiIndex
import ch.jevans.sc4menu.menu.{
  ButtonIconResolver,
  ButtonResourcePayloadReader,
  ButtonResourceResolver,
  MenuTopology,
  PatchCohortDefinition,
  PatchedItemKind,
  CanonicalTreeScanner,
  SubmenuPackageFacts
}
import ch.jevans.sc4menu.model.{ResourceKind, TopLevelMenuIds}
import ch.jevans.sc4menu.scan.PluginScanner
import ch.jevans.sc4menu.workspace.PluginMenuMetadataAnalysis

object SubmenuScanCli:
  def main(args: Array[String]): Unit =
    val config = AppConfigStore.load().config
    val root = DiagnosticScanInputs.pluginsRoot(args.toVector, config)

    val fileScan = PluginScanner().scan(root, includeDisabled = true)
    val analysis = PluginMenuMetadataAnalysis.build(fileScan.files, includeDisabled = true)
    val indexScan = analysis.pluginIndex
    val tgiIndex = TgiIndex.fromPackages(indexScan.packages)
    val facts = analysis.submenuFacts
    val patchCohorts = facts.flatMap(_.patchCohorts)
    val (buttonTextPayload, buttonIconPayload) = ButtonResourcePayloadReader.readPayloads(facts, analysis.pluginIndex.packages)
    val resolvedButtons = ButtonResourceResolver.resolveFromPayload(facts, buttonTextPayload)
    val resolvedIcons = ButtonIconResolver.resolveFromPayload(facts, buttonIconPayload)
    val canonicalTree =
      config.canonicalTreeSourceFolder.filter(java.nio.file.Files.isDirectory(_))
        .map(CanonicalTreeScanner().scan)
    val topology = MenuTopology.fromFacts(facts, canonicalTree.map(_.parentRefs).getOrElse(Vector.empty))

    println(s"Plugin menu metadata scan root: $root")
    println(s"Plugin files: ${fileScan.files.size}")
    println(s"DBPF packages: ${indexScan.packages.size}")
    println(s"DBPF entries: ${indexScan.entryCount}")
    println(s"Unique TGIs: ${tgiIndex.size}")
    println(s"Duplicate TGIs: ${tgiIndex.duplicateTgis.size}")
    println(s"Menu definition packages: ${analysis.menuPackageIndex.packages.size}")
    println(s"Menu definition TGIs: ${analysis.menuTgiIndex.size}")
    println(
      s"Menu metadata cache: directory ${analysis.directoryStats.cacheHits} hits/${analysis.directoryStats.cacheMisses} misses, " +
        s"exemplars ${analysis.exemplarStats.cacheHits} hits/${analysis.exemplarStats.cacheMisses} misses"
    )
    ResourceKind.values.foreach(kind => println(s"$kind entries: ${indexScan.count(kind)}"))
    println()
    println("Package roles:")
    facts.groupBy(_.role).toVector.sortBy(_._1.toString).foreach { case (role, values) =>
      println(s"- $role: ${values.size}")
    }
    println(s"Packages with submenu buttons: ${facts.count(_.submenuButtonCount > 0)}")
    println(s"Complete button DAT packages: ${facts.flatMap(_.buttonDatComposition).count(_.isCompleteButtonPackage)}")
    println(s"Resolved button names: ${resolvedButtons.nameCount}")
    println(s"Resolved button descriptions: ${resolvedButtons.descriptionCount}")
    println(s"Resolved button icons: ${resolvedIcons.resolvedIconCount}")
    println(s"PNG button icons: ${resolvedIcons.pngIconCount}")
    println(s"FSH button icons: ${resolvedIcons.fshIconCount}")
    println(s"Unresolved button icons: ${resolvedIcons.unresolvedIconCount}")
    println(s"Packages with patch cohorts: ${facts.count(_.patchCohortCount > 0)}")
    println(s"Patch cohorts: ${patchCohorts.size}")
    println(s"Patch assignment entries: ${patchCohorts.map(_.assignments.size).sum}")
    println(s"Patch target refs: ${patchCohorts.map(_.targetCount).sum}")
    println(s"Packages with image resources: ${facts.count(_.imageResourceCount > 0)}")
    println(s"Canonical tree parents loaded: ${canonicalTree.map(_.parentRefs.size).getOrElse(0)}")
    println(s"Duplicate submenu button IDs: ${topology.duplicateButtonIds.size}")
    println(s"Orphan submenu entries: ${topology.orphanEntries.size}")
    println(s"Available reattachment parents: ${topology.availableParents.size}")
    println()
    println("Top-level submenu children:")
    topology.topLevelParentIds.foreach { parentId =>
      val label = TopLevelMenuIds.LabelByHex.getOrElse(parentId, parentId)
      println(s"- $label ($parentId): ${topology.childrenOf(parentId).size}")
    }
    println()
    println("Patched item target refs by assignment kind:")
    patchTargetsByKind(patchCohorts).foreach { case (kind, count) =>
      println(s"- $kind: $count")
    }
    println()
    println("Representative submenu buttons:")
    facts
      .filter(_.submenuButtonCount > 0)
      .sortBy(_.packageIndex.file.relativePath.toString.toLowerCase(java.util.Locale.ROOT))
      .take(25)
      .foreach(fact => printButtonFact(fact, resolvedButtons, resolvedIcons))
    println()
    println("Representative patch cohorts:")
    facts
      .filter(_.patchCohortCount > 0)
      .sortBy(_.packageIndex.file.relativePath.toString.toLowerCase(java.util.Locale.ROOT))
      .take(25)
      .foreach(printPatchFact)
    if topology.orphanEntries.nonEmpty then
      println()
      println("Representative orphaned submenu entries:")
      topology.orphanEntries.take(15).foreach { orphan =>
        println(
          s"- ${orphan.relativePath} | button=${orphan.buttonId.getOrElse("?")} " +
            s"missingParent=${orphan.missingParentId} repairParents=${orphan.availableParents.size}"
        )
      }
    if tgiIndex.overrideChains.nonEmpty then
      println()
      println("Representative overwritten TGI chains:")
      tgiIndex.overrideChains.take(15).foreach { chain =>
        val effective = chain.effective.file.relativePath
        val overwritten = chain.overwritten.map(_.file.relativePath.toString).mkString("; ")
        println(s"- ${chain.tgi.display} | overwritten=${chain.overwriteCount} | effective=$effective | previous=$overwritten")
      }

    val diagnostics = fileScan.diagnostics ++ analysis.diagnostics ++ facts.flatMap(_.diagnostics) ++
      resolvedButtons.diagnostics ++ resolvedIcons.diagnostics
    if diagnostics.nonEmpty then
      println()
      println(s"Diagnostics: ${diagnostics.size}")
      diagnostics.groupBy(_.code).toVector.sortBy(_._1.toString).foreach { case (code, values) =>
        println(s"- $code: ${values.size}")
      }
      diagnostics.take(20).foreach(d => println(s"- ${d.severity}/${d.code}: ${d.path.getOrElse(root)}: ${d.message}"))
      if diagnostics.size > 20 then println(s"... ${diagnostics.size - 20} more diagnostics omitted")

  private def printButtonFact(
      fact: SubmenuPackageFacts,
      resolution: ch.jevans.sc4menu.menu.ButtonResourceResolution,
      iconResolution: ch.jevans.sc4menu.menu.ButtonIconResolution
  ): Unit =
    val file = fact.packageIndex.file
    val resolved = fact.buttonDatComposition.flatMap { composition =>
      resolution.resolvedButtons.find(_.composition.relativePath == composition.relativePath)
    }
    val icons = fact.buttonDatComposition.flatMap { composition =>
      iconResolution.resolvedButtons.find(_.composition.relativePath == composition.relativePath)
    }
    val composition = fact.buttonDatComposition
      .map(c => s"ltext=${c.ltexts.size}, png=${c.pngImages.size}, fsh=${c.fshImages.size}, other=${c.otherEntries.size}")
      .getOrElse("composition=?")
    val buttons = fact.submenuButtons.map { button =>
      val text = resolved.map(_.textFor(button)).getOrElse(ch.jevans.sc4menu.menu.ResolvedButtonText(None, None))
      val icon = icons.map(_.iconFor(button)).getOrElse(ch.jevans.sc4menu.menu.ResolvedButtonIcon(None, None))
      val name = text.name.map(n => s" name='$n'").getOrElse("")
      val iconText =
        icon.resource
          .map(resource =>
            val dimensions = (resource.width, resource.height) match
              case (Some(width), Some(height)) => s" ${width}x$height"
              case _                           => ""
            s" icon=${resource.kind}$dimensions"
          )
          .getOrElse(" icon=?")
      s"${button.displayId} parent=${button.parentId.getOrElse("?")} class=${button.buttonClass.getOrElse("?")}$name$iconText"
    }
    println(s"- ${file.relativePath} | $composition | ${buttons.mkString("; ")}")

  private def printPatchFact(fact: SubmenuPackageFacts): Unit =
    val file = fact.packageIndex.file
    val targets = fact.patchCohorts.map(_.targetCount).sum
    val assignments = fact.patchCohorts.flatMap(_.assignments)
    val assignmentSummary =
      if assignments.isEmpty then "assignments=none"
      else
        assignments
          .map(a => s"${a.itemKind}@${a.parentId}")
          .distinct
          .take(4)
          .mkString("assignments=", ", ", if assignments.size > 4 then ", ..." else "")
    println(s"- ${file.relativePath} | cohorts=${fact.patchCohortCount}, targets=$targets, $assignmentSummary")

  private def patchTargetsByKind(patchCohorts: Vector[PatchCohortDefinition]): Vector[(PatchedItemKind, Int)] =
    patchCohorts
      .flatMap(cohort => cohort.assignments.map(assignment => assignment.itemKind -> cohort.targetCount))
      .groupMapReduce(_._1)(_._2)(_ + _)
      .toVector
      .sortBy(_._1.toString)

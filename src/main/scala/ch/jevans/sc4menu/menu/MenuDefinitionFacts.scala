package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.dbpf.{DbpfPackageIndex, ExemplarPropertySnapshot}

object MenuDefinitionFacts:
  def fromPackageSnapshots(
      packageSnapshots: Vector[(DbpfPackageIndex, Vector[ExemplarPropertySnapshot])]
  ): Vector[SubmenuPackageFacts] =
    packageSnapshots
      .map { case (packageIndex, snapshots) => SubmenuPackageDiscovery.fromSnapshots(packageIndex, snapshots) }
      .filter(isMenuDefinitionPackage)

  def isMenuDefinitionPackage(fact: SubmenuPackageFacts): Boolean =
    fact.submenuButtonCount > 0 || fact.patchCohortCount > 0

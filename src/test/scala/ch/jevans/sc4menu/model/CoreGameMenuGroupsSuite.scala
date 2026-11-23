package ch.jevans.sc4menu.model

import ch.jevans.sc4menu.model.{CoreGameMenuGroups, TopLevelMenuIds}

class CoreGameMenuGroupsSuite extends munit.FunSuite:
  test("groups every known top-level menu under one core game menu") {
    val groupedIds = CoreGameMenuGroups.All.flatMap(_.topLevelMenuIds)

    assertEquals(groupedIds.toSet, TopLevelMenuIds.Labels.keySet)
    assertEquals(groupedIds.distinct.size, groupedIds.size)
  }

  test("uses the Scotty PDF core menu order") {
    assertEquals(
      CoreGameMenuGroups.All.map(_.label),
      Vector(
        "Landscape Tools",
        "Zone Tools",
        "Transportation Tools",
        "Utilities Tools",
        "Civic Tools"
      )
    )
  }
end CoreGameMenuGroupsSuite

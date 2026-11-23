package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.ui.SearchTextQuery

class SearchTextQuerySuite extends munit.FunSuite:
  test("empty query matches every normalized search text") {
    assert(SearchTextQuery.fromUserInput("   ").matchesNormalized("anything"))
  }

  test("multi-word query matches when every word appears in any order") {
    val query = SearchTextQuery.fromUserInput("alder seasonal")

    assert(query.matchesNormalized("seasonal alder flora"))
    assert(!query.matchesNormalized("seasonal birch flora"))
  }

  test("matching is case-insensitive when created from user input") {
    val query = SearchTextQuery.fromUserInput("SimFox Trees")

    assert(query.matchesText(Vector("simfox willow trees", "flora")))
  }
end SearchTextQuerySuite

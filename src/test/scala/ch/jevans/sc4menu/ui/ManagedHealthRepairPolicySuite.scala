package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.ManagedProjectHealthIssue

import java.nio.file.Path

class ManagedHealthRepairPolicySuite extends munit.FunSuite:
  test("stale and extra generated aliases are rebuildable") {
    val output = Path.of("managed.dat")

    assert(ManagedHealthRepairPolicy.canRebuild(ManagedProjectHealthIssue.StaleGeneratedEntryAliasOutput(1), output))
    assert(ManagedHealthRepairPolicy.canRebuild(ManagedProjectHealthIssue.ExtraGeneratedEntryAliases(1), output))
    assert(ManagedHealthRepairPolicy.canClearStaleOutput(ManagedProjectHealthIssue.ExtraGeneratedEntryAliases(1)))
  }

  test("missing non-default output does not enable default-output repair") {
    assert(!ManagedHealthRepairPolicy.canRebuild(
      ManagedProjectHealthIssue.MissingOutput(Path.of("share.dat")),
      Path.of("managed.dat")
    ))
  }

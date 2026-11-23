package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.managed.ManagedProjectHealth

class ProjectHealthStateSuite extends munit.FunSuite:
  private def intent(): ProjectHealthIntent =
    val input = ExportPreviewTestInputs.request(ExportPreviewRefreshScope.DeepHealth)
    ProjectHealthIntent(input.value, 1L, input.previewDraft.operations, false, input.managedLoad,
      input.outputFolder, input.pluginsFolder, input.generatedButtonRelativePath)

  test("deep Health is reusable only while its originally captured intent remains current") {
    val state = ProjectHealthState()
    val captured = intent()
    var current = captured
    def matches(value: ProjectHealthIntent): Boolean = value.matches(current)
    state.update(ManagedProjectHealth.Empty, true, Some(captured))
    assert(state.deepIsCurrent(matches))
    current = captured.copy(draftOperations = Vector.empty)
    assert(!state.isCurrent(matches) && !state.deepIsCurrent(matches))
    // Late generic publication must retain its old source binding, not adopt the live intent.
    state.update(ManagedProjectHealth.Empty, true, Some(captured))
    assert(!state.deepIsCurrent(matches))
    state.update(ManagedProjectHealth.Empty, true, Some(current))
    assert(state.deepIsCurrent(matches))
  }

  test("ordinary preview state can be current without claiming deep evaluation") {
    val state = ProjectHealthState()
    val captured = intent()
    state.update(ManagedProjectHealth.Empty, false, Some(captured))
    assert(state.isCurrent(_.matches(captured)))
    assert(!state.deepIsCurrent(_.matches(captured)))
  }

  test("clear or missing capture cannot serve deep Health or authorize cached action") {
    val state = ProjectHealthState()
    val captured = intent()
    state.update(ManagedProjectHealth.Empty, true, Some(captured))
    state.update(ManagedProjectHealth.Empty, false, None)
    assert(!state.isCurrent(_.matches(captured)))
    state.update(ManagedProjectHealth.Empty, true, None)
    assert(!state.deepIsCurrent(_.matches(captured)))
  }

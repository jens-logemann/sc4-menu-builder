package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.config.ConfigPathIssue

import java.nio.file.Path

class SettingsPathIssuePanelSuite extends munit.FunSuite:
  test("first launch HTML resolves localized title and text") {
    val html = SettingsPathIssuePanel.firstLaunchHtml()

    assert(html.contains("""<div class="title">"""))
    assert(html.contains("<p>"))
    assert(!html.contains("${"))
    assert(!html.contains("setup.firstLaunch.title"))
    assert(!html.contains("setup.firstLaunch.text"))
    assert(!html.contains("!setup.firstLaunch"))
  }

  test("missing path HTML escapes and softly wraps configured paths") {
    val issues =
      Vector(ConfigPathIssue("Plugins <folder>", Path.of("/tmp/A&B/SimCity 4/Plugins"), "expected <folder>"))

    val html = SettingsPathIssuePanel.missingPathsHtml(issues)

    assert(html.contains("Some SC4 paths are unavailable"))
    assert(html.contains("Plugins &lt;folder&gt;"))
    assert(html.contains("A&amp;B"))
    assert(html.contains("expected &lt;folder&gt;"))
    assert(html.contains("/&#8203;tmp/&#8203;A&amp;B/&#8203;SimCity 4/&#8203;Plugins"))
    assert(!html.contains("Plugins <folder>"))
    assert(!html.contains("expected <folder>"))
  }

  test("missing path HTML does not embed visible stylesheet rules") {
    val issues =
      Vector(ConfigPathIssue("Plugins folder", Path.of("/tmp/plugins"), "expected an existing folder"))

    val html = SettingsPathIssuePanel.missingPathsHtml(issues)

    assert(!html.contains("<style"))
    assert(!html.contains(".title"))
    assert(!html.contains("font-size"))
    assert(!html.contains("background-color"))
  }
end SettingsPathIssuePanelSuite

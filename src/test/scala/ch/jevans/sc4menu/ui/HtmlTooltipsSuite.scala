package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.ui.HtmlTooltips

class HtmlTooltipsSuite extends munit.FunSuite:
  test("escapes user and plugin text in generated HTML") {
    val html = HtmlTooltips.rich(
      title = "Name <unsafe>",
      paragraphs = Vector("A & B \"quoted\""),
      facts = Vector("Source" -> "file <x>.dat")
    )

    assert(html.startsWith("<html><head><style"))
    assert(html.contains("Name &lt;unsafe&gt;"))
    assert(html.contains("A &amp; B &quot;quoted&quot;"))
    assert(html.contains("file &lt;x&gt;.dat"))
    assert(!html.contains("Name <unsafe>"))
  }

  test("compacts long tooltip body text") {
    val longText = "word " * 120
    val html = HtmlTooltips.simple("Long", longText)

    assert(html.contains("..."))
    assert(!html.contains(longText.trim))
  }

  test("facts use structural spacing between labels and values") {
    val html = HtmlTooltips.rich(
      title = "Entry",
      facts = Vector("Technical ID" -> "0x6534284A-0xE83E0437-0x19620270")
    )

    assert(html.contains("""<td class="label">Technical ID</td><td>&nbsp;&nbsp;</td><td>0x6534284A-0xE83E0437-0x19620270</td>"""))
  }

  test("labeled lists render outside the facts table") {
    val html = HtmlTooltips.rich(
      title = "Entry",
      facts = Vector("Kind" -> "Building"),
      labeledLists = Vector("All Menu Locations" -> Vector("Commercial > CS$$ Ploppables", "Commercial > SimGoober CS$$"))
    )

    assert(html.contains("""<td class="label">Kind</td><td>&nbsp;&nbsp;</td><td>Building</td>"""))
    assert(html.contains("""</table><div class="labeled-list"><div class="label">All Menu Locations</div><ul>"""))
    assert(html.contains("<li>Commercial &gt; CS$$ Ploppables</li>"))
    assert(html.contains("<li>Commercial &gt; SimGoober CS$$</li>"))
    assert(!html.contains("""<td class="label">All Menu Locations</td>"""))
  }

  test("notes are separated from the main white text") {
    val html = HtmlTooltips.rich(
      title = "Entry",
      facts = Vector("Kind" -> "Flora"),
      notes = Vector("Draft state: draft move.")
    )

    assert(html.contains("""</table><br><p class="muted">Draft state: draft move.</p>"""))
  }

  test("plain text strips tooltip markup for accessible descriptions") {
    val html = HtmlTooltips.simple("Search", "Find A & B entries.")

    assertEquals(HtmlTooltips.plainText(html), "Search Find A & B entries.")
  }
end HtmlTooltipsSuite

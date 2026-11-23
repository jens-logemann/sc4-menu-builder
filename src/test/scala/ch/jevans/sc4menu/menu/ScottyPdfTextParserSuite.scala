package ch.jevans.sc4menu.menu

import ch.jevans.sc4menu.menu.{ScottyPdfNode, ScottyPdfTextParser}

class ScottyPdfTextParserSuite extends munit.FunSuite:
  test("extracts label/id node pairs from PDF text") {
    val text =
      """Seasonal
        |0xC23FD45F
        |Utilities Offices
        |0x
        |Scoty SUBMENU TREE
        |""".stripMargin

    val result = ScottyPdfTextParser.parse(text)

    assertEquals(result.nodes, Vector(ScottyPdfNode("Seasonal", "0xC23FD45F")))
    assertEquals(result.incompleteLabels, Vector("Utilities Offices"))
    assertEquals(result.footerLines, Vector("Scoty SUBMENU TREE"))
  }

package ch.jevans.sc4menu.dbpf

import ch.jevans.sc4menu.dbpf.{DbpfPropertyValue, ExemplarProperties, ExemplarPropertySnapshot}
import ch.jevans.sc4menu.model.{Sc4SubmenuProperties, TgiKey}

class ExemplarPropertiesSuite extends munit.FunSuite:
  test("reads first and all property values consistently") {
    val snapshot = exemplar(
      Map(
        1 -> DbpfPropertyValue.Single("0x00000001"),
        2 -> DbpfPropertyValue.Multi(Vector("0x00000002", "0x00000003"))
      )
    )

    assertEquals(ExemplarProperties.first(snapshot, 1), Some("0x00000001"))
    assertEquals(ExemplarProperties.first(snapshot, 2), Some("0x00000002"))
    assertEquals(ExemplarProperties.values(snapshot, 1), Vector("0x00000001"))
    assertEquals(ExemplarProperties.values(snapshot, 2), Vector("0x00000002", "0x00000003"))
  }

  test("parses signed integer catalog properties from decimal and hex text") {
    assertEquals(ExemplarProperties.parseLong("500"), Some(500L))
    assertEquals(ExemplarProperties.parseLong("0x00000000000003E8"), Some(1000L))
    assertEquals(ExemplarProperties.parseLong("not-a-number"), None)
  }

  test("decodes LTEXT property keys from full TGI and legacy instance-only forms") {
    val fullKey = exemplar(
      Map(
        Sc4SubmenuProperties.UserVisibleNameKey -> DbpfPropertyValue.Multi(
          Vector("0x2026960B", "0x123007BB", "0x0825D627")
        )
      )
    )
    val instanceOnly = exemplar(
      Map(Sc4SubmenuProperties.UserVisibleNameKey -> DbpfPropertyValue.Single("0x0825D627"))
    )

    assertEquals(
      ExemplarProperties.ltextKey(fullKey, Sc4SubmenuProperties.UserVisibleNameKey),
      Some(TgiKey(TgiKey.LTextType, 0x123007bb, 0x0825d627))
    )
    assertEquals(
      ExemplarProperties.ltextKey(instanceOnly, Sc4SubmenuProperties.UserVisibleNameKey),
      Some(TgiKey(TgiKey.LTextType, 0, 0x0825d627))
    )
  }

  test("adds canonical LTEXT type fallback for malformed full TGI keys") {
    val malformedType = exemplar(
      Map(
        Sc4SubmenuProperties.UserVisibleNameKey -> DbpfPropertyValue.Multi(
          Vector("0x02026960", "0x4A5E093C", "0xAF447720")
        )
      )
    )

    assertEquals(
      ExemplarProperties.ltextKeys(malformedType, Sc4SubmenuProperties.UserVisibleNameKey),
      Vector(
        TgiKey(0x02026960, 0x4a5e093c, 0xaf447720),
        TgiKey(TgiKey.LTextType, 0x4a5e093c, 0xaf447720)
      )
    )
  }

  private def exemplar(properties: Map[Int, DbpfPropertyValue]): ExemplarPropertySnapshot =
    ExemplarPropertySnapshot(
      entryTgi = TgiKey(TgiKey.ExemplarType, 0, 1),
      isCohort = false,
      parent = TgiKey.DbdfDirectory,
      properties = properties
    )
end ExemplarPropertiesSuite

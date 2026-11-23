package ch.jevans.sc4menu.model

import ch.jevans.sc4menu.model.{ResourceKind, TgiKey}

class TgiKeySuite extends munit.FunSuite:
  test("formats unsigned 32-bit IDs") {
    val tgi = TgiKey(0x856ddbac, 0x6a386d26, 0xffffffff)

    assertEquals(tgi.display, "0x856DDBAC-0x6A386D26-0xFFFFFFFF")
  }

  test("parses common TGI spellings") {
    assertEquals(
      TgiKey.parseHex("0x6534284a 0xb03697d1 0x286b1f03"),
      Right(TgiKey(0x6534284a, 0xb03697d1, 0x286b1f03))
    )
  }

  test("classifies PNG and FSH separately") {
    assertEquals(ResourceKind.fromTgi(TgiKey(TgiKey.PngType, TgiKey.LotIconPngGroup, 1)), ResourceKind.PngImage)
    assertEquals(ResourceKind.fromTgi(TgiKey(TgiKey.FshType, 0, 1)), ResourceKind.FshImage)
  }

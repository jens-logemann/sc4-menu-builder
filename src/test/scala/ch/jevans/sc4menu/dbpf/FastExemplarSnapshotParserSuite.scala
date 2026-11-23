package ch.jevans.sc4menu.dbpf

import ch.jevans.sc4menu.model.{Sc4SubmenuProperties, TgiKey}

import java.nio.charset.StandardCharsets

class FastExemplarSnapshotParserSuite extends munit.FunSuite:
  private val Wealth = 0x27812832
  private val LandmarkEffect = 0x2781284F
  private val PowerConsumed = 0x27812854
  private val WaterConsumed = 0x27812855
  private val BulldozeCost = 0x099AFACD

  test("parses text exemplar snapshots without scdbpf fallback") {
    val entryTgi = TgiKey(TgiKey.ExemplarType, 0x11111111, 0x22222222)
    val text =
      """EQZT1###
        |ParentCohort=Key:{0x6534284A,0x89ABCDEF,0x01234567}
        |PropCount=0x00000009
        |0x00000010:{"Exemplar Type"}=Uint32:0:{0x00000002}
        |0x00000020:{"Exemplar Name"}=String:1:{"Text Sample"}
        |0x27812810:{"Occupant Size"}=Float32:3:{107.51719666, 48.93389893, 37.09999847}
        |0x27812832:{"Wealth"}=Uint8:0:{0x03}
        |0x2781284F:{"Landmark Effect"}=Sint32:2:{0x00000028, 0xFFFFFFEC}
        |0x27812854:{"Power Consumed"}=Uint32:0:{0x0000007B}
        |0x27812855:{"Water Consumed"}=Sint32:0:{-7}
        |0x099AFACD:{"Bulldoze Cost"}=Sint64:0:{0xFFFFFFFFFFFFFFF6}
        |0x8A416A99:{"Ignored"}=Uint32:0:{0xDEADBEEF}
        |""".stripMargin.replace("\n", "\r\n")

    val parsed =
      FastExemplarSnapshotParser.parse(
        text.getBytes(StandardCharsets.US_ASCII),
        entryTgi,
        isCohort = false,
        entryOrdinal = 7,
        interestingProperties = Set(
          Sc4SubmenuProperties.ExemplarName,
          Sc4SubmenuProperties.ExemplarType,
          Wealth,
          LandmarkEffect,
          PowerConsumed,
          WaterConsumed,
          BulldozeCost,
          Sc4SubmenuProperties.OccupantSize
        )
      )

    parsed match
      case FastExemplarSnapshotParser.ParseResult.Success(result) =>
        val snapshot = result.snapshot
        assertEquals(snapshot.entryTgi, entryTgi)
        assertEquals(snapshot.entryOrdinal, 7)
        assertEquals(snapshot.parent, TgiKey(0x6534284A, 0x89ABCDEF, 0x01234567))
        assertEquals(snapshot.properties(Sc4SubmenuProperties.ExemplarName), DbpfPropertyValue.Single("Text Sample"))
        assertEquals(snapshot.properties(Sc4SubmenuProperties.ExemplarType), DbpfPropertyValue.Single("0x00000002"))
        assertEquals(snapshot.properties(Wealth), DbpfPropertyValue.Single("0x00000003"))
        assertEquals(snapshot.properties(PowerConsumed), DbpfPropertyValue.Single("0x0000007B"))
        assertEquals(snapshot.properties(WaterConsumed), DbpfPropertyValue.Single("-7"))
        assertEquals(snapshot.properties(BulldozeCost), DbpfPropertyValue.Single("-10"))
        assertEquals(snapshot.properties(LandmarkEffect), DbpfPropertyValue.Multi(Vector("40", "-20")))
        assertEquals(
          snapshot.properties(Sc4SubmenuProperties.OccupantSize),
          DbpfPropertyValue.Multi(Vector("107.51719666", "48.93389893", "37.09999847"))
        )
        assert(!snapshot.properties.contains(0x8A416A99))
      case other =>
        fail(s"Expected fast text parse success, got $other")
  }
end FastExemplarSnapshotParserSuite

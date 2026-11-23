package ch.jevans.sc4menu.ui

import ch.jevans.sc4menu.dbpf.{TgiIndex, TgiOccurrence}
import ch.jevans.sc4menu.model.{ResourceKind, TgiKey}
import ch.jevans.sc4menu.scan.{PluginFile, PluginFileKind, PluginFileState}
import ch.jevans.sc4menu.ui.TgiOverrideDetails

import java.nio.file.Path

class TgiOverrideDetailsSuite extends munit.FunSuite:
  test("reports the full transitive chain around the current occurrence") {
    val tgi = exemplar(0x00000001)
    val index =
      TgiIndex(
        Map(
          tgi -> Vector(
            occurrence(tgi, "100-base/a.dat", 0),
            occurrence(tgi, "200-mod/b.dat", 1),
            occurrence(tgi, "300-late/c.dat", 2)
          )
        )
      )

    val middle =
      TgiOverrideDetails.fromLookup(
        index,
        tgi,
        currentPath = Some(Path.of("200-mod/b.dat")),
        currentLoadOrder = None
      )

    assertEquals(middle.overrides, Vector(Path.of("100-base/a.dat")))
    assertEquals(middle.overwrittenBy, Vector(Path.of("300-late/c.dat")))

    val effective =
      TgiOverrideDetails.fromLookup(index, tgi, currentPath = None, currentLoadOrder = Some(2 -> 0))

    assertEquals(effective.overrides, Vector(Path.of("100-base/a.dat"), Path.of("200-mod/b.dat")))
    assertEquals(effective.overwrittenBy, Vector.empty)
  }

  test("matches absolute paths and leaves unrelated duplicate chains silent") {
    val tgi = exemplar(0x00000002)
    val index =
      TgiIndex(
        Map(
          tgi -> Vector(
            occurrence(tgi, "100-base/a.dat", 0),
            occurrence(tgi, "200-mod/b.dat", 1)
          )
        )
      )

    val absoluteMatch =
      TgiOverrideDetails.fromLookup(
        index,
        tgi,
        currentPath = Some(Path.of("/tmp/Plugins/100-base/a.dat")),
        currentLoadOrder = None
      )

    assertEquals(absoluteMatch.overrides, Vector.empty)
    assertEquals(absoluteMatch.overwrittenBy, Vector(Path.of("200-mod/b.dat")))

    assert(TgiOverrideDetails.fromLookup(index, tgi, Some(Path.of("missing.dat")), None).isEmpty)
  }

  private def exemplar(iid: Int): TgiKey =
    TgiKey(TgiKey.ExemplarType, 0x12345678, iid)

  private def occurrence(tgi: TgiKey, relativePath: String, packageOrdinal: Int): TgiOccurrence =
    val relative = Path.of(relativePath)
    TgiOccurrence(
      tgi = tgi,
      kind = ResourceKind.Exemplar,
      file = PluginFile(
        path = Path.of("/tmp/Plugins").resolve(relative).normalize(),
        relativePath = relative,
        kind = PluginFileKind.Dat,
        state = PluginFileState.Enabled,
        sizeBytes = 1,
        modifiedMillis = 1
      ),
      packageOrdinal = packageOrdinal,
      entryOrdinal = 0
    )
end TgiOverrideDetailsSuite

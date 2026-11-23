package ch.jevans.sc4menu.dbpf

import ch.jevans.sc4menu.testing.SyntheticPng

import ch.jevans.sc4menu.dbpf.PngValidation

class PngValidationSuite extends munit.FunSuite:
  test("accepts a fully decodable synthetic PNG and returns its dimensions") {
    assertEquals(PngValidation.validate(SyntheticPng.bytes(176, 44)), Right(176 -> 44))
  }

  test("rejects bytes that only resemble arbitrary persisted icon data") {
    assert(PngValidation.validate(Array[Byte](1, 2, 3, 4)).isLeft)
  }

  test("rejects a truncated PNG after its signature and IHDR") {
    val truncated = SyntheticPng.bytes(176, 44).take(24)
    assert(PngValidation.validate(truncated).isLeft)
  }
end PngValidationSuite

package ch.jevans.sc4menu.managed

import java.io.IOException
import java.nio.file.Path
import java.time.Instant
import scala.collection.mutable.ArrayBuffer

class ManagedProjectHealthOutputEvidenceSuite extends munit.FunSuite:
  private val paths = Vector("first.dat", "second.dat", "third.dat").map(Path.of(_))

  test("missing and existing observations preserve vector order while existence short circuits") {
    val calls = ArrayBuffer.empty[Path]
    val evidence = ManagedProjectHealthOutputEvidence(path => {
      calls += path
      path == paths(1)
    }, _ => fail("unexpected timestamp probe"))
    assertEquals(evidence.missingOutputFiles(paths), Vector(paths(0), paths(2)))
    assertEquals(calls.toVector, paths)
    calls.clear()
    assert(evidence.hasExistingOutput(paths))
    assertEquals(calls.toVector, paths.take(2))
    calls.clear()
    assertEquals(evidence.existingOutputFiles(paths), Vector(paths(1)))
    assertEquals(calls.toVector, paths)
  }

  test("each phase observes changed filesystem answers without reusing previous presence") {
    var present = Set(paths(0))
    // Use a live closure: the supplied function must observe the current filesystem state.
    val live = ManagedProjectHealthOutputEvidence(path => present.contains(path), _ => Instant.EPOCH)
    assertEquals(live.missingOutputFiles(paths), paths.drop(1))
    present = Set.empty
    assert(!live.hasExistingOutput(paths))
    present = Set(paths(2))
    assertEquals(live.existingOutputFiles(paths), Vector(paths(2)))
    present = Set(paths(1))
    assertEquals(live.latestExistingOutputModifiedAt(paths), Some(Instant.EPOCH))
  }

  test("latest observation completes every existence check before reading retained timestamps") {
    val calls = ArrayBuffer.empty[String]
    val evidence = ManagedProjectHealthOutputEvidence(path => {
      calls += s"exists:$path"
      path != paths(1)
    }, path => {
      calls += s"modified:$path"
      if path == paths(0) then Instant.ofEpochSecond(20) else Instant.ofEpochSecond(10)
    })
    assertEquals(evidence.latestExistingOutputModifiedAt(paths), Some(Instant.ofEpochSecond(20)))
    assertEquals(calls.toVector, paths.map(path => s"exists:$path") ++ Vector(s"modified:${paths(0)}", s"modified:${paths(2)}"))
  }

  test("timestamp failure is isolated but existence failures still propagate") {
    val failure = IOException("failed observation")
    val calls = ArrayBuffer.empty[Path]
    val evidence = ManagedProjectHealthOutputEvidence(_ => true, path => {
      calls += path
      if path == paths(1) then Instant.ofEpochSecond(30) else throw failure
    })
    assertEquals(evidence.latestExistingOutputModifiedAt(paths), Some(Instant.ofEpochSecond(30)))
    assertEquals(calls.toVector, paths)
    val failedPresence = ManagedProjectHealthOutputEvidence(_ => throw failure, _ => fail("timestamp"))
    assert(intercept[IOException](failedPresence.latestExistingOutputModifiedAt(paths)) eq failure)
  }

  test("empty observations avoid all filesystem probes") {
    val evidence = ManagedProjectHealthOutputEvidence(_ => fail("exists"), _ => fail("modified"))
    assertEquals(evidence.missingOutputFiles(Vector.empty), Vector.empty)
    assert(!evidence.hasExistingOutput(Vector.empty))
    assertEquals(evidence.existingOutputFiles(Vector.empty), Vector.empty)
    assertEquals(evidence.latestExistingOutputModifiedAt(Vector.empty), None)
  }

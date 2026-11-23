# Maintained scdbpf source overlay

The application builds scdbpf locally from its pinned published source archive. Only our changed/replacement files, checked expression patches, tests and provenance are committed. A normal clone builds the library automatically; no separate checkout, submodule, published fork JAR or manual Maven installation is needed.

## Build

Use the root README prerequisites and normal commands:

```sh
./tools/sbt test verifyScdbpfSources assembly
```

Root `test` aggregates `scdbpfFork/test`. Root assembly includes the locally compiled classes and preserves `preview_effect_template.eff` at its upstream resource path. External runtime artifacts remain separately pinned in `licenses/third-party/artifacts.tsv`; the original scdbpf binary is not a dependency. Additional focused checks:

```sh
./tools/sbt scdbpfFork/verifyScdbpfSources scdbpfFork/test
app_version=$(sed -n 's/^app.version=//p' src/main/resources/ch/jevans/sc4menu/app.properties)
./tools/verify-third-party-notices "dist/sc4-menu-builder-${app_version}.jar"
```

`verifyScdbpfSources` exercises checksum failure, required-source layout, traversal rejection, stale managed files and symlink guards with temporary fixtures. Its symlink checks require permission to create symlinks on the development machine. The build itself requires no Python and does not need an installed game.

## Upstream pin and cache

`upstream.properties` records version 0.3.0, upstream revision `1045662678814894fc220df87fc703d57689fcc6`, and source SHA-256:

```
0efd398f32213d83231e46e99663905046553b1f48b84eaeeafb220aade94f74
```

The archive URL is constructed only from a validated version:
`https://repo.maven.apache.org/maven2/io/github/memo33/scdbpf_3/<version>/scdbpf_3-<version>-sources.jar`.

`project/ScdbpfSources.scala` downloads it with the same documented curl transport as `tools/sbt`, over HTTPS without redirects and with bounded timeouts/retries to a unique temporary sibling, checks its hash, then atomically installs it in `.build-cache/scdbpf/`. Every source/resource preparation checks cached bytes again. Failed downloads are not installed; corrupt existing files are preserved and rejected. Move an invalid cache file aside and rebuild. Both the archive and generated code remain ignored. First use requires network access; offline builds additionally need the exact verified source archive in that cache and all normal sbt/compiler/dependency caches. `sbt clean` removes generated module output but retains the source download cache.

Before writing, preparation rejects symlink ancestors, unsafe/duplicate ZIP entry names and oversized entries. It validates the required exclusion paths before producing managed files. Unchanged files retain their timestamps; stale managed files are removed only inside the module's dedicated generated directories.

## Changes and provenance

1. Exclude upstream `scdbpf/internal/QfsCompression.scala` entirely, including all its nested compiled classes.
2. Exclude upstream `scdbpf/QfsDecompression.java`. Replace it with the tracked Java decoder under `src/main/java/scdbpf/`, retaining its original API/package. The decoder is adapted from Nicholas Hayes's [DBPFSharp QfsCompression.cs](https://github.com/0xC0000054/DBPFSharp/blob/c02db81c7d0a18eece49dc2b0b454fb7bafc18b6/src/DBPFSharp/QfsCompression.cs), revision `c02db81c7d0a18eece49dc2b0b454fb7bafc18b6`, source SHA-256 `b3d3c8df6f0096f6e2d6d024b881a73fb26a2c4b975e84ccfbc69d38049d4130`. MIT and the original zlib adaptation notice are preserved. No other DBPFSharp helpers are imported.
3. Exclude upstream `scdbpf/DbpfPackager.scala` and use our tracked version under `src/main/scala/scdbpf/`. Header detection, size decoding, the `3DMD` false-positive workaround and exception wrapping remain upstream behavior. `compress` returns the input unchanged, deliberately taking the existing uncompressed fallback path. Current application outputs already request uncompressed entries. Previously compressed input is passed through; the fork has no encoder.
4. `source-patches.tsv` changes two exact `Exemplar.scala` SortedMap expressions to explicit `(using ordering)` syntax for Scala 3.8 compilation. Each preimage must appear exactly once; mismatches fail preparation. These patches change argument syntax, not property ordering.

The decoder validates every command's input/output range and backward reference, requires the advertised 24-bit output length, and uses forward byte copying for overlapping references. It allocates no output itself. `DbpfPackager` allocates at most the SC4 24-bit declared length (16,777,215 bytes). Exact-output streams without an EOF opcode and padding after an explicit EOF retain upstream compatibility. Malformed data becomes `DbpfDecodeFailedException`; ordinary scanner diagnostics/recovery stay at the application boundary.

Retained source is covered by `licenses/third-party/scdbpf-MIT.txt` and embedded component notices; replacement terms are in `dbpfsharp-MIT.txt` and `dbpfsharp-zlib.txt`. The packaged `scdbpf-source-fork.txt` records alterations. The application-owned material is MIT under the root `LICENSE`; that grant does not replace these component licenses. The excluded implementations are not part of the rebuilt library. Preserve the checked exclusions when updating the upstream source.

## Deliberate update procedure

1. Review the upstream release/source history, POM dependencies, license headers and archive layout. Do not restore the excluded codecs as an automatic merge resolution.
2. Obtain the new source archive independently from Maven Central and calculate SHA-256. Update version/hash/revision in `upstream.properties`, `scdbpf.version` in app metadata, and the packaged `licenses/third-party/scdbpf-source-fork.txt` provenance together. Build preparation rejects disagreement between that notice and the source pin. Never copy a mismatch hash from an error into the pin without reviewing the new source.
3. Compare the retained upstream `DbpfPackager` behavior against our replacement, especially framing and exception handling. Port relevant upstream fixes deliberately. Re-review the exact expression patches; changing preimages requires reviewing the corresponding upstream change.
4. Review runtime dependencies in `build.sbt` against the upstream POM. If they change, audit new source licenses and update the external artifact inventory/hashes and required notices. Source rebuild output is not an immutable upstream binary hash; its inputs and overlays are the reproducibility record.
5. Run preparation/codec checks, the full isolated sequential headless application suite, and assembly. Confirm no original scdbpf binary appears in `Runtime / externalDependencyClasspath`, no `QfsCompression` class/TASTy appears in the application JAR, the Java decoder bytes equal the local compiled replacement, and all notices match.
6. For codec/header changes, repeat read-only compressed-resource differential checks and benchmarks on an available local game/mod corpus. Record aggregate counts, hashes and timings; do not commit proprietary payloads or upstream disassembly.
7. Verify a fresh checkout with no source archive, generated fork code or private settings. Build a disposable portable ZIP and run `tools/verify-release-zip`; record commands, results and limitations, then commit the complete reviewed update.

If changing the DBPFSharp source used for the decoder, update its pinned revision/source hash in this guide and the packaged provenance notice, re-review source ancestry, and refresh applicable license texts as part of the same change.

Compression can be added later only through a reviewed permissive encoder and SC4 output compatibility tests. If upstream adopts a cleared codec, returning to its official dependency requires the same provenance, runtime inventory and artifact checks.

## Verification scope

The decoder contracts use synthetic command streams, malformed input, overlap and header cases. Source-preparation checks cover archive and filesystem guards. The update procedure additionally requires checking exclusion of the original compressor, identity of the rebuilt replacement and preservation of required resources. Automated packaging checks verify the payload and required notices. See [contributor verification](../../docs/testing.md) for the full gate.

A read-only local differential on the original replacement covered five core DATs, 82,847 compressed resources and 1,396,041,244 decoded bytes across 13 types, with zero mismatches or rejections. Aggregate compressed corpus SHA-256: `271691472d8a82666e3cd4fabcf6edb873046a485196bf6b20c14ae202d29cb8`. This is scoped compatibility evidence, not coverage of every mod or future decoder change. Proprietary corpus payloads are not distributed; a contributor without them can run the reproducible synthetic gate. See [performance methodology](../../docs/performance.md) when qualifying changed decoding costs.

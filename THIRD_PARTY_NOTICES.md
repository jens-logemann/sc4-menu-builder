# Third-party software notices

This application contains third-party software under the terms identified below. Project-owned material uses the MIT license in `LICENSE`; that grant does not replace these third-party licenses. Full texts and upstream notices are in `licenses/third-party/`, also embedded in the JAR at `META-INF/sc4-menu-builder/` and supplied beside the JAR in portable packages.

## Rebuilt scdbpf source component

The application builds a local scdbpf source component from the checksum-pinned 0.3.0 source archive. Both upstream QFS codec implementations are excluded before compilation. The original scdbpf binary is not a runtime dependency.

Our decoder is adapted from [DBPFSharp's pinned MIT/zlib source](https://github.com/0xC0000054/DBPFSharp/blob/c02db81c7d0a18eece49dc2b0b454fb7bafc18b6/src/DBPFSharp/QfsCompression.cs), with bounds checks and scdbpf API adaptation. Compression returns input unchanged. Retained scdbpf source carries MIT and embedded PureImage MIT/Rapture Apache notices. Two checked Scala compatibility expression patches are applied. `scdbpf-source-fork.txt`, `dbpfsharp-MIT.txt` and `dbpfsharp-zlib.txt` record provenance and terms.

Build/update instructions are in `fork/scdbpf/UPSTREAM.md`; the source archive/hash pin is in `fork/scdbpf/upstream.properties`. No upstream code has been relicensed.

## Resolved runtime artifacts

The inventory covers all eight resolved external runtime JARs, including transitive dependencies. The versioned `scala3-library_3` artifact is a compatibility bridge with no classes; runtime classes are in `scala-library`. Artifact hashes and required text files are pinned in `licenses/third-party/artifacts.tsv`. Builds reject changed dependency sets or bytes until that inventory is reviewed.

| Maven coordinate | License evidence | Attribution / included texts |
| --- | --- | --- |
| `org.scala-lang:scala3-library_3:3.8.2` | Apache-2.0 | Scala/EPFL and Lightbend, Inc. dba Akka; `apache-2.0.txt`, `scala-NOTICE.md`. |
| `org.scala-lang:scala-library:3.8.2` | Apache-2.0 | Same Scala upstream license/notice; source headers also credit Typesafe Inc. (2012–2014). |
| Local scdbpf source component (upstream 0.3.0) | Retained MIT/Apache code; replacement MIT/zlib decoder | Copyright (c) 2014 memo; Nicholas Hayes (2023, 2025, 2026); scdbpf/PureImage MIT, Apache text, DBPFSharp MIT/zlib and source-fork provenance. Built locally, not an external binary inventory row. |
| `org.parboiled:parboiled-scala_2.13:1.3.1` | Apache-2.0 | Copyright (C) 2009–2011 Mathias Doenitz; `apache-2.0.txt`. |
| `org.parboiled:parboiled-core:1.3.1` | Apache-2.0 plus embedded BSD-3-Clause | Mathias Doenitz; source headers also credit Google Inc. (2007) and Chris Leishman (2013). Base64: Copyright (c) 2004 Mikael Grev, MiG InfoCom AB; `parboiled-Base64-BSD.txt`. |
| `io.github.memo33:jsquish:2.1.0` | POM/root BSD-3-Clause; distributed source headers MIT | Copyright (c) 2006 zDimensions G.P. in root license; source headers credit Simon Brown (2006) and memo (2016). Preserve both `jsquish-BSD.txt` and `jsquish-MIT.txt`. |
| `com.formdev:flatlaf:3.6.2` | Apache-2.0 plus embedded MIT | Copyright 2019–2025 FormDev Software GmbH; adapted source also credits JetBrains s.r.o. (2000–2020). Minimal JSON: EclipseSource (2013, 2016); `flatlaf-minimal-json-MIT.txt` and Apache text. |
| `org.scala-lang.modules:scala-collection-compat_3:2.9.0` | Apache-2.0 | EPFL and Lightbend; `apache-2.0.txt`, `scala-collection-compat-NOTICE.txt`. |
| `io.github.memo33:scala-unsigned_2.13:0.2.0` | BSD-2-Clause | Copyright (c) 2011–2013 Nate Nystrom; `scala-unsigned-BSD.txt`. |

### Code embedded within dependencies

- **scdbpf PureImage compatibility fork:** PureImage 0.1.1, MIT, Copyright (C) 2013 Stephen Judkins. Its original license is retained in `pureimage-MIT.txt`.
- **scdbpf Rapture compatibility fork:** Rapture IO 0.9.1/Core 0.9.0, Apache-2.0, Copyright 2010–2014 Jon Pretty, Propensive Ltd. scdbpf identifies these as compatibility forks; the original headers have no separate NOTICE file.
- **FlatLaf Minimal JSON fork:** MIT wording and copyrights are retained from the exact published sources; parser/support classes are included in FlatLaf's JAR.
- **parboiled Base64:** BSD wording and copyright are retained from its published source header; its class is included in parboiled-core's JAR.
- **JSquish:** All inspected published Java source headers use MIT wording, despite the root/POM BSD declaration. Both notices are included without asserting that one supersedes the other.

This project consumes the published binary dependencies without source modifications. Assembly combines their contents and omits manifests, module descriptors and signatures as configured in `build.sbt`. Required notice texts are preserved separately from assembly's default handling of upstream resource collisions.

## Scope and maintenance

This inventory covers runtime dependencies in the portable application JAR. Test/build tools (including munit, sbt, sbt-assembly and the compiler), a separately installed JDK, game/mod data and user-supplied artwork are not distributed in that JAR. A future installer bundling a JDK or additional libraries requires its own updated inventory.

For dependency upgrades, resolve `Runtime / externalDependencyClasspath`, inspect the exact JAR/POM and published source licenses, update artifact hashes and notices, and rerun `./tools/verify-third-party-notices <application-jar>` plus the release ZIP checks. Mechanical verification establishes payload integrity; review source provenance and applicable terms when changing components. Provenance for the retained texts is in `licenses/third-party/README.md`.

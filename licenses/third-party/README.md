# Third-party license text provenance

The texts here accompany [THIRD_PARTY_NOTICES.md](../../THIRD_PARTY_NOTICES.md). They apply to their named upstream components, not to the project as a whole. `artifacts.tsv` pins the exact resolved runtime binary hashes and required text files. The rebuilt source component uses the adapted decoder and checked exclusions described in `scdbpf-source-fork.txt`.

| File | Exact source |
| --- | --- |
| `apache-2.0.txt`, `scala-NOTICE.md` | [Scala 3.8.2 LICENSE](https://github.com/scala/scala3/blob/6e95f60607d251bf0483b6fb3cc07c595b49dc25/LICENSE) and [NOTICE](https://github.com/scala/scala3/blob/6e95f60607d251bf0483b6fb3cc07c595b49dc25/NOTICE.md). The common Apache text also applies to FlatLaf, parboiled, collection-compat and scdbpf's Rapture fork. |
| `scala-collection-compat-NOTICE.txt` | [2.9.0 NOTICE](https://github.com/scala/scala-collection-compat/blob/974b3a79efb3e3be846937734ebbfc8fbf050241/NOTICE). |
| `scdbpf-MIT.txt` | [0.3.0 LICENSE](https://github.com/memo33/scdbpf/blob/1045662678814894fc220df87fc703d57689fcc6/LICENSE). |
| `dbpfsharp-MIT.txt`, `dbpfsharp-zlib.txt` | DBPFSharp [pinned License.txt](https://github.com/0xC0000054/DBPFSharp/blob/c02db81c7d0a18eece49dc2b0b454fb7bafc18b6/License.txt) and zlib notice in its [QfsCompression.cs](https://github.com/0xC0000054/DBPFSharp/blob/c02db81c7d0a18eece49dc2b0b454fb7bafc18b6/src/DBPFSharp/QfsCompression.cs). |
| `scdbpf-source-fork.txt` | Local source pin, excluded files, alteration record and decoder-source provenance. |
| `pureimage-MIT.txt` | [Original PureImage 0.1.1 LICENSE](https://github.com/stephenjudkins/pureimage/blob/8dcface49631133a9eb9b96457443817150d19de/LICENSE). |
| `jsquish-BSD.txt` | [2.1.0 LICENSE](https://github.com/memo33/jsquish/blob/0fe9d3350074d4f03b8af64cb84f38d2d16ae76d/LICENSE). |
| `jsquish-MIT.txt` | Header of `com/github/memo33/jsquish/Squish.java` in the [2.1.0 source archive](https://repo.maven.apache.org/maven2/io/github/memo33/jsquish/2.1.0/jsquish-2.1.0-sources.jar). That archive's source paths retain an older namespace; compiled classes use `io.github.memo33.jsquish`. |
| `flatlaf-minimal-json-MIT.txt` | Header of `com/formdev/flatlaf/json/JsonParser.java` in the [3.6.2 source archive](https://repo.maven.apache.org/maven2/com/formdev/flatlaf/3.6.2/flatlaf-3.6.2-sources.jar). Other parser support headers repeat the same text with 2016 or 2013/2016 copyrights. |
| `parboiled-Base64-BSD.txt` | Header of `org/parboiled/common/Base64.java` in the [1.3.1 source archive](https://repo.maven.apache.org/maven2/org/parboiled/parboiled-core/1.3.1/parboiled-core-1.3.1-sources.jar). |
| `scala-unsigned-BSD.txt` | [0.2.0 BSD-LICENSE.txt](https://github.com/memo33/scala-unsigned/blob/966b1b09e3011454ec5adefe1c427af0245812d1/BSD-LICENSE.txt). |

The original Rapture copyright is recorded in the main notices, from `streams.scala` in [IO 0.9.1 sources](https://repo.maven.apache.org/maven2/com/propensive/rapture-io_2.10/0.9.1/rapture-io_2.10-0.9.1-sources.jar) and `core.scala` in [Core 0.9.0 sources](https://repo.maven.apache.org/maven2/com/propensive/rapture-core_2.10/0.9.0/rapture-core_2.10-0.9.0-sources.jar). Neither archive provides a separate NOTICE.

Upstream license wording is retained. CRLF line endings are normalized to LF and terminal blank lines removed; comment framing/indentation is removed for texts extracted from source headers. No license terms are changed. Source archives are audit inputs and are not committed or packaged.

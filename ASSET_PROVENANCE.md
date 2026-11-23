# Asset provenance and license scope

This inventory covers the current tracked application artwork and the external artwork the application reads at runtime. It records origins and distribution boundaries; it does not replace a source license or third-party license notices.

## Application icon

The project owner confirmed on 2026-09-30 that the application-icon concept was created by the AI assistant during this project's development. It is AI-generated project artwork, rather than an icon extracted from SimCity 4. The retained source crop is the authoritative source for the large icons. Small icons are drawn programmatically as a simplified road/menu glyph by the project's Java generator.

| Asset | Origin and derivation | Distribution decision |
| --- | --- | --- |
| `packaging/icons/source/sc4-menu-builder-source.png` | Owner-confirmed AI-generated concept artwork; retained source crop. | Retain as project artwork, with this provenance record. |
| `packaging/icons/png/sc4-menu-builder-*.png` (11 files) | Generated from the source crop or the simplified small-size glyph by `tools/icon-generator/AppIconGenerator.java`. | Retain as packaging derivatives. |
| `packaging/icons/sc4-menu-builder.ico` and `packaging/icons/sc4-menu-builder.icns` | Platform containers produced by the same generator. | Retain for Windows/macOS packaging. |
| `src/main/resources/ch/jevans/sc4menu/app-icons/sc4-menu-builder-*.png` (10 files) | Bundled runtime derivatives produced by the same generator. | Retain for application windows and launchers. |

Source PNG SHA-256:

```text
56c99889bfe3da9c909874e33887b0553a4758546ab4a1b7bb1ad225c41ec3ab
```

Regenerate using `./tools/generate-app-icons`. The source and generator are documented in [the icon README](packaging/icons/README.md). This inventory records the owner's confirmation and the checked-in derivation chain; an exact image-generation model, original prompt and generation-session identifier are not established here. AI generation alone is not a guarantee of exclusive copyright or clearance of third-party rights.

## Game and mod artwork

| Material | Source and handling | Distribution decision |
| --- | --- | --- |
| Core menu icons (18 parent menus and 5 groups) | Extracted from the user's configured installed core DATs during background startup; cached under `AppPaths.cacheDirectory`. | Do not distribute extracted images or caches. The current source tree and fresh assembly contain no bundled core menu PNGs. |
| Entry icons, submenu/button artwork and other mod resources | Read from the user's configured game, Plugins and source folders. | External input, not project artwork. This project grants no rights to redistribute those resources. |
| User-imported artwork and generated icon strips | Supplied or created through resource-editing workflows; may enter user-requested generated DBPF output. | Rights depend on the input artwork. Conversion or packaging does not change its license. |
| Executable research dumps and external research inputs | Local ignored `vendor/` material, not application assets. | Keep out of source and release packages. |

## Documentation screenshots

The [README](README.md#a-water-tower-workflow) uses captures of SC4 Menu Builder with an installed SimCity 4 mod collection. The captures illustrate the application interface and show game and mod artwork, including SimGoober’s Water Towers. The depicted game and mod artwork retains its respective ownership and falls outside the project’s MIT grant. The screenshots live in `docs/screenshots/` for documentation. The application JAR and portable ZIP exclude them.

## Adopted project license

The owner adopted the [MIT license](LICENSE) on 2026-10-01 for project-owned source code, tests, development/build tools, documentation and application artwork, including the icon source and its packaged/runtime derivatives above. Copyright attribution is `Copyright (c) 2026 Jens Logemann`. The grant covers material to the extent the project owner holds the relevant rights; AI artwork provenance does not establish exclusive copyright or third-party clearance.

The standard license text is reproduced from [the Open Source Initiative's MIT license](https://opensource.org/license/mit). Preserve its copyright and permission notice when redistributing project material. The license is embedded at `META-INF/sc4-menu-builder/LICENSE` in the application JAR and supplied as `LICENSE` beside the JAR in portable packages.

Third-party library/source-overlay code retains its own copyrights and terms recorded in [THIRD_PARTY_NOTICES.md](THIRD_PARTY_NOTICES.md) and `licenses/third-party/`. The project license does not relicense game/mod data, user-imported artwork, externally supplied research inputs or third-party quoted/copied material.

## Inventory maintenance

Audit tracked media when adding or replacing artwork:

```sh
git ls-files | rg -i '\.(png|jpg|jpeg|gif|svg|ico|icns|webp|ttf|otf|wav|mp3|ogg|fsh)$'
```

For new assets, record their source, owner/provider, applicable license or permission, modifications, and packaging destinations here before publication. This extension-based scan is an inventory aid, not a complete license or secret audit.

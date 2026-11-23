# SC4 Menu Builder Application Icons

This folder contains the application icon assets generated from the retained project artwork: a dark SC4PAC-style app tile with landscape, road, and transit menu cards feeding a submenu tree. Large sizes use a generated tile background, draw the source crop slightly larger under a full-tile clip, and redraw the rounded border so the original crop's baked border falls outside the visible icon while the artwork still reaches the border. Small Windows/runtime sizes are generated as a simplified road/menu glyph instead of a direct downscale so the title-bar and taskbar icon remains readable.

Authoritative source:

- `source/sc4-menu-builder-source.png`
- `tools/icon-generator/AppIconGenerator.java`
- `tools/generate-app-icons`

Generated packaging assets:

- `sc4-menu-builder.ico` for Windows `jpackage --icon`.
- `sc4-menu-builder.icns` for macOS `jpackage --icon`.
- `png/sc4-menu-builder-*.png` for Linux/package metadata and manual inspection.

Bundled runtime assets are generated into `src/main/resources/ch/jevans/sc4menu/app-icons/` and loaded by `ch.jevans.sc4menu.ui.AppIcon`.

## Provenance

The project owner confirmed on 2026-09-30 that the concept artwork was created by the AI assistant during project development. The large icons derive from that AI-generated source crop; the small glyphs are drawn by the project generator. The [asset inventory](../../ASSET_PROVENANCE.md) records the source hash, derivatives, distribution scope, and adopted project MIT license. These application icons are separate from the game menu images extracted locally at runtime.

Regenerate after changing the Java generator:

```sh
./tools/generate-app-icons
```

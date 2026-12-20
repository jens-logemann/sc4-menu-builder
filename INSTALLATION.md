# SC4 Menu Builder Installation

SC4 Menu Builder is early alpha software for organizing SimCity 4 menu entries and submenu buttons. Use it with a test profile; wider public validation is still pending. Back up your Plugins folder before serious use.

The tool is designed to be non-destructive: it writes generated patch DAT files into a configured output folder instead of editing your existing plugins.

## Requirements

- Windows, macOS, or Linux.
- Java 25 or newer on your PATH.
- A working SimCity 4 Deluxe installation.
- Your SimCity 4 Plugins folder.
- For in-game custom submenu support: [memo's Submenus DLL][submenus-dll] installed in your Plugins folder.

Optional but recommended:

- A canonical submenu collection such as the [Scoty Submenus & Icons Collection][scoty-submenus]. The tool can use it as a suggested menu tree and as a source for button masks/overlays.

## 1. Install Java 25

1. Download Eclipse Temurin Java 25 from [Adoptium](https://adoptium.net/temurin/releases/).
2. Install the JDK or JRE for your operating system.
3. On Windows, enable the installer option that makes `java` available from the command prompt if it is offered.
4. Verify the installation:

```bat
java -version
```

The output should report Java 25 or newer.

## 2. Install SC4 Menu Builder

1. Download the release ZIP, named like `sc4-menu-builder-<version>.zip`.
2. Extract the ZIP. It contains a folder named `SC4 Menu Builder`.
3. Move the extracted `SC4 Menu Builder` folder to a writable location, for example:
   - Windows: `C:\Games\SC4 Menu Builder`
   - macOS: `~/Applications/SC4 Menu Builder`
   - Linux: `~/Applications/SC4 Menu Builder`
4. Keep the files inside that folder together:
   - `sc4-menu-builder.jar`
   - `start.vbs` for Windows double-click launch without a shell window
   - `start.sh` for macOS or Linux
   - `start.command` for macOS
   - `icons`
   - `LICENSE` for the project MIT license
   - `THIRD_PARTY_NOTICES.md` and `licenses/third-party` for bundled component terms
   - `INSTALLATION.md`
   - `RELEASE_NOTES.md`
5. Do not place the tool in `Program Files` or another protected system folder unless you know it is writable. The current portable build stores its settings, cache, and logs inside the `SC4 Menu Builder` folder.

## 3. First Launch

Windows:

- Double-click `start.vbs`.
- If you need diagnostic console output, open Command Prompt in the tool folder and run:

```bat
java -jar sc4-menu-builder.jar
```

macOS:

- Double-click `start.command`, or run:

```sh
./start.sh
```

Linux:

```sh
./start.sh
```

You can also run the JAR directly:

```sh
java -jar sc4-menu-builder.jar
```

The first launch opens the Welcome Wizard. If required paths are missing, the wizard includes Settings so you can configure them before the tool starts loading SC4 data.

If macOS or Linux reports that the launch script is not executable, open a terminal in the `SC4 Menu Builder` folder and run:

```sh
chmod +x start.sh start.command
```

## 4. Configure Paths

SC4 Menu Builder can auto-detect common locations. If it asks for a search root, choose the drive or folder that contains your SimCity 4 installation and user Documents folder.

Important settings:

- **Plugins**: your SimCity 4 Plugins folder.
  - Windows default: `Documents\SimCity 4\Plugins`
- **Core Game Data**: the SimCity 4 installation folder that contains `SimCity_1.dat` through `SimCity_5.dat`.
  - GOG example: `C:\Program Files (x86)\GOG Galaxy\Games\SimCity 4 Deluxe Edition`
  - Steam example: `C:\Program Files (x86)\Steam\steamapps\common\SimCity 4 Deluxe`
- **Locale DAT**: the language file used for Maxis names and descriptions.
  - English example: `<Core Game Data>\English\SimCityLocale.dat`
- **Output Folder**: where SC4 Menu Builder writes generated patch DAT files.
  - Recommended default: `<Plugins>\zz_sc4-menu-builder`
  - The tool can create this folder if it does not exist.
- **Canonical Tree Source**: optional suggested submenu tree source.
  - If using the [Scoty collection][scoty-submenus], you can select the parent folder `Scoty_SubMenus_Collection_3`; the tool will use the correct internal tree folder.
- **Button Overlay Source**: optional menu-button icon overlays/masks.
  - If using the [Scoty collection][scoty-submenus], this should point to `Scoty_Submenus_Mask`; the tool can pre-fill it from the collection parent.

## 5. First Scan

After Settings are accepted, the tool scans SC4 data and builds local caches. Large plugin folders can take a while the first time; this initial cache creation is expected and does not mean the tool is stuck. Later launches should be much faster because the tool can reuse those local indexes.

Core menu icons are read from your installed game data during this scan and cached locally; they are not distributed with the tool. Before the scan finishes, the initial menu tree uses generic icons.

The cache is local to the tool folder and can be rebuilt from the Maintenance menu if needed.

## 6. Write Changes For The Game

1. Organize entries or buttons in the UI.
2. Open the **Export** tab and review planned changes.
3. Use **Write DBPF...** to write or update the generated patch DAT file in the configured output folder.
4. Start SimCity 4 and check the menu in-game.

The tool does not edit original plugin DAT, SC4Lot, SC4Desc, or SC4Model files.

## Safety Notes

- This is alpha software. Back up your Plugins folder before serious testing.
- Prefer testing with a copied or temporary Plugins profile first.
- Generated files are written only to the configured output folder.
- Existing plugins are read for analysis, not modified.
- If a generated change does not behave as expected in-game, remove or rename the generated output DAT and report the issue with the relevant menu/entry details.

## Troubleshooting

### `java` is not recognized on Windows

Install Java 25 again and enable the option to add Java to PATH, or launch with the full path to `java.exe` or `javaw.exe`.

### The app starts but cannot find SimCity 4

Open Settings and verify **Core Game Data**, **Locale DAT**, and **Plugins**. If your SimCity 4 disk or Windows volume is removable, make sure it is mounted before launching the tool.

### Generated submenus do not appear in-game

Verify that [memo's Submenus DLL][submenus-dll] is installed and active in your Plugins folder. SC4 Menu Builder creates menu patch data; the game-side DLL is needed for custom submenu behavior.

### The app cannot write output

Choose an output folder inside your Plugins folder that is writable, such as `Plugins\zz_sc4-menu-builder`.

### Something looks stale or inconsistent

Use **Maintenance** in the app:

- **Project Health** checks generated output against the managed project.
- **Rebuild Managed Output** rewrites tool-managed generated output.
- **Refresh Indexes** reloads changed plugin files.
- **Rebuild Caches** discards and rebuilds local analysis caches.

Logs are stored in the tool folder under `logs`.

[scoty-submenus]: https://community.simtropolis.com/files/file/36825-scoty-submenus-icons-collection/
[submenus-dll]: https://github.com/memo33/submenus-dll

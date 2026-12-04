# ShinyGO Desktop — Manual Test Checklist

Run this on every platform before tagging a release (`desktop-v*`). Each step
says what to **DO** and what you should **SEE**. If every `✅ EXPECT` matches,
the platform passes. A `❌ FAIL` line calls out a specific wrong behavior to
watch for.

Login is off, so there are no sign-in or billing flows yet. When login is
turned on (docs/DESKTOP_APP.md, "Turning login on later"), add flows adapted
from iDEP Desktop's `electron/MANUAL_TESTING.md`.

Last run: **0.87.0**, Linux (Ubuntu 24.04 in WSL) and Windows (x64).

---

## Setup

- **Get the installers:** from the Actions run for the commit on `release`
  (Artifacts, kept 3 days), or from the GitHub release.
- **Logs:** the app writes `shinygo-electron.log` in the system temp folder:
  - Windows: `%TEMP%\shinygo-electron.log`
  - macOS: `$TMPDIR/shinygo-electron.log`
  - Linux: `/tmp/shinygo-electron.log` (when started from a terminal, R's
    output also prints there)
- **Data folder:** the log's `DATA_PARENT = ...` line shows where data115 and
  the species databases are saved. An installed app always uses a `shinygo`
  folder in the per-user app data folder (Windows: under `%APPDATA%`; macOS:
  `~/Library/Application Support`; Linux: `~/.config`). Only a dev run
  (`npm start`) puts it next to where it was started.
- **Fresh start:** to test a first launch again, close the app and delete the
  data folder.

---

## 1. Install

- **Windows:** run the `.exe`. On an unsigned test build, SmartScreen warns:
  click **More info → Run anyway**. ✅ EXPECT: installs and adds a Start menu
  entry. On a signed release build: ✅ EXPECT: no "unknown publisher" warning.
- **macOS:** open the `.dmg` and drag ShinyGO to Applications. On an unsigned
  test build, first run `xattr -cr /Applications/ShinyGO.app`. On a signed
  release build: ✅ EXPECT: opens with no Gatekeeper warning and no `xattr`.
  Test on a Mac **without R installed** at least once, to prove the app uses
  its own bundled R.
- **Linux:** `sudo apt install ./shinygo-*.deb`. ✅ EXPECT: apt installs the
  system libraries the app needs. ❌ FAIL: on launch, an error like
  `error while loading shared libraries: libXXX.so` (a library missing from
  `build.deb.depends` in `electron/package.json`; see docs/DESKTOP_APP.md,
  "Linux: system libraries in the `.deb`").

## 2. First launch

1. DO: Open ShinyGO. ✅ EXPECT: the splash screen shows the right version.
2. ✅ EXPECT: the first launch downloads data115 (the log shows `First launch:
   downloading ... data115.tar.gz`), then ShinyGO's main page loads.
   ❌ FAIL: "Server terminated" or "R exited with code ..." (check the log).

## 3. Second launch

1. DO: Close and reopen ShinyGO. ✅ EXPECT: no download (the log shows
   `Database found: .../data115/demo/orgInfo.db`), and it loads faster.

## 4. Species databases

1. DO: Pick a species other than the demo (e.g. human), paste a gene list and
   submit. ✅ EXPECT: a spinner while that species' database downloads, then
   results.
2. DO: Pick a second species (e.g. mouse). ✅ EXPECT: it downloads separately.
3. DO: Go back to the first species. ✅ EXPECT: no download, results right
   away.

## 5. Every tab

With human, then mouse:
1. DO: Open each tab: enrichment, tree, network, KEGG, STRING, and the rest.
   ✅ EXPECT: each one renders. KEGG and STRING call outside services, so they
   need internet.

## 6. Closing stops R

1. DO: Close the window (the X button). Repeat a few times, including once
   **while the app is still loading**.
2. DO: Check for a leftover R process:
   - Windows (PowerShell): `Get-Process Rscript -ErrorAction SilentlyContinue`
   - macOS: `pgrep -l R` · Linux: `pgrep -a Rscript`
   ✅ EXPECT: nothing is printed. ❌ FAIL: an R process still running. On
   Windows it locks the install folder, and the next update fails with
   "Failed to uninstall old application files: 2". (Close iDEP Desktop first
   if it is open; its R would show up too.)

## 7. Updating keeps your data

0. ✅ EXPECT: the log's `DATA_PARENT` is in the per-user app data folder, not
   in the install folder. ❌ FAIL (the bug fixed before 0.87.0's release):
   Windows showing `...\AppData\Local\Programs\shinygo\shinygo`.
1. DO: With an older version installed and a species already downloaded,
   install the new version over it.
2. DO: Open ShinyGO. ✅ EXPECT: no data115 download, and the species you used
   before loads without downloading again. ❌ FAIL: the update wiped the data
   folder and everything downloads again.
3. ✅ EXPECT: the splash shows the new version.

## 8. Update prompt

1. DO: With an older version installed, open it after a newer release is
   published. ✅ EXPECT: a prompt about the new version that opens the
   releases page.

## 9. Port 7777 already in use

1. DO: Start something on port 7777 (e.g. `python -m http.server 7777`), then
   open ShinyGO. ✅ EXPECT: it still loads (the log shows it picked another
   port). If 7777 is held by a leftover R from a previous run, kill that first,
   otherwise you're testing the wrong thing.

## 10. Offline

1. DO: With data115 and one species already downloaded, turn off internet and
   open ShinyGO. ✅ EXPECT: the app opens and enrichment works for that
   species.
2. DO: Pick a species that isn't downloaded. ✅ EXPECT: a clear message that
   the download failed, with a retry option. ❌ FAIL: the app freezes or
   crashes.
3. ✅ EXPECT: KEGG and STRING fail gracefully, since they need internet.

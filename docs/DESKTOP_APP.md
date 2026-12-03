# ShinyGO Desktop

ShinyGO as an installable desktop app for Windows, macOS and Linux, so users can
run it on their own computer with no R setup. It is built from iDEP Desktop's
Electron shell (`orditus-llc/idep-enterprise/electron/`, releases in
`orditus-llc/idep-desktop`). iDEP and ShinyGO run on the same server image, so
most of that shell carries over.

Everything lives in `electron/`. The web app is unchanged: the desktop build
copies it in at build time.

## Decisions

| Topic | Decision |
|---|---|
| Login | **Off for now.** iDEP's login code (Google sign-in, entitlement check, Stripe) is kept in place but unused. See [Turning login on later](#turning-login-on-later). |
| Payments | None. The Stripe code is there and switched off along with login. |
| Database | `data115` demo data downloaded on first launch (about 38 MB). Species databases are downloaded the first time each species is used (see step 9, not done yet). |
| Builds and releases | GitHub Actions in this repo (`gexijin/shinygo`), with releases tagged `desktop-v*` here. |
| Platforms | Windows x64, macOS arm64, Linux amd64 (.deb). |
| Signing | Reuse Orditus's Apple Developer ID and SSL.com certificates. Both can sign more than one app. Each Windows release uses up 1 prepaid SSL.com signing, from the same balance iDEP draws on. Only release tags are signed, so test builds cost nothing. |
| Branch | `v870`. |

## How it works

```
Electron (main.js)
  ├─ shows splash.html
  ├─ [login: skipped while ENTITLEMENT_URL is empty]
  ├─ finds the bundled R (runtime/R.win | R.framework | R.linux)
  ├─ spawns: Rscript --vanilla bootstrap.R   (settings passed as IDEP_* env vars)
  │     ├─ first launch: downloads data115 into the data folder
  │     └─ shiny::runApp(app/)  → ShinyGO, same as on the server
  ├─ waits for Shiny's "Listening on" line
  └─ opens a window on http://127.0.0.1:<port>
```

- **Data folder:** `shinygo/` next to where the app was launched, if that
  folder is writable; otherwise the OS user-data folder
  (`app.getPath('userData')/shinygo`). It holds `data115/`, the R log and
  the port file.
- **Logs:** `shinygo-electron.log` in the OS temp folder (shown on the
  splash), and `electron_r.log` in the data folder.
- **Version:** the splash shows the desktop version from `package.json`
  (starts at `0.87.0`).
- **Internal names:** the `IDEP_*` environment variables, the `idep_port.txt`
  file and the `__idep*` JavaScript globals were kept on purpose. Users never
  see them, and ShinyGO's `R/app_data.R` already reads `IDEP_DATABASE`.

### Files

| Path | What it is |
|---|---|
| `main.js` | Electron main process: splash, R startup, window, menus, logs |
| `bootstrap.R` | Run by the bundled R: downloads data on first launch, starts ShinyGO |
| `scripts/stage_app.js` | Copies the app (`global.R`, `ui.R`, `server.R`, `R/`, `www/`, 2 HTML files) into `electron/app/`. Runs on `npm start`, `npm run dist` and in CI. |
| `scripts/install_packages.R` | Installs ShinyGO's R packages from pinned snapshots (CRAN 2026-03-31, Bioconductor 3.21). On Windows, Bioconductor packages come as ready-made builds from Bioconductor (see below). |
| `scripts/get_r_{linux,mac}.sh`, `get_r_windows.ps1` | Local dev: builds `runtime/` (R, pandoc, packages) |
| `scripts/patch_r_*.sh`, `relocate_install_names_mac.sh`, `verify_no_host_deps_mac.sh` | Make the bundled R relocatable (unchanged from iDEP) |
| `splash.html`, `build/icon*.png` | Splash and app icons |
| `updater.js` | Checks this repo's latest GitHub release and offers a download |
| `shiny-relay*.js`, `preload/` | Keep the Shiny connection alive across laptop sleep (unchanged from iDEP) |
| `auth*.js`, `entitlement.js`, `cache.js`, `hmac.js`, `keys/`, `test-auth.js`, `.env.example` | Login code, unused while login is off |
| `MANUAL_TESTING.md` | Still iDEP's checklist; adapt in step 11 |

Not committed (see `electron/.gitignore`): `node_modules/`, `app/`,
`runtime/`, `dist/`, `.env`.

### R packages

18 from CRAN (shiny, shinyBS, shinybusy, ggplot2, plotly, gridExtra, ggpubr,
visNetwork, igraph, dendextend, dplyr, DT, RSQLite, DBI, png, tippy, plus ps
and R.utils for the species download) and 4
from Bioconductor (KEGGREST, KEGGgraph, AnnotationDbi, STRINGdb), plus their
dependencies. Not installed:

- `pathview`: `R/utils_kegg_pathview.R` has its own copy of the pathview code. (`Rgraphviz` still gets installed, as a dependency of `KEGGgraph`.)
- `org.*.eg.db`: optional. Without them, KEGG diagram nodes are labelled with Entrez IDs instead of gene symbols.
- `reactable`, `reshape2`: listed in the root `install_packages.R` but not used.

The live server runs R 4.5.1 with Bioconductor 3.21 (checked 2026-12-01), the
same versions the installer pins.

**Pinning.** Every package version, dependencies included, is fixed by the
snapshot dates in `install_packages.R`: CRAN as of 2026-03-31 and Bioconductor
3.21 as of 2025-10-17, both from Posit Package Manager, with R fixed at 4.5.1.
These are the same snapshots iDEP Desktop uses. ShinyGO installs 164 packages
in total, and only 11 of them are not also in iDEP Desktop: `STRINGdb` and
its dependencies (sqldf, gplots, hash, plotrix, gtools, caTools, gsubfn,
proto, chron, KernSmooth). So STRINGdb is the only part iDEP's builds have
never tested.

**Desktop vs website versions.** The server installed its packages at a
different time, so some versions differ: shiny 1.11.1 on the website vs
1.13.0 on desktop, ggplot2 4.0.0 vs 4.0.2, dplyr 1.1.4 vs 1.2.0, plotly
4.11.0 vs 4.12.0. The snapshot is kept so the desktop runs the versions iDEP
Desktop has been tested with. Keep this in mind if a bug only shows up on
desktop.

### Windows: Bioconductor packages

Posit Package Manager has **no Windows builds** of Bioconductor packages, so
on Windows pak compiled every Bioconductor package from source. Found while
testing step 10 (2026-12-02):

- **STRINGdb failed to install** with `ERROR: lazy loading failed for package
  'STRINGdb'` and no other message. Its code loaded fine when sourced by hand,
  all its dependencies loaded, it installs fine on Linux, and the failure
  happened with and without byte-compiling. Only R's source-install step on
  Windows fails. iDEP doesn't use STRINGdb, so iDEP's builds never ran into
  this.
- The compiled Bioconductor packages (Biostrings, IRanges, S4Vectors, XVector)
  would also need Rtools45 to build. iDEP's Windows CI installs it; a normal
  Windows PC doesn't have it.

**The fix** (`install_packages.R`, Windows only): before pak runs, install
KEGGREST, KEGGgraph, AnnotationDbi and STRINGdb, with their Bioconductor
dependencies, as **ready-made Windows builds from Bioconductor itself**
(`https://bioconductor.org/packages/3.21`). pak then sees them installed and
skips them.

- **Same versions.** Bioconductor 3.21 is a closed release (3.22 replaced it
  in October 2025), so its builds no longer change: STRINGdb 2.20.0,
  Biostrings 2.76.0, IRanges 2.42.0, AnnotationDbi 1.70.0 and Rgraphviz 2.52.0
  match the pinned snapshot exactly.
- **Built on real x64 Windows** by Bioconductor, so nothing compiles on the
  build machine and Rtools isn't needed.
- CRAN packages, and the CRAN dependencies of these four, still come from the
  pinned Posit snapshot. `type = "both"` lets GenomeInfoDbData, a data-only
  package with nothing to compile, install from source.
- macOS and Linux are unchanged. This is a deliberate difference from iDEP,
  whose Windows CI compiles Bioconductor from source with Rtools.
- Tested: STRINGdb 2.20.0 installed this way loads fine on Windows. The full
  install with the change still has to be run (step 10).

### Linux: system libraries in the `.deb`

**Problem (found 2026-12-03, first CI `.deb` on Ubuntu 24.04 in WSL):** the
app wouldn't start. First Electron failed with `libasound.so.2: cannot open
shared object file`. After installing that by hand, R exited with code 127:
`libblas.so.3: cannot open shared object file`.

**Cause:** the `.deb` declares which Ubuntu packages it needs, and apt
installs them with it. electron-builder's default list (`libgtk-3-0`,
`libnss3`, …) leaves out two that Electron needs, the sound library and
`libgbm1`. It also knows nothing about the bundled R, which is Posit's R
build and links to system libraries. The CI runner already has all of them,
so the build passed. Most Ubuntu desktops have the sound library, but few
have R's. iDEP's `package.json` has no `deb` section either, so its Linux
installer likely has the same gap.

**Fix:** a `build.deb.depends` list in `electron/package.json`: the default
list, plus the missing libraries. R's libraries came from checking every
program and library in the installed runtime for missing links:

```bash
R=/opt/ShinyGO/resources/runtime/R.linux
find $R -type f \( -name '*.so*' -o -path '*/bin/exec/R' \) \
  -exec env LD_LIBRARY_PATH=$R/lib ldd {} + 2>/dev/null | grep 'not found' | sort -u
```

| Missing | Package added | Used by |
|---|---|---|
| `libasound.so.2` | `libasound2t64 \| libasound2` | Electron (renamed in Ubuntu 24.04, hence either) |
| (common Electron need) | `libgbm1` | Electron graphics |
| `libblas.so.3`, `liblapack.so.3` | `libblas3`, `liblapack3` | R's math routines |
| `libgomp.so.1` | `libgomp1` | R and packages (OpenMP) |
| `libglpk.so.40` | `libglpk40` | igraph |
| `libtcl8.6.so`, `libtk8.6.so` | `libtcl8.6`, `libtk8.6` | R's tcltk package (unused by ShinyGO, but cheap) |

The check only finds what that WSL system lacked. A different minimal system
could lack more; rerun the check after an install to find out. The R inside
is Posit's Ubuntu 24.04 build, so the `.deb` targets Ubuntu 24.04.

### Where downloads are saved

**Problem (found 2026-12-03, installed CI build on Windows):** the log
showed `DATA_PARENT = C:\Users\<user>\AppData\Local\Programs\shinygo\shinygo`,
inside the install folder. An update replaces that folder, so every update
would delete data115 and the species databases, and everything would be
downloaded again (and nothing would work offline until then).

**Cause:** `main.js` saved data in a `shinygo` folder inside the folder the
app was started from (`process.cwd()`), if that folder was writable. The
Windows Start menu starts the app in its install folder, and the per-user
install is writable. On Linux the location depended on how the app was
started (a terminal in `~` gave `~/shinygo`). macOS was already fine,
because Finder starts apps in `/`, which the code skipped.

**Fix:** one condition in `main.js`: installed apps (`app.isPackaged`)
always use the per-user app data folder (`app.getPath('userData')`), which
updates don't touch. Dev runs (`npm start`) still use the start folder.
ShinyGO had no users yet, so no existing data needed moving. iDEP Desktop
has the same code and does have users; fixing it there would also need to
move existing data, or users would download everything again once.
Checked by step 6 of `electron/MANUAL_TESTING.md`.

## What changed from iDEP's `electron/`

- **Names:** `package.json` (`shinygo-desktop`, `com.shinygo.app`, product
  "ShinyGO", artifact names, repo, version 0.87.0), the splash, the data
  folder, the log name, and the update and release links (now
  `gexijin/shinygo`).
- **Login switch:** login runs only when `ENTITLEMENT_URL` is set in
  `electron/.env`. While it's empty, the sign-in step is skipped and the
  Account menu is hidden. `auth-integration.js` is only loaded when login is
  on, because it throws when its settings are missing.
- **App loading:** iDEP loads an R package through `run_app()`. ShinyGO is a
  plain app folder that `bootstrap.R` passes to `shiny::runApp()`. The app
  check looks for `app/ui.R` instead of `app/app.R`. The iDEP dev-package mode
  (`IDEP_APP=dev`, `idepGolemDev`) was removed.
- **Database download:** `bootstrap.R` downloads `data115` into the data
  folder before ShinyGO starts. This replaces iDEP's `download.file`/`untar`
  patching. It's needed because `runApp()` switches into the app folder, so
  ShinyGO's own fallback download would write into the installed app, which
  is read-only.
- **Packages:** an explicit ShinyGO list instead of reading iDEP's
  `DESCRIPTION`. The dev `get_r_*` scripts now use the same installer.
  `install_packages-explicit.R` (iDEP's unused list) was deleted. On Windows,
  the Bioconductor packages are installed as ready-made builds from
  Bioconductor (see [Windows: Bioconductor packages](#windows-bioconductor-packages)).
- **Icons and splash logo:** made from `www/shinygo_logo.png`, padded to a
  square. They are placeholder quality: the source is only 200×231 px.

## Steps

### Code (steps 1–9)

1. Rename the iDEP pieces in `package.json`.
2. Rename the user-visible iDEP pieces: splash, data folder, log name, update and release links. Messages that only appear with login on still say iDEP; they change when login is turned on.
3. Login switch on `ENTITLEMENT_URL`.
4. `scripts/stage_app.js` copies the ShinyGO app; the startup check looks for `ui.R`.
5. `bootstrap.R`: database download on first launch, then `shiny::runApp(app_dir)`. Tested: on an empty data folder it downloaded `data115` and ShinyGO answered over HTTP within 4 s.
6. `install_packages.R` and the `get_r_*` dev scripts install ShinyGO's package list.
7. Placeholder icons and splash logo.
8. `electron/.gitignore`.
9. On-demand species databases: The `data115` demo tarball contains an
   empty `db/` folder, so the desktop app downloads each species' database
   (`data115/db/<file>.gz`) the first time that species is used. This is
   iDEP Desktop's code with all its safeguards (from `idep-enterprise`
   `R/fct_database.R` and `R/mod_01_load_data.R`):
   - a free-disk-space check before downloading (download size plus unpacked
     size plus 500 MB), with a pop-up if there isn't room
   - a spinner during the download
   - a SQLite file check after unpacking, which catches cut-off downloads
     that unpack "successfully"
   - a truncated file left by an earlier failed download is detected and
     downloaded again
   - after a failure, the partial files are removed and a pop-up explains
     how to retry

   Where it lives:
   - `ensure_species_db()` in `R/app_data.R`, called from
     `connect_convert_db_org()` (ID conversion) and `find_pathway_db()` in
     `R/fct_enrichment.R` (enrichment)
   - helpers `db_file_ok()`, `db_download_bytes()`, `sqlite_bytes()`
   - new packages `ps` and `R.utils` (`curl` was already a dependency)

   It is only active when `SHINYGO_DESKTOP` is set, which `bootstrap.R`
   does. On the web server it returns straight away, so server database files
   are never checked, deleted or replaced.

   Tested:
   - With the flag set: the SQLite check (good, truncated and missing files),
     the size probe, a real E. coli download (26 MB, `.gz` removed afterwards),
     an instant second call, a truncated file re-downloaded, and a failed
     download returning FALSE with nothing left behind.
   - With the flag unset (the website path): returns at once and downloads
     nothing. The `tests/testthat` suite passes.
   - Opening a desktop session downloads nothing until a species is used.
   - Not tested: the "not enough disk space" pop-up, which needs a full disk.

### To do before it works end to end

10. **Run it locally.** Check: splash → ShinyGO loads → first-launch
    download → a second launch skips it → pick a species and see its database
    download → enrichment, tree, network, KEGG and STRING tabs work.
    - **Linux/WSL:** `bash electron/scripts/get_r_linux.sh`, then in
      `electron/`: `npm install` and `npm start`. Does not work on an ARM
      machine: the script only downloads the Intel/AMD R build, which is what
      the Linux release targets.
    - **Windows:** copy the repo to the Windows drive (npm and PowerShell
      don't work on `\\wsl$` paths), then in `electron\`:
      `powershell -ExecutionPolicy Bypass -File scripts\get_r_windows.ps1`,
      `npm install`, `npm start`. On an ARM laptop this runs x64 R through
      Windows' emulation, the same way the released x64 installer would run
      there.
    - **Status (2026-12-02):** the first Windows run failed at STRINGdb, which
      led to the fix in [Windows: Bioconductor packages](#windows-bioconductor-packages).
      With that fix, the Windows install finished and the app tested
      well.
    - **Known dev-only quirk (Windows, `npm start`):** sometimes R keeps
      running after the window is closed (seen in 1 of 3 runs). On Windows,
      `bin\Rscript.exe` starts a second process, `bin\x64\Rscript.exe`, and
      that second one is what survives. It holds a lock on `electron\app`, so
      the next `npm start` fails with `EBUSY` when it tries to re-stage the
      app. The installed iDEP Desktop, which closes R the same way, killed R
      every time it was tested, even when closed mid-load. So this looks
      limited to dev runs, and `main.js` is left unchanged. To clear it, close
      iDEP Desktop first if it is open, then run in PowerShell:
      `Get-Process Rscript -ErrorAction SilentlyContinue | Stop-Process -Force`.
      **Re-checked 2026-12-03 with the installed ShinyGO from CI:** after
      closing, `Get-Process Rscript` (Windows) and `pgrep -a Rscript` (Linux)
      showed nothing. So it doesn't affect users.
11. **CI workflows.** They live in this public repo (decided 2026-12-03 with
    Orditus: all desktop code is public here).
    - **Written (2026-12-03):** `.github/workflows/build-electron-{linux,mac,windows}.yml`,
      copied from iDEP's and changed as follows:
      - **No R package build.** iDEP is an R package: its workflows read the
        package name from `DESCRIPTION`, build it with `R CMD build`, install
        it into the bundled library, and copy `app.R`, `R/` and `DESCRIPTION`
        into `electron/app/`. ShinyGO is a plain app folder with no
        `DESCRIPTION`, so all of that is replaced by one step, `npm run stage`.
      - **Package check.** iDEP's check printed whether `hgu133plus2.db` was
        installed and never failed. Now the build fails if any of shiny,
        plotly, RSQLite, igraph, visNetwork, AnnotationDbi, KEGGREST,
        KEGGgraph or STRINGdb can't be loaded from the bundled library. That
        catches a silent install failure like the Windows STRINGdb one. On
        macOS the check lives in the existing "Test bundled R runtime" step,
        without iDEP's `run_app()` call.
      - **Cache key.** The installed R library is cached between runs, keyed
        by a hash of `install_packages.R`. That file holds the package list
        and the snapshot dates, so editing it starts a clean reinstall. iDEP
        also hashed its `DESCRIPTION` and had a fallback key for app version
        bumps. ShinyGO has no `DESCRIPTION`, so both are gone. The cache is
        saved only from `release` (iDEP: `main`). Tag builds can read it only
        if `release` is the repo's default branch; otherwise they reinstall
        the packages, which costs time, not money.
      - **Releases** publish to this repo with the built-in token, instead
        of iDEP's separate `orditus-llc/idep-desktop` repo and its token.
      - **Signing.** Windows: unchanged, it signs only on `desktop-v*` tags.
        macOS: iDEP signed and notarized every build. Here those steps are
        skipped when `CSC_LINK` isn't set. A tag still runs the certificate
        step, so a tag without the secrets fails instead of releasing an
        unsigned DMG.
      - **Linux:** the HDF5 settings and the `libhdf5-dev` and `libblosc-dev`
        packages are removed (they were for iDEP's rhdf5filters).
      - **Login:** the `.env` step is kept. With no login secrets set,
        `ENTITLEMENT_URL` is empty and login stays off.
    - **Triggers:** a push to the `release` branch builds unsigned test
      installers (download them from the run's Artifacts, kept 3 days). A
      `desktop-v*` tag builds the signed ones and publishes them. The "Run
      workflow" button (`workflow_dispatch`) only appears for workflows on the
      default branch, so it works only once `release` is the default.
    - **First CI run (2026-12-03):** all 3 builds passed (Windows 6 min,
      Linux 14 min, macOS 20 min; ~185 packages each).
      - **Linux:** tested on Ubuntu 24.04 in WSL on an x64 laptop. It first
        failed on missing system libraries (fixed, see
        [Linux: system libraries in the `.deb`](#linux-system-libraries-in-the-deb)).
        With them installed: the first-launch download worked, the second
        launch skipped it, and human and mouse worked in every tab including
        KEGG and STRING.
      - **Windows:** tested on an x64 laptop (native, no emulation).
      - **macOS:** not yet tested (the coworker's Mac, 2026-12-04).
    - Then merge `v870` into `release`, install the result on real machines, and check that
      closing the app ends R (see the dev-only quirk in step 10). An unsigned
      DMG is blocked by Gatekeeper; run `xattr -cr /Applications/ShinyGO.app`
      to open it. Adapt `MANUAL_TESTING.md` for ShinyGO.

### At release

- Secrets, added under Settings → Secrets and variables → Actions. The values
  come from whoever holds iDEP's:
  - Apple: `CSC_LINK`, `CSC_KEY_PASSWORD`, `APPLE_API_KEY`, `APPLE_API_KEY_ID`, `APPLE_API_ISSUER`
  - SSL.com: `ES_USERNAME`, `ES_PASSWORD`, `ES_TOTP_SECRET`, and any other the Windows workflow uses
- **The process** (decided 2026-12-03), so the site and the desktop app
  always come from the same commit:
  1. Work on the version branch (`v870`). Set `version` in
     `electron/package.json` to match the site version (0.87.0 for v870).
  2. Merge it into `release`. The server deploys `release`, and the push
     builds test installers on all 3 platforms. Install and check them.
  3. Tag that commit and push the tag:
     `git tag desktop-v0.87.0 origin/release && git push origin desktop-v0.87.0`.
     The workflows refuse a tag that doesn't match `package.json`'s version.
     They sign the installers and publish them as a GitHub release, and
     installed apps get the update prompt. (`npm version` in `electron/` also
     makes a `desktop-v*` tag, see `.npmrc`, but it tags the version branch,
     which isn't the commit on `release` after a merge.)
- **One-time setup:** create the `release` branch; point the server at
  `release` instead of a version branch; optionally make `release` the repo's
  default branch (Settings → General), which turns on "Run workflow" and lets
  tag builds reuse the package cache.

## Open questions

- **Release "latest":** `updater.js` reads this repo's *latest* release. If
  the web app ever publishes GitHub releases here too, the update check could
  pick the wrong one. At the moment the repo has no releases or tags.

## Turning login on later

The login code is still in place, so turning it on is mostly setup:

1. **Server:** add a separate `shinygoEntitlement` function to
   `orditus-llc/idep-functions` (GCP project `idep-496415`), next to iDEP's.
   It verifies the Google token against ShinyGO's OAuth client, always
   returns the free tier for now, and signs a token with audience
   `shinygo-desktop`. Deploy only that function with
   `firebase deploy --only functions:shinygoEntitlement`, so iDEP's function
   is never redeployed. An earlier draft that instead patched iDEP's function
   is at `~/idep-functions-shinygo.patch`; the separate function is preferred.
2. **Google:** create a "ShinyGO Desktop" OAuth client (type Desktop app)
   under Cloud Console → APIs & Services → Credentials. In `idep-496415` the
   sign-in page will say iDEP; a separate GCP project shows "ShinyGO".
3. **Desktop:** set `GOOGLE_OAUTH_CLIENT_ID`, `GOOGLE_OAUTH_CLIENT_SECRET` and
   `ENTITLEMENT_URL` in `.env` or the CI secrets. Point `entitlement.js` at
   audience `shinygo-desktop` (and a ShinyGO key in `keys/`, if the server
   uses its own). Rename the remaining iDEP strings in the login dialogs.
4. **R:** port iDEP's token check (`idep-enterprise` `R/auth_helpers.R`, which
   uses the `jose` package) into ShinyGO, active only when `SHINY_HMAC_SECRET`
   is set. Add `jose` to `install_packages.R`.
5. **Paid tier (later still):** give ShinyGO its own Stripe price and route
   it through the function's Stripe lookup. The desktop side already has the
   Upgrade and Manage Subscription flows.

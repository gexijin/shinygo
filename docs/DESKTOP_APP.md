# ShinyGO Desktop

ShinyGO as an installable app for Windows (x64), macOS (arm64) and Linux
(amd64 `.deb`), with R and all packages bundled, so users need no R setup. It
is built from iDEP Desktop's Electron shell (`orditus-llc/idep-enterprise`,
`electron/`), adapted for ShinyGO. Everything lives in `electron/` and
`.github/workflows/build-electron-*.yml`. The web app itself is unchanged; the
build copies it in.

Login and payments are **off**, but ready to share iDEP's (see
[Turning login on later](#turning-login-on-later)).

## How it works

```
Electron (main.js)
  ├─ shows splash.html
  ├─ starts the bundled R: Rscript --vanilla bootstrap.R
  │     ├─ first launch: downloads data115 (~38 MB) into the data folder
  │     └─ shiny::runApp(app/)  → ShinyGO, same code as the website
  └─ opens a window on http://127.0.0.1:<port>
```

- **Data folder:** the per-user app data folder, e.g.
  `C:\Users\<user>\AppData\Roaming\shinygo\shinygo`, `~/.config/shinygo/shinygo`,
  `~/Library/Application Support/shinygo/shinygo`. Holds data115 and the
  species databases. (Dev runs with `npm start` use `shinygo/` in the folder
  they were started from.)
- **Species databases** are downloaded the first time each species is used.
- **Logs:** `shinygo-electron.log` in the system temp folder; its
  `DATA_PARENT = ...` line shows the data folder.
- **R packages:** `scripts/install_packages.R` installs ShinyGO's list (18
  CRAN, 4 Bioconductor, ~185 with dependencies) from pinned snapshots: CRAN
  2026-03-31 and Bioconductor 3.21, R 4.5.1, the same snapshots iDEP Desktop
  uses. Some versions are newer than the website's (e.g. shiny 1.13.0 vs
  1.11.1), worth remembering if a bug only shows up on desktop.

## Changes from iDEP's `electron/`

- **Names:** `package.json` (`shinygo`, `com.shinygo.app`, "ShinyGO",
  version 0.87.0), splash, log name, data folder, and the update and release
  links (`gexijin/shinygo`). The internal `IDEP_*` env vars and
  `idep_port.txt` were kept on purpose; users never see them.
- **Login switch:** login runs only when `ENTITLEMENT_URL` is set. Empty means
  no sign-in step and no Account menu.
- **App loading:** iDEP is an R package started with `run_app()`. ShinyGO is
  a plain app folder: `scripts/stage_app.js` copies `global.R`, `ui.R`,
  `server.R`, `R/`, `www/` and two HTML files into `electron/app/`, and
  `bootstrap.R` runs `shiny::runApp()` on it.
- **First-launch download** is done in `bootstrap.R`, before ShinyGO starts.
  ShinyGO's own fallback would write inside the installed app, because
  `runApp()` switches into the app folder.
- **Species databases on demand:** iDEP Desktop's download code with all its
  safeguards (disk space check, spinner, SQLite check for cut-off downloads,
  cleanup and retry pop-up), in `ensure_species_db()` in `R/app_data.R`.
  Only active when `SHINYGO_DESKTOP` is set (by `bootstrap.R`), so the
  website never touches its database files.
- **Packages:** an explicit ShinyGO list instead of iDEP's `DESCRIPTION`.
- **Icons:** the hex logo redrawn in R at 1024 px (the original is 200 px).
  Windows gets `build/icon.ico` with the logo drawn separately at each size
  (16–256 px), which is much sharper than letting Windows shrink the 1024 px
  PNG. Mac and Linux shrink the 1024 px PNGs well on their own.
- **Test checklist:** `MANUAL_TESTING.md` is a ShinyGO release checklist
  instead of iDEP's sign-in and billing flows.
- **CI workflows:**
  - `npm run stage` replaces iDEP's R package build (`DESCRIPTION`,
    `R CMD build`).
  - The build fails if a key package (shiny, STRINGdb, AnnotationDbi, ...)
    can't be loaded. iDEP's check only printed a line.
  - The R library cache is keyed on `install_packages.R` only and saved from
    `release`.
  - Releases publish to this repo, not a separate release repo.
  - Mac signing and notarizing are skipped while the Apple secrets are
    missing, but a `desktop-v*` tag still requires them.

## Issues we solved

**Windows: STRINGdb failed to install** (`lazy loading failed`, no other
message). Posit's package mirror has no Windows builds of Bioconductor
packages, so they were compiled from source, which failed for STRINGdb and
needs Rtools for the others. Fix: on Windows, `install_packages.R` first
installs the 4 Bioconductor packages as ready-made builds from
`bioconductor.org/packages/3.21`. Same versions, since 3.21 is a closed
release.

**Linux: app wouldn't start** (`libasound.so.2`, then
`libblas.so.3: cannot open shared object file`). The `.deb` didn't declare
everything it needs: electron-builder's default list misses two Electron
libraries, and it knows nothing about the bundled R's. The build machine had
them all, so CI passed. Fix: `build.deb.depends` in `package.json` adds
`libasound2t64 | libasound2`, `libgbm1`, `libblas3`, `liblapack3`,
`libgomp1`, `libglpk40` (igraph), `libtcl8.6`, `libtk8.6`. Found with this,
run on a minimal Ubuntu 24.04 after installing:

```bash
R=/opt/ShinyGO/resources/runtime/R.linux
find $R -type f \( -name '*.so*' -o -path '*/bin/exec/R' \) \
  -exec env LD_LIBRARY_PATH=$R/lib ldd {} + 2>/dev/null | grep 'not found' | sort -u
```

**Windows: downloads saved inside the install folder.** The log showed
`DATA_PARENT = ...\AppData\Local\Programs\shinygo\shinygo`, so every update
would delete data115 and the species databases. `main.js` used the folder
the app was started from, which on Windows is the install folder. Fix:
installed apps always use the per-user app data folder. Verified: the log
now shows `AppData\Roaming`, and a reinstall keeps the downloads.

**Windows: R sometimes left running after closing, so updates failed.**
Updating failed with "Failed to uninstall old application files: 2" (twice;
a restart cleared it). `Get-Process Rscript` showed a leftover
`bin\x64\Rscript.exe` from the installed app, still running after ShinyGO
closed and locking files in the install folder. The same leftover caused
`EBUSY` under `npm start` (it locks `electron\app`). Cause, in `main.js`:
- R was started through `bin\Rscript.exe`, a launcher that starts the real
  R (`bin\x64\Rscript.exe`) as a second process.
- On quit, `taskkill /T` was started but not waited for, so the app could
  exit before it reached the second process. A race, hence "sometimes".

Fix: start `bin\x64\Rscript.exe` directly (one process), and wait for
`taskkill` (`spawnSync`). To clear a leftover by hand:
`Get-Process Rscript -ErrorAction SilentlyContinue | Stop-Process -Force`.
Checked by step 6 of `electron/MANUAL_TESTING.md`.

iDEP Desktop has the Linux library, data folder and R-left-running bugs too.

## Running it locally

- **Linux (x64 only):** `bash electron/scripts/get_r_linux.sh`, then in
  `electron/`: `npm install` and `npm start`.
- **Windows:** copy the repo to the Windows drive (not `\\wsl$`), then in
  `electron\`: `powershell -ExecutionPolicy Bypass -File scripts\get_r_windows.ps1`,
  `npm install`, `npm start`.

## Releasing

Step-by-step guide for first-timers: [`RELEASING.md`](RELEASING.md). In short:

The site and the desktop app always come from the same commit:

1. On the version branch (e.g. `v870`), set `version` in
   `electron/package.json` to match (0.87.0).
2. Merge into `release` (the branch the website is deployed from; the server
   still has to pull it and restart). The push builds
   unsigned test installers on all 3 platforms (Actions → the run →
   Artifacts, kept 3 days). Test them with `electron/MANUAL_TESTING.md`.
   Unsigned Mac builds need `xattr -cr /Applications/ShinyGO.app`.
3. Tag that commit:
   `git tag desktop-v0.87.0 origin/release && git push origin desktop-v0.87.0`.
   The workflows check the tag matches `package.json`, sign the installers,
   and publish a GitHub release. Installed apps then get the update prompt.

- **Signing secrets** (Settings → Secrets and variables → Actions), added by
  whoever holds iDEP's: Apple `CSC_LINK`, `CSC_KEY_PASSWORD`,
  `APPLE_API_KEY`, `APPLE_API_KEY_ID`, `APPLE_API_ISSUER`; SSL.com
  `ES_USERNAME`, `ES_PASSWORD`, `ES_TOTP_SECRET`. Each Windows release uses 1
  prepaid SSL.com signing, shared with iDEP.
- **Only desktop releases on this repo's Releases page.** The update check
  reads the newest release here, so a website release would confuse it.
- **Optional:** make `release` the default branch. That turns on "Run
  workflow" and lets tag builds reuse the package cache.

## Turning login on later

Login is shared with iDEP: the same backend (`orditus-llc/idep-functions`),
Google sign-in client, and Stripe customer and Pro subscription. The plan is
`MULTI-APP-AUTH-PLAN.md` on that repo's `plan/multi-app-auth` branch.

**Already done here** (inactive until `ENTITLEMENT_URL` is set):
- `entitlement.js`: `APP_ID = 'shinygo'`; accepts only `shinygo-desktop`
  tokens (same issuer and public key as iDEP).
- `auth-integration.js`: every backend call sends `X-App-Id: shinygo`,
  `X-App-Version` and `X-App-Platform` (`windows` / `mac` / `linux`, stored as
  `shinygo_platform`, latest check-in only). Manage Subscription shows the update dialog on
  `update_required`. Dialogs say ShinyGO.
- `R/auth_helpers.R` (uses `jose`): with login on, `server.R` refuses
  sessions without the app's token, so only the ShinyGO window can use its R
  server. The website has no key, so it skips this.
  `has_feature(session, "shinygo.premium")` is ready for future Pro features
  (unused; Pro users get that feature from Stripe).
- `test-auth.js` sends the new headers.

**To turn it on:**
1. Wait for iDEP 2.6.1 and the backend deploy. Until then the backend signs
   every token for iDEP, so ShinyGO rejects them. Let the new backend run a
   while first: rolling it back would lock ShinyGO users out.
2. Add the secrets `GOOGLE_OAUTH_CLIENT_ID`, `GOOGLE_OAUTH_CLIENT_SECRET`,
   `ENTITLEMENT_URL`, `CHECKOUT_URL`, `PORTAL_URL`, with iDEP's values. The
   workflows write them into `electron/.env`.
3. Check the backend: in `electron/`, with those values in `.env`,
   `node test-auth.js` should print `app: shinygo`.
4. Add sign-in and billing flows to `MANUAL_TESTING.md`, adapted from
   iDEP's, and check the website still runs without login.

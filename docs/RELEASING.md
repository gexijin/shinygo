# Releasing the ShinyGO desktop app

A release is a git tag, `desktop-v<version>`, on a commit in the `release` branch.
GitHub Actions then builds, signs and publishes the installers, and installed
apps show an update prompt.

- **The version lives in one place:** `electron/package.json` → `"version"`. The tag
  must match it exactly, and CI stops within seconds if it doesn't.
- **`release` is also the branch the ShinyGO website is deployed from.** Merging
  only updates the branch on GitHub. The live site changes when the server pulls
  `release` and its containers are restarted, which is a separate, manual step.
  Deploy the site from the same commit you tag, so the site and the desktop app match.

## Before your first release (one time)

GitHub → Settings → Secrets and variables → Actions. These must exist, or the
tag build fails:

- **Mac signing:** `CSC_LINK`, `CSC_KEY_PASSWORD`, `APPLE_API_KEY`, `APPLE_API_KEY_ID`, `APPLE_API_ISSUER`
- **Windows signing (SSL.com):** `ES_USERNAME`, `ES_PASSWORD`, `ES_TOTP_SECRET`. Each Windows
  release uses 1 prepaid signing credit, shared with iDEP.
- **Sign-in:** `GOOGLE_OAUTH_CLIENT_ID`, `GOOGLE_OAUTH_CLIENT_SECRET`, `ENTITLEMENT_URL`,
  `CHECKOUT_URL`, `PORTAL_URL`. The build doesn't fail without these, but **every release
  needs them**: they're baked into the installer when it's built, so a release built
  without them has sign-in off for good and can't be made to update. Changing a value
  only affects builds made after the change.

## Steps

Example: releasing 0.87.0 from the `v870` branch.

1. **Set the version.** On the version branch, check `electron/package.json` says
   `"version": "0.87.0"`. If not, change it, then commit and push.

2. **Merge into `release`.** Open a pull request `v870` → `release` on GitHub and merge it.
   - This doesn't change the live website yet (see the top of this file).
   - It builds **unsigned test installers** for Windows, Mac and Linux. Find them
     under Actions → the "Build …" runs → Artifacts. They're kept for 3 days.

3. **Test the installers** with `electron/MANUAL_TESTING.md`.
   - Windows warns that the app is unsigned: More info → Run anyway.
   - Mac: run `xattr -cr /Applications/ShinyGO.app` once after installing.
   - If something's wrong, fix it on `v870` and go back to step 2.

4. **Tag the release commit:**
   ```bash
   git fetch origin
   git tag desktop-v0.87.0 origin/release
   git push origin desktop-v0.87.0
   ```

5. **Watch Actions.** Three "Build …" runs start: Windows, Mac and Linux. All three must
   pass, and they take a while.

6. **Check the release.** GitHub → Releases → `desktop-v0.87.0` should list the
   `.exe`, `.dmg` and `.deb`.
   - Add release notes: what changed, in a few lines.
   - Download one installer and install it as a final check.

Installed apps now see "update available" the next time they start.

7. **Deploy the website** from the same `release` branch, the usual way on the server
   (pull `release`, restart the containers).

## If something goes wrong

- **"Tag … does not match electron/package.json version"**: the tag and the version
  differ. Delete the tag, fix the version on `v870`, merge again (step 2), and re-tag:
  ```bash
  git push --delete origin desktop-v0.87.0
  git tag -d desktop-v0.87.0
  ```
- **A build fails after tagging**, and no release has been published yet: fix it on
  `v870`, merge into `release`, then delete and re-create the same tag as above.
- **A bad release was published:** don't reuse its number, because people may have
  installed it. Fix the problem, then release `0.87.1`. To stop the update prompt
  in the meantime, edit the release on GitHub and tick "Set as a pre-release". The
  update check only looks at the latest full release.

## Rules

- **Only desktop releases go on this repo's Releases page.** The app's update check
  reads the newest release here, so a website release would confuse it.
- **Never change a published version.** A new fix always gets a new number.
- **Next version:** start a new branch (e.g. `v880`) and set `"version": "0.88.0"`.

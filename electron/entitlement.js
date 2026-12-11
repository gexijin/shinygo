// Entitlement JWT verification + offline-grace check.
//
// The /entitlement Cloud Function signs JWTs with our ES256 private key
// (in GCP Secret Manager). We verify those JWTs locally with the embedded
// public key. This means the Electron app can trust a cached entitlement
// without re-contacting Google/Stripe on every launch.

const fs = require('fs');
const path = require('path');
const { jwtVerify, importSPKI } = require('jose');

// Public key lives next to this file. It's committed to the repo —
// public by design (see ../auth-pricing-setup/auth-setup-instructions.md).
const PUBLIC_KEY_PATH = path.join(__dirname, 'keys', 'idep-entitlement-public.pem');

// Sent as X-App-Id; the shared backend (orditus-llc/idep-functions) serves
// iDEP and ShinyGO and signs each app's tokens for its own audience.
const APP_ID = 'shinygo';
// Sent as X-App-Platform; the backend stores it as <app>_platform.
const PLATFORM = { win32: 'windows', darwin: 'mac', linux: 'linux' }[process.platform];

// Must match the function's setIssuer() / setAudience() values. The issuer and
// key are shared with iDEP; the audience keeps the two apps' tokens apart.
const EXPECTED_ISSUER   = 'idep-entitlement';
const EXPECTED_AUDIENCE = 'shinygo-desktop';
const EXPECTED_ALG      = 'ES256';

// Offline grace: how long past the JWT's `exp` we keep honoring a cached
// entitlement when GCP can't be reached to refresh it. A client-side constant
// (no longer a server-signed `grace_until` claim), anchored to `exp` so a
// misbehaving client can't extend its own window.
const GRACE_PERIOD_SEC = 30 * 24 * 60 * 60; // 30 days

let cachedPublicKey = null;

async function loadPublicKey() {
  if (cachedPublicKey) return cachedPublicKey;
  const pem = fs.readFileSync(PUBLIC_KEY_PATH, 'utf8');
  cachedPublicKey = await importSPKI(pem, EXPECTED_ALG);
  return cachedPublicKey;
}

/**
 * Verify an entitlement JWT's signature and claims, returning its payload.
 *
 * Strictly enforces signature (ES256), issuer, and audience. Expiry is handled
 * leniently on purpose: `clockTolerance` lets jose return the claims for a
 * token up to GRACE_PERIOD_SEC past `exp` instead of throwing, so the
 * valid/grace/expired decision can be made in entitlementStatus (the offline
 * grace window). A token older than exp + grace still throws — unusable.
 *
 * @param {string} jwt - The entitlement JWT received from /entitlement
 * @returns {Promise<object>} The verified claims
 * @throws {Error} On signature failure, issuer/audience mismatch, or a token
 *   more than GRACE_PERIOD_SEC past expiry
 */
async function verifyEntitlement(jwt) {
  const publicKey = await loadPublicKey();
  const { payload } = await jwtVerify(jwt, publicKey, {
    algorithms:     [EXPECTED_ALG],
    issuer:         EXPECTED_ISSUER,
    audience:       EXPECTED_AUDIENCE,
    clockTolerance: GRACE_PERIOD_SEC,
  });
  return payload;
}

/**
 * Decide whether a verified entitlement is currently usable, from `exp` alone.
 *
 * Three states:
 *   - "valid"   : within `exp` — use as-is, no need to re-check with GCP
 *   - "grace"   : past `exp` but within `exp + GRACE_PERIOD_SEC` — must try to
 *                 refresh; usable as a fallback only if the refresh can't reach GCP
 *   - "expired" : past `exp + GRACE_PERIOD_SEC` — unusable, must re-auth
 *
 * @param {object} claims - Output of verifyEntitlement
 * @param {number} [nowSec] - Current time in seconds (for testing); defaults to real time
 * @returns {"valid"|"grace"|"expired"}
 */
function entitlementStatus(claims, nowSec = Math.floor(Date.now() / 1000)) {
  if (nowSec < claims.exp) return 'valid';
  if (nowSec < claims.exp + GRACE_PERIOD_SEC) return 'grace';
  return 'expired';
}

const SUPPORT_EMAIL = 'info@orditus.com';
const DAY_SEC = 24 * 60 * 60;

// Shown when a cached entitlement has aged past exp + grace and the servers
// still can't be reached.
const GRACE_EXPIRED_MESSAGE =
  `Can't reach ShinyGO servers for more than 30 days. Contact us at ${SUPPORT_EMAIL}.`;

// Days since the last successful check (the entitlement's `iat`).
function graceDaysSince(claims, nowSec = Math.floor(Date.now() / 1000)) {
  const lastCheck = claims.iat || (claims.exp - DAY_SEC);
  return Math.floor((nowSec - lastCheck) / DAY_SEC);
}

// From this many days without a successful check, the grace message is also
// shown in a dialog (the splash text alone is replaced too quickly to read).
const GRACE_WARN_DAYS = 3;
// Past this many days the dialog is styled as a warning.
const GRACE_URGENT_DAYS = 20;

/**
 * Splash message for a launch running on a cached entitlement in grace.
 * Escalates with how long it has been since the last successful check
 * (the entitlement's `iat`):
 *   - under 3 days : plain notice
 *   - 3 to 20 days : day count + contact
 *   - over 20 days : day count + days left before access stops + contact
 *
 * @param {object} claims - Output of verifyEntitlement (status "grace")
 * @param {number} [nowSec] - Current time in seconds (for testing)
 * @returns {string}
 */
function graceMessage(claims, nowSec = Math.floor(Date.now() / 1000)) {
  const daysSince = graceDaysSince(claims, nowSec);
  const daysLeft  = Math.max(0, Math.ceil((claims.exp + GRACE_PERIOD_SEC - nowSec) / DAY_SEC));
  if (daysSince < GRACE_WARN_DAYS) {
    return "Can't reach ShinyGO servers. Using Cached Access.";
  }
  if (daysSince <= GRACE_URGENT_DAYS) {
    return `Can't reach ShinyGO servers for the last ${daysSince} days. ` +
      `Contact us at ${SUPPORT_EMAIL}.`;
  }
  return `Can't reach ShinyGO servers for the last ${daysSince} days. ` +
    `Access ends in ${daysLeft} day${daysLeft === 1 ? '' : 's'}. ` +
    `Contact us at ${SUPPORT_EMAIL}.`;
}

// Shown when Google rejects our OAuth client itself (deleted, disabled,
// bad credentials): our problem, not the user's, and nothing they can fix.
const SERVICE_DOWN_MESSAGE =
  `ShinyGO's sign-in service is unavailable. Contact us at ${SUPPORT_EMAIL}.`;

module.exports = {
  APP_ID,
  PLATFORM,
  verifyEntitlement,
  entitlementStatus,
  graceMessage,
  graceDaysSince,
  GRACE_WARN_DAYS,
  GRACE_URGENT_DAYS,
  GRACE_EXPIRED_MESSAGE,
  SERVICE_DOWN_MESSAGE,
};

// Standalone CLI test for the PKCE OAuth flow + entitlement endpoint.
//
// Usage (PowerShell, from electron/ folder):
//   node test-auth.js
//
// Reads credentials from electron/.env (same file the full app uses).
//
// What it does:
//   1. Runs the PKCE OAuth flow against Google in your system browser.
//   2. Receives id_token + access_token + refresh_token.
//   3. Posts the id_token to the deployed /entitlement function.
//   4. Verifies the returned entitlement JWT against the embedded public key.

const path = require('path');
require('dotenv').config({ path: path.join(__dirname, '.env') });

const { exec } = require('child_process');
const { runPKCEFlow } = require('./auth');
const { verifyEntitlement, entitlementStatus, APP_ID, PLATFORM } = require('./entitlement');
const { version } = require('./package.json');

const clientId       = process.env.GOOGLE_OAUTH_CLIENT_ID;
const clientSecret   = process.env.GOOGLE_OAUTH_CLIENT_SECRET;
const ENTITLEMENT_URL = process.env.ENTITLEMENT_URL;

if (!clientId || !clientSecret || !ENTITLEMENT_URL) {
  console.error('Missing values in electron/.env. Copy .env.example to .env and fill in.');
  process.exit(1);
}

function openInBrowser(url) {
  let cmd;
  if (process.platform === 'win32')      cmd = `cmd /c start "" "${url}"`;
  else if (process.platform === 'darwin') cmd = `open "${url}"`;
  else                                    cmd = `xdg-open "${url}"`;
  exec(cmd, (err) => {
    if (err) console.error('Failed to launch browser:', err.message);
  });
}

(async () => {
  console.log('Starting Google OAuth PKCE flow…');
  console.log('Your browser should open. Sign in with your Google account.\n');

  let tokens;
  try {
    tokens = await runPKCEFlow({ clientId, clientSecret, openInBrowser });
  } catch (err) {
    console.error('\n❌ PKCE flow failed:', err.message);
    process.exit(1);
  }

  console.log('✅ Google tokens received:');
  console.log('   id_token       :', tokens.id_token?.slice(0, 60) + '…');
  console.log('   access_token   :', tokens.access_token?.slice(0, 60) + '…');
  console.log('   refresh_token  :', tokens.refresh_token ? 'present' : 'MISSING');
  console.log('   expires_in     :', tokens.expires_in, 'sec\n');

  console.log(`Calling ${ENTITLEMENT_URL}…`);
  try {
    const res = await fetch(ENTITLEMENT_URL, {
      method:  'POST',
      headers: {
        'Authorization': `Bearer ${tokens.id_token}`,
        'X-App-Id':      APP_ID,
        'X-App-Version': version,
        'X-App-Platform': PLATFORM,
      },
    });
    const body = await res.text();
    console.log(`HTTP ${res.status}: ${body.slice(0, 80)}…`);
    if (!res.ok) {
      console.error('\n❌ Entitlement call failed.');
      process.exit(1);
    }

    const { entitlement: entitlementJWT } = JSON.parse(body);
    console.log('\nVerifying entitlement JWT signature with embedded public key…');
    const claims = await verifyEntitlement(entitlementJWT);
    const status = entitlementStatus(claims);

    console.log('✅ Entitlement verified. Claims:');
    console.log('   email       :', claims.email);
    console.log('   tier        :', claims.tier);
    console.log('   features    :', JSON.stringify(claims.features));
    console.log('   exp         :', new Date(claims.exp * 1000).toISOString());
    console.log('   app         :', claims.app);
    console.log('   status      :', status);
    console.log('\n🚀 End-to-end verified: PKCE → Google → /entitlement → local signature check.');
  } catch (err) {
    console.error('\n❌ Network error calling /entitlement:', err.message);
    process.exit(1);
  }
})();

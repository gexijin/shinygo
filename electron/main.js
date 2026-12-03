// main.js
const { app, BrowserWindow, dialog, Menu, powerMonitor, shell } = require('electron');
const path = require('path');
const fs = require('fs');
const { spawn } = require('child_process');
const net = require('net');
const { checkForUpdates } = require('./updater');
const { ensureEntitlement, setupShinyRequestAuth, startProCheckout, startPortalSession, getActionIdToken, fetchCurrentTier } = require('./auth-integration');
const { getOrCreateHmacSecret } = require('./hmac');
const { initShinyRelay, relayWebPreferences, setRelayTarget, stopShinyRelay, relayStats } = require('./shiny-relay-host');
const { clearCredentials } = require('./cache');
// Node 22+ (bundled in Electron 39) provides global fetch natively

// IDEP_APP=dev selects the lightweight idepGolemDev diagnostic package instead
// of the full idepGolem app. It does NOT affect authentication: the OAuth +
// entitlement check and the HMAC handshake always run, in dev and production
// alike. There is no auth bypass. Gated on !app.isPackaged so a shipped build
// always loads the real app.
const USE_DEV_PACKAGE = !app.isPackaged && process.env.IDEP_APP === 'dev';

// THE single source of truth for which demo/species database this build ships.
// It names both the bundled directory and the tarball bootstrap.R downloads
// from bioinformatics.sdstate.edu, and it is passed to R as IDEP_DATA_VER.
//
// It MUST match `db_ver` in R/run_app.R. bootstrap.R downloads this version;
// run_app() then independently looks for whatever db_ver says. When the two
// disagree the app dies at startup: run_app() cannot find the database, tries
// to download its own version, and 404s. That is exactly what broke 2.0.0 on
// macOS after db_ver moved to data115 and the Electron side stayed on data113.
//
// Before changing this, confirm the tarball actually exists:
//   curl -sI http://bioinformatics.sdstate.edu/data/<ver>/<ver>.tar.gz
// A version that is set here but not published upstream ships an app that
// cannot launch, on every platform at once.
const DATA_VERSION = 'data115';

// The R package name has changed before (idepGolem -> idep250 -> idep) and
// could again. Nothing here may hardcode it:
// R resolves system.file(package=) and packageVersion() against the INSTALLED
// name, so a stale literal breaks the app at startup rather than at build time.
//
// Both the name and the version come from the DESCRIPTION that all three
// build workflows stage into <resources>/app/DESCRIPTION:
//   Package: -> passed to R as IDEP_APP_PKG so bootstrap.R loads the right one
//   Version: -> the "iDEP" number on the splash, which must match the web app
//
// Read lazily and memoized: this runs before the R runtime is resolved, and a
// packaged build never changes it mid-session.
let appPackageCache = null;
function getAppPackage() {
  if (appPackageCache) return appPackageCache;
  const appDir = app.isPackaged
    ? path.join(process.resourcesPath, 'app')
    : path.join(__dirname, 'app');
  const descPath = path.join(appDir, 'DESCRIPTION');
  const result = { name: '', version: '' };
  try {
    const text = fs.readFileSync(descPath, 'utf8');
    const nameMatch = text.match(/^Package:[ \t]*(\S+)/m);
    const verMatch = text.match(/^Version:[ \t]*(\S+)/m);
    if (nameMatch) result.name = nameMatch[1];
    if (verMatch) result.version = verMatch[1];
  } catch (e) {
    // Non-fatal. bootstrap.R falls back to scanning the bundled library for
    // the package, and the splash falls back to omitting the iDEP version.
    log('[app package]', 'could not read', descPath, String(e && e.message));
  }
  log('[app package]', 'name =', result.name || '(unknown)',
    'version =', result.version || '(unknown)');
  appPackageCache = result;
  return result;
}

let childProc = null;

// ---------- shutdown handlers ----------
// Registered at module top-level so they fire even if the user quits during
// startup (before createWindow finishes), which would otherwise orphan Rscript.
app.on('before-quit', () => { app.isQuitting = true; stopShinyRelay('app quitting'); safeKill(childProc); });
app.on('window-all-closed', () => app.quit());

// target="_blank" links to outside sites (GEO, NCBI, docs...) open in the
// system browser instead of a bare Electron window. Local URLs (the Shiny
// server itself, e.g. download links) keep Electron's default behavior.
app.on('web-contents-created', (_e, contents) => {
  contents.setWindowOpenHandler(({ url }) => {
    let u;
    try { u = new URL(url); } catch { return { action: 'allow' }; }
    const local = ['127.0.0.1', 'localhost', '[::1]'].includes(u.hostname);
    if (!local && (u.protocol === 'https:' || u.protocol === 'http:')) {
      shell.openExternal(url);
      return { action: 'deny' };
    }
    return { action: 'allow' };
  });
});

// Windows' save dialog maps text/html to "*.htm" and renames report.html to
// report.htm. Pin the filter to the file's own extension.
app.on('session-created', (ses) => {
  ses.on('will-download', (_e, item) => {
    const ext = path.extname(item.getFilename()).slice(1);
    if (ext) {
      item.setSaveDialogOptions({
        filters: [{ name: ext.toUpperCase(), extensions: [ext] }],
      });
    }
  });
});

// ---------- logging ----------
const LOG_FILE = path.join(app.getPath('temp'), 'idep-electron.log');
function log(...args) {
  try {
    const line = args.map(x => (typeof x === 'string' ? x : JSON.stringify(x))).join(' ');
    fs.appendFileSync(LOG_FILE, line + '\n');
    console.log(line);
  } catch {}
}

// ---------- disconnect diagnostics ----------
// Purpose: find out WHY the Shiny WebSocket dies when the app sits idle, which
// paints Shiny's grey #shiny-disconnected-overlay and strands the user.
//
// Open-source Shiny has no idle timeout: the overlay is drawn from exactly one
// place, socket.onclose. And because session$allowReconnect() is never called,
// Shiny's $allowReconnect stays false, so onDisconnected() paints the overlay
// and never retries. A single momentary drop is therefore fatal to the page.
// Something outside Shiny is closing the socket; these probes identify what.
//
// Every line is timestamped and tagged [diag] so a long idle run can be read
// with: grep '\[diag\]' <log>
// The suspects, and the probe that convicts each one:
//   - Chromium freezing the backgrounded renderer -> RENDERER TIMER STALL
//   - OS sleep / modern standby                   -> [power] suspend/resume,
//                                                    plus a main-process stall
//   - R died                                      -> rAlive=false on close
//   - Network stack teardown                      -> close code 1006
// A close code with NO stall and NO power event before it clears all of the
// above and points somewhere else entirely.
const DIAG_PREFIX = '[idep-diag] ';

function diag(...args) {
  log('[diag]', new Date().toISOString(), ...args);
}

// Injected into every page load next to HEARTBEAT_JS. Reports over console.log.
const DIAG_JS = `(function () {
  if (window.__idepDiag) return;
  window.__idepDiag = true;
  var P = '${DIAG_PREFIX}';
  var t0 = Date.now();
  function say(msg) { try { console.log(P + msg); } catch (e) {} }
  function since() { return Math.round((Date.now() - t0) / 1000) + 's'; }

  // The splash screen is a data: URL holding its whole HTML page (~35 KB);
  // log a short label instead of dumping it.
  var href = location.href;
  if (href.indexOf('data:') === 0) href = 'data:(splash page, ' + href.length + ' chars)';
  say('installed url=' + href);

  // Shiny assigns socket.onclose itself and its shiny:disconnected event does
  // not carry the CloseEvent. addEventListener('close') coexists with the
  // onclose property handler and is the only way to see the close CODE, which
  // is the single most diagnostic value here:
  //   1000 = clean, 1001 = going away, 1006 = abnormal (no close frame:
  //   process death or network teardown), 1012 = server restarting.
  var seen = (window.WeakSet ? new WeakSet() : null);
  function watchSocket() {
    try {
      var s = window.Shiny && Shiny.shinyapp && Shiny.shinyapp.$socket;
      if (!s) return;
      if (seen) { if (seen.has(s)) return; seen.add(s); }
      else if (s.__idepWatched) return;
      else s.__idepWatched = true;
      // heartbeatOk also verifies HEARTBEAT_JS's premise: it can only nudge the
      // server if setInputValue is reachable from this world. Never confirmed.
      say('socket watched readyState=' + s.readyState +
          ' heartbeatOk=' + (typeof Shiny.setInputValue === 'function') +
          ' heartbeatTimer=' + !!window.__idepHeartbeat);
      s.addEventListener('close', function (ev) {
        say('SOCKET CLOSE code=' + ev.code +
            ' wasClean=' + ev.wasClean +
            ' reason=' + (ev.reason || '(none)') +
            ' afterConnected=' + since() +
            ' visibility=' + document.visibilityState +
            ' online=' + navigator.onLine);
      });
      s.addEventListener('error', function () { say('SOCKET ERROR afterConnected=' + since()); });
    } catch (e) { say('watchSocket failed: ' + e); }
  }
  watchSocket();
  if (window.jQuery) {
    jQuery(document).on('shiny:connected', function () {
      t0 = Date.now();
      say('shiny:connected');
      watchSocket();
    });
    jQuery(document).on('shiny:disconnected', function () { say('shiny:disconnected'); });
  }
  // Shiny may still be loading when this runs; keep looking briefly. Harmless
  // no-op on the splash page, which has neither Shiny nor jQuery.
  var tries = 0;
  var poll = setInterval(function () {
    watchSocket();
    if (++tries > 60) clearInterval(poll);
  }, 1000);

  document.addEventListener('visibilitychange', function () {
    say('visibility=' + document.visibilityState);
  });
  window.addEventListener('online', function () { say('network online'); });
  window.addEventListener('offline', function () { say('network offline'); });

  // A gap much larger than the interval means this renderer stopped executing:
  // either Chromium backgrounded/froze it, or the machine slept. backgroundThrottling
  // is already false, so a stall here means the freeze is happening at a level
  // that setting does not cover.
  var TICK = 15000;
  var last = Date.now();
  setInterval(function () {
    var now = Date.now();
    var gap = now - last;
    last = now;
    if (gap > TICK * 2) {
      say('RENDERER TIMER STALL ' + Math.round(gap / 1000) + 's (expected ' + (TICK / 1000) + 's)' +
          ' visibility=' + document.visibilityState);
    }
  }, TICK);
})();`;

// Same stall detector for the main process. Comparing the two is what separates
// the two leading suspects: renderer stalls alone mean Chromium backgrounding,
// while both stalling together means the whole machine slept.
function startMainStallWatch() {
  const TICK_MS = 60000;
  let last = Date.now();
  let ticks = 0;
  const timer = setInterval(() => {
    const now = Date.now();
    const gap = now - last;
    last = now;
    if (gap > TICK_MS * 1.5) {
      diag('[main] MAIN TIMER STALL ' + Math.round(gap / 1000) + 's (expected ' + (TICK_MS / 1000) + 's)');
    }
    // Low-volume baseline (every 10 min) so an idle overnight run still has a
    // timeline to place the disconnect against.
    if (++ticks % 10 === 0) {
      diag('[main] alive uptime=' + Math.round(process.uptime()) + 's rAlive=' + rIsAlive());
    }
  }, TICK_MS);
  timer.unref();
}

function rIsAlive() {
  return !!childProc && childProc.exitCode === null && childProc.signalCode === null;
}

// powerMonitor needs the app to be ready. Unsupported event names on a given
// platform simply never fire, so registering all of them is safe.
function attachPowerDiagnostics() {
  const events = [
    'suspend', 'resume', 'lock-screen', 'unlock-screen', 'shutdown',
    'on-ac', 'on-battery', 'user-did-become-active', 'user-did-resign-active',
  ];
  for (const ev of events) {
    try {
      powerMonitor.on(ev, () => diag('[power]', ev, 'rAlive=' + rIsAlive() +
        ' relayConns=' + relayStats().conns + ' relayAlive=' + relayStats().alive));
    } catch {}
  }
  try {
    diag('[power] baseline onBattery=' + powerMonitor.isOnBatteryPower() +
         ' idleState=' + powerMonitor.getSystemIdleState(60));
  } catch {}
}

function attachWindowDiagnostics(win) {
  const wc = win.webContents;

  wc.on('console-message', (...a) => {
    // Electron >= 36 passes a single details object; older builds pass
    // (event, level, message, line, sourceId). Accept both so this keeps
    // working across an Electron bump.
    const first = a[0];
    const msg = (first && typeof first.message === 'string')
      ? first.message
      : (typeof a[2] === 'string' ? a[2] : '');
    if (typeof msg !== 'string' || msg.indexOf(DIAG_PREFIX) !== 0) return;
    let line = msg.slice(DIAG_PREFIX.length);
    // Answer the question that decides whether the user's work is recoverable:
    // if R is still up, every reactive value is still in memory and only the
    // socket was lost.
    if (line.indexOf('SOCKET CLOSE') === 0) line += ' rAlive=' + rIsAlive();
    diag('[renderer]', line);
  });

  wc.on('unresponsive', () => diag('[window] renderer unresponsive'));
  wc.on('responsive', () => diag('[window] renderer responsive again'));
  wc.on('render-process-gone', (_e, details) => diag('[window] render-process-gone', details));
  win.on('minimize', () => diag('[window] minimize'));
  win.on('restore', () => diag('[window] restore'));
  win.on('hide', () => diag('[window] hide'));
  win.on('show', () => diag('[window] show'));
}

// ---------- Shiny socket relay (docs/DESKTOP_SLEEP_RELAY.md) ----------
initShinyRelay({ diag, log });

// ---------- crash guards ----------
process.on('uncaughtException', (err) => {
  const msg = (err && err.stack) ? err.stack : String(err);
  log('[uncaughtException]', msg);
  try { dialog.showErrorBox('Uncaught Exception', msg); } catch {}
});
process.on('unhandledRejection', (reason) => {
  const msg = (reason && reason.stack) ? reason.stack : String(reason);
  log('[unhandledRejection]', msg);
});

// ---------- single instance ----------
const gotLock = app.requestSingleInstanceLock();
if (!gotLock) app.quit();
else app.on('second-instance', () => {
  if (global.win) {
    if (global.win.isMinimized()) global.win.restore();
    global.win.focus();
  }
});

// ---------- helpers ----------
function getRuntime() {
  const rp = app.isPackaged ? process.resourcesPath : __dirname;

  if (process.platform === 'win32') {
    const R_ROOT = path.join(rp, 'runtime', 'R.win');
    const binDir = path.join(R_ROOT, 'bin');
    const rscript = path.join(binDir, 'Rscript.exe');
    if (!fs.existsSync(rscript)) {
      const msg = `Could not locate bundled Rscript.exe.\nresourcesPath: ${rp}\nExpected at: ${rscript}\n`;
      log('[FATAL]', msg);
      try { dialog.showErrorBox('Rscript.exe Not Found', msg + `\nLog: ${LOG_FILE}`); } catch {}
      return null;
    }
    const libDir = path.join(R_ROOT, 'library');
    log('[R runtime]', 'R_ROOT=', R_ROOT, 'libDir=', libDir, 'rscript=', rscript);

    // rmarkdown shells out to pandoc; it's not an R package, so it's bundled
    // separately (see get_r_windows.ps1 / build-electron-windows.yml).
    // RSTUDIO_PANDOC is the env var rmarkdown::find_pandoc() checks first —
    // same mechanism RStudio uses to point at its own bundled copy.
    const pandocDir = path.join(rp, 'runtime', 'pandoc.win');
    return {
      rscript,
      env: {
        R_HOME: R_ROOT,
        R_USER: R_ROOT,
        // Isolate the bundled runtime: never inherit a host site library,
        // so a relocated R uses only the bundled package tree. R_LIBS_USER
        // (the bundled library dir) is set at the spawn call below.
        R_LIBS_SITE: '',
        RSTUDIO_PANDOC: pandocDir,
        PATH: [binDir, pandocDir, process.env.PATH || ''].filter(Boolean).join(';'),
      },
    };
  }

  if (process.platform === 'darwin') {
    const rscript = path.join(rp, 'runtime', 'R.framework', 'Resources', 'bin', 'Rscript');
    if (!fs.existsSync(rscript)) {
      log('[macOS] Rscript not found at ' + rscript);
      try { dialog.showErrorBox('Rscript Not Found', 'Bundle R.framework under runtime/.\nSee log: ' + LOG_FILE); } catch {}
      return null;
    }
    const R_RES = path.dirname(path.dirname(rscript)); // .../R.framework/Resources
    const pandocDir = path.join(rp, 'runtime', 'pandoc.mac');
    return {
      rscript,
      env: {
        R_HOME: R_RES,
        // Rscript reads RHOME, not R_HOME; without it it execs the
        // compile-time /Library/Frameworks path and exits 255.
        RHOME: R_RES,
        DYLD_FALLBACK_LIBRARY_PATH: path.join(R_RES, 'lib'),
        RSTUDIO_PANDOC: pandocDir,
        PATH: [path.join(R_RES, 'bin'), pandocDir, process.env.PATH || ''].filter(Boolean).join(':'),
      },
    };
  }

  // linux
  const R_ROOT = path.join(rp, 'runtime', 'R.linux');
  const binDir = path.join(R_ROOT, 'bin');
  const rscript = path.join(binDir, 'Rscript');
  if (!fs.existsSync(rscript)) {
    log('[linux] Rscript not found at ' + rscript);
    try { dialog.showErrorBox('Rscript Not Found', 'Bundle R under runtime/R.linux/.\nSee log: ' + LOG_FILE); } catch {}
    return null;
  }
  const pandocDir = path.join(rp, 'runtime', 'pandoc.linux');
  return {
    rscript,
    env: {
      R_HOME: R_ROOT,
      LD_LIBRARY_PATH: [path.join(R_ROOT, 'lib'), process.env.LD_LIBRARY_PATH || ''].filter(Boolean).join(':'),
      RSTUDIO_PANDOC: pandocDir,
      PATH: [binDir, pandocDir, process.env.PATH || ''].filter(Boolean).join(':'),
    },
  };
}

// Return true if 'p' is a directory I can write to; otherwise false."
function isWritableDir(p) {
  try {
    fs.accessSync(p, fs.constants.W_OK);
    return fs.statSync(p).isDirectory();
  } catch { return false; }
}

// "If there's no process to kill, OR there is one but we already killed it, bail out."
function safeKill(proc) {
  if (!proc || proc.killed) return;
  try {
    if (process.platform === 'win32') {
      // SIGTERM doesn't reliably kill R on Windows — httpuv ignores it.
      // taskkill /T kills the entire process tree (Rscript + child R).
      spawn('taskkill', ['/pid', String(proc.pid), '/T', '/F'], { windowsHide: true });
    } else {
      // SIGTERM is the standard graceful shutdown on Linux/macOS.
      proc.kill('SIGTERM');
    }
  } catch (e) {
    log('[safeKill]', e && e.message ? e.message : String(e));
  }
}

async function waitForHttp(url, { timeoutMs = 120000, intervalMs = 500 } = {}) {
  const start = Date.now();
  let attempts = 0;
  while (Date.now() - start < timeoutMs) {
    attempts++;
    try {
      const ctrl = new AbortController();
      // First response from Shiny can take 10-30s while it renders 12 modules,
      // loads databases, and initializes reactive contexts.  The old 2s abort
      // killed every attempt before Shiny could finish, causing the timeout.
      const to = setTimeout(() => ctrl.abort(), 30000);
      const res = await fetch(url, { method: 'GET', signal: ctrl.signal });
      clearTimeout(to);
      // Any HTTP response proves the server is alive — even a 500 during
      // heavy startup.  Don't filter by status.
      log(`[waitForHttp] attempt ${attempts}: got HTTP ${res.status} — server is alive`);
      return true;
    } catch (err) {
      if (attempts <= 3 || attempts % 10 === 0) {
        log(`[waitForHttp] attempt ${attempts}: ${err.name}: ${err.message}`);
      }
    }
    await new Promise(r => setTimeout(r, intervalMs));
  }
  throw new Error(`Timeout waiting for ${url}`);
}

// "Try to open a TCP server on start. If it fails (port in use), recurse with start + 1. If it succeeds, grab the 
//      actual port number, close the server, and return that port."
function getFreePort(start = 7777, end = 7999) {
  return new Promise((resolve, reject) => {
    const server = net.createServer();
    server.unref();
    server.on('error', () => {
      if (start < end) resolve(getFreePort(start + 1, end));
      else reject(new Error('No free ports'));
    });
    server.listen(start, '127.0.0.1', () => {
      const port = server.address().port;
      server.close(() => resolve(port));
    });
  });
}

// update splash progress bar + taskbar progress
// "If a window exists, push the progress fraction to both the taskbar AND the in-window splash JS —
//  silently no-op on any failure."
function setSplashProgress(progress, statusText) {
  if (!global.win) return;
  try {
    // Taskbar / dock progress
    if (typeof progress === 'number' && progress >= 0 && progress <= 1) {
      global.win.setProgressBar(progress);
    } else {
      global.win.setProgressBar(-1); // clear
    }

    // In-window bar + text
    const pct = typeof progress === 'number' ? Math.round(Math.max(0, Math.min(1, progress)) * 100) : 0;
    const js = `
      if (window.updateSplash) {
        window.updateSplash(${pct}, ${statusText ? JSON.stringify(statusText) : 'null'});
      }
    `;
    global.win.webContents.executeJavaScript(js).catch(() => {});
  } catch {}
}

// Desktop-only keep-alive: nudge the server from the renderer every 30s to keep
// the socket warm. NOTE the premise here is unproven. Open-source Shiny has no
// idle timeout and never closes a socket for being quiet, so "greys out when the
// WebSocket sits idle" is an assumption, not a diagnosis; see the disconnect
// diagnostics above, which exist to establish what actually closes it. Harmless
// and cheap either way, so it stays until the log says otherwise. Injected by the shell,
// so the web deployment is never affected. Re-injected on every page load so it
// survives the splash -> app navigation and any reload. The guard prevents a
// duplicate timer within a single page; the no-op when Shiny is absent covers
// the splash page.
const HEARTBEAT_JS = `(function () {
  if (window.__idepHeartbeat) return;
  window.__idepHeartbeat = setInterval(function () {
    try {
      var send = window.Shiny && (Shiny.setInputValue || Shiny.onInputChange);
      if (send) send.call(Shiny, '.idepHeartbeat', Date.now(), { priority: 'event' });
    } catch (e) {}
  }, 30000);
})();`;

function showPlaceholder() {
  if (global.win) return;
  global.win = new BrowserWindow({
    width: 900,
    height: 500,
    show: true,
    resizable: true,
    webPreferences: {
      contextIsolation: true,
      nodeIntegration: false,
      // Keep renderer timers running when the window is minimized/hidden so the
      // heartbeat below keeps firing instead of being frozen by Chromium.
      backgroundThrottling: false,
      ...relayWebPreferences(),
    },
  });

  // Re-inject the keep-alive heartbeat and the disconnect probes after every
  // load (splash + app + reloads).
  global.win.webContents.on('did-finish-load', () => {
    global.win.webContents.executeJavaScript(HEARTBEAT_JS).catch(() => {});
    global.win.webContents.executeJavaScript(DIAG_JS).catch(() => {});
  });

  attachWindowDiagnostics(global.win);

  // IDEP_VERSION is the R package's version, which is what people mean by
  // "iDEP" and what the web app shows -- desktop and iDEP versions are kept
  // in lockstep, so the splash only shows this one number.
  const splashPath = path.join(__dirname, 'splash.html');
  const idepVersion = getAppPackage().version;
  const html = fs.readFileSync(splashPath, 'utf8')
    .replace('{{LOG_FILE}}', LOG_FILE.replace(/\\/g, '/'))
    .replace('{{IDEP_VERSION}}', idepVersion || 'unknown');

  global.win.loadURL('data:text/html;charset=utf-8,' + encodeURIComponent(html));
}

// ---------- application menu ----------
// Sign Out: clear BOTH the cached entitlement and the Google refresh token,
// then relaunch. Clearing the refresh token is what actually forces a fresh
// login — otherwise the next launch would silently refresh straight back into
// the same account. With select_account, the user can then pick a different one.
async function signOutFlow() {
  const win = global.win;
  const opts = {
    type: 'question',
    buttons: ['Sign Out', 'Cancel'],
    defaultId: 0,
    cancelId: 1,
    title: 'Sign Out',
    message: 'Sign out of iDEP?',
    detail: 'iDEP will close and restart. You will need to sign in again.',
  };
  const { response } = win
    ? await dialog.showMessageBox(win, opts)
    : await dialog.showMessageBox(opts);
  if (response !== 0) return;

  log('[auth] Sign out requested — clearing cached credentials');
  let cleared = false;
  try {
    cleared = clearCredentials();
  } catch (e) {
    log('[auth] clearCredentials threw', e && e.message);
  }

  if (!cleared) {
    // A credential file could not be removed (locked / permission). Do NOT
    // relaunch — that would silently sign the user back into the same account
    // while looking like sign-out succeeded. Tell them instead.
    log('[auth] Sign out FAILED — credential files could not be removed');
    const failOpts = {
      type: 'error',
      buttons: ['OK'],
      title: 'Sign Out Failed',
      message: 'iDEP could not sign you out.',
      detail: 'A credential file could not be removed (it may be in use). ' +
        'Please fully quit iDEP and retry. If the issue persists, contact us ' +
        'at info@orditus.com.\n\nLog: ' + LOG_FILE,
    };
    if (win) await dialog.showMessageBox(win, failOpts);
    else await dialog.showMessageBox(failOpts);
    return;
  }

  app.isQuitting = true;
  app.relaunch(); //Schedule relaunch
  app.quit();
}

// A small frameless "Sending you to Stripe…" window, shown during the network
// round-trips in manageSubscriptionFlow (token already in hand) so the wait
// before the browser opens isn't dead air. Dark/green styling matches splash.html.
function showStripeSpinner() {
  const html = `<!doctype html><html><head><meta charset="utf-8"><style>
    html,body{margin:0;height:100%;}
    body{display:flex;flex-direction:column;align-items:center;justify-content:center;gap:18px;
      background:#0f172a;color:#f8fafc;-webkit-user-select:none;user-select:none;
      font-family:-apple-system,BlinkMacSystemFont,"Segoe UI",system-ui,Roboto,"Helvetica Neue",Arial,sans-serif;}
    .ring{width:38px;height:38px;border-radius:50%;border:4px solid rgba(148,163,184,0.25);
      border-top-color:#22c55e;animation:spin .8s linear infinite;}
    @keyframes spin{to{transform:rotate(360deg);}}
    .msg{font-size:15px;color:#cbd5e1;letter-spacing:.2px;}
  </style></head><body><div class="ring"></div><div class="msg">Sending you to Stripe…</div></body></html>`;
  const win = new BrowserWindow({
    width: 300, height: 170,
    resizable: false, minimizable: false, maximizable: false, fullscreenable: false,
    frame: false, center: true, alwaysOnTop: true, show: false,
    parent: global.win || undefined,
    backgroundColor: '#0f172a',
    webPreferences: { contextIsolation: true, nodeIntegration: false },
  });
  win.removeMenu();
  win.loadURL('data:text/html;charset=utf-8,' + encodeURIComponent(html));
  // show: false until loaded avoids a white flash before the dark page paints.
  win.once('ready-to-show', () => { if (!win.isDestroyed()) win.show(); });
  return win;
}

// ---------- Manage subscription (Account menu) ----------
// "Right door" routing: a subscriber (tier 'pro' — trialing or active) goes to
// the Customer Portal to manage/cancel; a free user goes to Checkout to start
// paying. A trialing user therefore NEVER hits Checkout (which would create a
// second subscription).
//
// Auth: re-mint a Google id-token for the CURRENT account — silently from the
// stored refresh token, or, if that's gone/revoked, via an interactive login
// pinned to this account (no account chooser). Switching accounts mid-session
// is not allowed; the only way to switch is Sign Out → Sign In. The routing
// tier is re-fetched from the fresh token so it can't act on a stale session.
let manageInFlight = false; // one Manage Subscription flow at a time (no double-click)

async function manageSubscriptionFlow() {
  const identity = global.identity;
  if (!identity) return;       // not signed in yet
  if (manageInFlight) return;  // ignore re-entrant clicks
  manageInFlight = true;

  let spinner = null;
  const closeSpinner = () => {
    if (spinner && !spinner.isDestroyed()) spinner.close();
    spinner = null;
  };

  try {
    // Fresh id-token for the current account (silent, else pinned popup). No
    // spinner yet — this step may open an interactive Google login, and a
    // "Sending you to Stripe…" message over that would be wrong.
    const tok = await getActionIdToken(identity.email);
    if (!tok.ok) {
      if (tok.reason === 'account_mismatch') {
        dialog.showErrorBox(
          'Wrong Account',
          `You signed in as ${tok.email || 'a different account'}, but iDEP is ` +
          `signed in as ${identity.email}.\n\nTo switch accounts, use ` +
          `Account → Sign Out, then sign in again.`,
        );
      } else if (tok.reason === 'network_error') {
        dialog.showErrorBox(
          'Connection Problem',
          'Could not reach the sign-in server. Check your internet connection ' +
          'and try again.',
        );
      } else {
        dialog.showErrorBox(
          'Sign-in Incomplete',
          'Sign-in did not complete. Please try again.',
        );
      }
      return;
    }
    const idToken = tok.idToken;

    // Token's in hand and no interaction is left — only network round-trips
    // remain until the browser opens. Show the spinner so the wait isn't dead air.
    spinner = showStripeSpinner();

    // Route on the LIVE tier for this account, not the (possibly stale) session
    // tier — e.g. a user who subscribed earlier this session must reach the
    // Portal, not Checkout. On a lookup failure, fall back to the session tier.
    let tier = identity.tier;
    const tierRes = await fetchCurrentTier(idToken);
    if (tierRes.revoked) {
      // Access deliberately revoked — don't route to Portal/Checkout at all.
      closeSpinner();
      await showAccessRevokedDialog({ message: tierRes.message });
      return;
    }
    if (tierRes.identity) {
      tier = tierRes.identity.tier;
      global.identity = tierRes.identity; // keep the menu's identity current
    } else if (tierRes.proRequired) {
      tier = 'free';                       // authenticated but not entitled → pay
    } // else: lookup failed — keep the session tier as a best-effort fallback

    if (tier === 'pro') {
      // Subscriber → Customer Portal (manage payment method / cancel / invoices).
      try {
        const portalUrl = await startPortalSession(idToken);
        closeSpinner();                    // dismiss before the browser takes over
        await shell.openExternal(portalUrl);
      } catch (e) {
        closeSpinner();                    // dismiss before the error dialog
        log('[portal error]', e && e.message ? e.message : String(e));
        try {
          dialog.showErrorBox(
            'Manage Subscription Error',
            `Could not open the billing portal: ${e && e.message ? e.message : String(e)}`,
          );
        } catch {}
      }
    } else {
      // Free → Checkout to start paying. openProCheckout dismisses the spinner
      // right before it opens the browser / shows its dialog.
      await openProCheckout(idToken, closeSpinner);
    }
  } finally {
    closeSpinner();   // safety net — covers any early return or throw
    manageInFlight = false;
  }
}

function buildAppMenu() {
  const template = [
    { label: 'File', submenu: [{ role: 'quit' }] },
    {
      label: 'Edit',
      submenu: [
        { role: 'undo' }, { role: 'redo' }, { type: 'separator' },
        { role: 'cut' }, { role: 'copy' }, { role: 'paste' }, { role: 'selectAll' },
      ],
    },
    {
      label: 'View',
      submenu: [
        { role: 'reload' }, { role: 'forceReload' }, { role: 'toggleDevTools' },
        { type: 'separator' },
        { role: 'resetZoom' }, { role: 'zoomIn' }, { role: 'zoomOut' },
        { type: 'separator' }, { role: 'togglefullscreen' },
      ],
    },
  ];

  // Auth always runs, so there is always an account to sign out of.
  template.push({
    label: 'Account',
    submenu: [
      { label: 'Manage Subscription', click: () => manageSubscriptionFlow() },
      { type: 'separator' },
      { label: 'Sign Out', click: () => signOutFlow() },
    ],
  });

  return Menu.buildFromTemplate(template);
}

// Releases page for the "Update" action — the human-facing page where users
// download the latest build. Override via RELEASES_PAGE in electron/.env
// (loaded by auth-integration.js on require); falls back to GitHub releases.
const RELEASES_PAGE = process.env.RELEASES_PAGE ||
  'https://github.com/orditus-llc/idep-desktop/releases/latest';

// Open Stripe Checkout for Premium in the system browser, then tell the user
// to finish there. Shared by the trial-ended and update-required dialogs.
// Note: the paid tier is called "Premium" to customers (it's the Stripe
// Product name); the wire vocabulary stays `pro` / `pro_required`.
async function openProCheckout(idToken, beforeOpen) {
  try {
    const checkoutUrl = await startProCheckout(idToken);
    if (beforeOpen) beforeOpen(); // e.g. dismiss the "Sending you to Stripe…" spinner
    await shell.openExternal(checkoutUrl);
    await dialog.showMessageBox({
      type: 'info',
      buttons: ['OK'],
      title: 'Finish in your browser',
      message: 'Complete your purchase in the browser window that opened.',
      detail: 'Once payment is approved, reopen iDEP — you will have Premium access.',
    });
  } catch (e) {
    if (beforeOpen) beforeOpen(); // dismiss the spinner before the error dialog too
    log('[checkout error]', e && e.message ? e.message : String(e));
    try {
      dialog.showErrorBox(
        'Upgrade Error',
        `Could not start checkout: ${e && e.message ? e.message : String(e)}`,
      );
    } catch {}
  }
}

// ---------- Premium upgrade dialog ----------
// Shown when /entitlement denies a free user with reason 'pro_required' — the
// trial is over. Offers to open Stripe Checkout in the system browser.
async function showProUpgradeDialog(result) {
  const { response } = await dialog.showMessageBox({
    type: 'info',
    buttons: ['Upgrade to Premium', 'Quit'],
    defaultId: 0,
    cancelId: 1,
    title: 'iDEP Trial Ended',
    message: 'Your iDEP free trial has ended.',
    detail: (result && result.message) ||
      'Upgrade to iDEP Premium to keep using the desktop app.',
  });
  if (response !== 0) return; // "Quit" chosen — nothing more to do.
  await openProCheckout(result.idToken); // "Upgrade to Premium" chosen.
}

// ---------- Update required dialog ----------
// Shown when /entitlement denies a FREE user with reason 'update_required' —
// their build is older than the free tier's minimum version. They can update
// the app, or upgrade to Premium (never version-gated) to keep running their
// current version. The app quits afterward either way (the auth gate failed).
async function showUpdateRequiredDialog(result) {
  const { response } = await dialog.showMessageBox({
    type: 'info',
    buttons: ['Update', 'Upgrade to Premium', 'Quit'],
    defaultId: 0,
    cancelId: 2,
    title: 'Update Required',
    message: 'A newer version of iDEP is required on the free tier.',
    detail: (result && result.message) ||
      'Update to the latest release, or upgrade to Premium to keep using your ' +
      'current version.',
  });

  if (response === 0) {
    await shell.openExternal(RELEASES_PAGE); // "Update" → download latest.
  } else if (response === 1) {
    await openProCheckout(result.idToken);   // "Upgrade to Premium" → keep version.
  }
  // response === 2 ("Quit"): nothing.
}

// ---------- Access revoked dialog ----------
// Shown when /entitlement denies a user with reason 'access_revoked' — their
// access was deliberately revoked (admin action), not a transient error, so
// they get a tailored message pointing at support rather than a raw error box.
async function showAccessRevokedDialog(result) {
  await dialog.showMessageBox({
    type: 'warning',
    buttons: ['OK'],
    title: 'Access Revoked',
    message: 'Your iDEP access has been revoked.',
    detail: (result && result.message) ||
      'Contact us at info@orditus.com if you believe this is in error.',
  });
}

// Load the Shiny URL with retries. loadURL()'s promise can reject with
// ERR_ABORTED/ERR_FAILED even when the page actually loads — Shiny replaces the
// initial navigation with its own, which aborts the first load. A genuinely
// not-quite-ready server can also need a second attempt. So: retry a few times,
// and treat "the page finished loading" as success regardless of whether the
// promise rejected. Only the caller's catch (→ Load Error dialog) fires if every
// attempt fails AND nothing ever finished loading.
async function loadAppURL(win, url, { attempts = 3, delayMs = 750 } = {}) {
  const wc = win.webContents;
  let finished = false;      // a navigation finished loading this attempt
  let mainFrameFail = null;  // last HARD main-frame failure (not a benign abort)
  const onFinish = () => { finished = true; };
  // -3 = ERR_ABORTED: a superseded/replaced navigation (Shiny does this on its
  // first paint) — benign. Any other main-frame error is a real failure,
  // INCLUDING a dead server whose Chromium error page still fires did-finish-load.
  const onFail = (_e, errorCode, _desc, _failedURL, isMainFrame) => {
    if (isMainFrame && errorCode !== -3) mainFrameFail = errorCode;
  };
  wc.on('did-finish-load', onFinish);
  wc.on('did-fail-load', onFail);
  try {
    for (let i = 1; i <= attempts; i++) {
      finished = false;
      mainFrameFail = null;
      try {
        await win.loadURL(url);
        return; // clean load
      } catch (e) {
        // Give any superseding navigation a moment to finish before judging.
        await new Promise((r) => setTimeout(r, delayMs));
        // Success only if the page actually finished AND no hard main-frame
        // failure is outstanding — so a benign aborted-then-loaded navigation
        // passes, but a genuinely dead server still surfaces the dialog.
        if (finished && mainFrameFail === null) return;
        log(`[loadURL] attempt ${i}/${attempts} failed: ${e && e.message ? e.message : String(e)}`);
        if (i === attempts) throw e;
      }
    }
  } finally {
    wc.removeListener('did-finish-load', onFinish);
    wc.removeListener('did-fail-load', onFail);
  }
}

// ---------- bootstrap ----------
async function createWindow() {
  const host = '127.0.0.1';
  const port = await getFreePort();
  let shinyPortFromLog = null; // track port reported by Shiny

  const RESOURCES_DIR = process.resourcesPath;
  const APP_DIR = app.isPackaged
    ? path.join(RESOURCES_DIR, 'app')
    : path.join(__dirname, 'app');

  // show splash early
  showPlaceholder();

  // --- Auth gate ---
  // Always run the OAuth + entitlement check before spawning R — there is no
  // dev bypass. On failure, show a dialog and quit without launching R.
  let identity = null;
  let hmacSecret = null;
  {
    const result = await ensureEntitlement((pct, text) => setSplashProgress(pct, text));
    if (result.ok) {
      identity = result.identity;
      global.identity = identity; // expose tier/email to the Account-menu actions
      hmacSecret = getOrCreateHmacSecret();
      log('[auth]', `Signed in as ${identity.email} (tier=${identity.tier}, fromCache=${result.fromCache})`);
      // Running on a cached entitlement in grace for several days: the splash
      // text is replaced too quickly to read, so say it in a dialog too.
      if (result.graceWarning) {
        log('[auth]', `Grace warning: ${result.graceWarning.message}`);
        try {
          await dialog.showMessageBox({
            type: result.graceWarning.urgent ? 'warning' : 'info',
            buttons: ['OK'],
            title: "Can't Reach iDEP Servers",
            message: result.graceWarning.message,
          });
        } catch {}
      }
    } else {
      // Known failure: route business outcomes to their own dialog, real
      // errors to the generic box. The default branch surfaces any reason
      // added upstream that we haven't handled here yet.
      switch (result.reason) {
        case 'pro_required':
          log('[auth]', 'Entitlement denied (pro_required) — showing upgrade dialog');
          await showProUpgradeDialog(result);
          break;
        case 'update_required':
          log('[auth]', 'Entitlement denied (update_required) — showing update dialog');
          await showUpdateRequiredDialog(result);
          break;
        case 'access_revoked':
          log('[auth]', 'Entitlement denied (access_revoked) — showing revoked dialog');
          await showAccessRevokedDialog(result);
          break;
        case 'auth_failed':
        case 'network_error':
        case 'server_error':
          log('[auth error]', `Sign-in failed (${result.reason}): ${result.message}` +
            (result.detail ? ` [${result.detail}]` : ''));
          try { dialog.showErrorBox('Sign-in Failed', result.message || 'Sign-in failed.'); } catch {}
          break;
        default:
          log('[auth error]', `Unknown failure reason: ${result.reason}`);
          try { dialog.showErrorBox('Sign-in Failed', `Unknown failure: ${result.reason}`); } catch {}
      }
      app.quit(); return;
    }
  }

  setSplashProgress(0.1, 'Preparing data directory…');

  // demo data directory under app
  const DEMO_DIR = path.join(APP_DIR, DATA_VERSION);
  let demoDirExists = false;
  try {
    demoDirExists = fs.existsSync(DEMO_DIR) && fs.readdirSync(DEMO_DIR).length > 0;
  } catch {}
  log('[demo data]', 'DEMO_DIR =', DEMO_DIR, 'exists =', demoDirExists);

  // data dir
  // "if the directory the user launched from is real, isn't root, and is writable, drop the idep/ data folder right next to them;
  //    otherwise fall back to the OS's user-data location."
  //
  // Deliberately ignores IDEP_DATA_DIR / IDEP_DATABASE here, unlike the R
  // webapp side. On desktop a stray copy of either env var left over from
  // unrelated local R/iDEP dev work can silently redirect a fresh install at
  // a random pre-existing folder with stale data and no download prompt --
  // see the "renamed orgInfo.db" bug report. Desktop always computes its own
  // location; IDEP_DATA_DIR/IDEP_DATABASE are still set (further below) FOR
  // the spawned R process, just never read back FROM the host environment.
  const LAUNCH_DIR = process.cwd();
  let DATA_PARENT;
  if (LAUNCH_DIR && LAUNCH_DIR !== '/' && isWritableDir(LAUNCH_DIR)) DATA_PARENT = path.join(LAUNCH_DIR, 'idep');
  else DATA_PARENT = path.join(app.getPath('userData'), 'idep');
  try {
    fs.mkdirSync(DATA_PARENT, { recursive: true });
  } catch (e) {
    const msg = `Could not create data directory at ${DATA_PARENT}\n${e.message}\nLog: ${LOG_FILE}`;
    log('[FATAL]', msg);
    try { dialog.showErrorBox('Data Directory Error', msg); } catch {}
    app.quit(); return;
  }

  // sanity — the dev package (idepGolemDev) loads directly, so app.R isn't needed
  if (!USE_DEV_PACKAGE) {
    const appR = path.join(APP_DIR, 'app.R');
    if (!fs.existsSync(appR)) {
      const msg = `Missing app/app.R.\nLooked at: ${appR}\nLog: ${LOG_FILE}`;
      log('[FATAL]', msg);
      try { dialog.showErrorBox('Missing app.R', msg); } catch {}
      app.quit(); return;
    }
  }

  // runtime
  const runtime = getRuntime();
  if (!runtime) { app.quit(); return; }
  const { rscript, env } = runtime;
  setSplashProgress(0.25, 'R runtime located…');

  // bootstrap.R is shipped as a static file — no runtime generation needed.
  // All config is passed via environment variables in the spawn call below.
  const bootstrapPath = path.join(__dirname, 'bootstrap.R');
  if (!fs.existsSync(bootstrapPath)) {
    const msg = `Missing bootstrap.R at ${bootstrapPath}\nLog: ${LOG_FILE}`;
    log('[FATAL]', msg);
    try { dialog.showErrorBox('Missing bootstrap.R', msg); } catch {}
    app.quit(); return;
  }

  log(`=== Launch ${new Date().toISOString()} ===`);
  log(`resourcesPath = ${RESOURCES_DIR}`);
  log(`APP_DIR       = ${APP_DIR}`);
  log(`DATA_PARENT   = ${DATA_PARENT}`);
  log(`Rscript       = ${rscript}`);
  log(`bootstrap.R   = ${bootstrapPath}`);

  setSplashProgress(0.35, 'Starting R bootstrap…');

  // Remove stale port file from previous launch so we don't read an old port
  const stalePortFile = path.join(DATA_PARENT, 'idep_port.txt');
  try { fs.unlinkSync(stalePortFile); } catch (_) {}

  // spawn R
  try {
    childProc = spawn(rscript, ['--vanilla', bootstrapPath], {
      cwd: DATA_PARENT,
      env: {
        ...process.env,
        ...env,
        IDEP_DATA_DIR: DATA_PARENT,   // canonical data-directory variable
        IDEP_DATABASE: DATA_PARENT,   // legacy alias: run_app.R / RMD workflows still read it
        IDEP_APP_DIR: APP_DIR,
        IDEP_HOST: host,
        IDEP_PORT: String(port),
        IDEP_DEMO_DIR: DEMO_DIR, // pass demo dir hint to R
        IDEP_DATA_VER: DATA_VERSION, // single source of truth; see DATA_VERSION
        IDEP_APP_PKG: getAppPackage().name, // renamed every release; see getAppPackage
        R_LIBS_USER: path.join(path.dirname(rscript), '..', 'library'),
        // Cleared, not inherited: a host R install's R_LIBS would otherwise
        // splice unrelated packages into .libPaths() via the ...process.env
        // spread above -- same failure class as the DATA_PARENT bug.
        R_LIBS: '',
        // Phase 2d: Shiny verifies the per-session JWT signed with this secret.
        // Empty string when auth is disabled so R-side can detect that state.
        SHINY_HMAC_SECRET: hmacSecret || '',
      },
      windowsHide: true,
    });
  } catch (e) {
    const msg = `Failed to spawn Rscript: ${e && e.stack ? e.stack : String(e)}\nLog: ${LOG_FILE}`;
    log('[spawn error]', msg);
    try { dialog.showErrorBox('R Launch Error', msg); } catch {}
    app.quit(); return;
  }

  setSplashProgress(0.5, 'Starting embedded R session…');

  childProc.stdout.on('data', d => log('[R stdout]', String(d).trim()));

  childProc.stderr.on('data', d => {
    const text = String(d);
    log('[R stderr]', text.trim());

    const m = text.match(/Listening on http:\/\/[^:]+:(\d+)/);
    if (m) {
      shinyPortFromLog = Number(m[1]);
      log(`[port detect] Shiny reports listening on port ${shinyPortFromLog}`);
    }
  });

  childProc.on('close', (code, sig) => {
    log('[R exit]', `code=${code||0}`, sig ? `sig=${sig}` : '');
    if (!app.isQuitting) {
      const html = `
        <html><body style="font-family:sans-serif;padding:16px">
          <h2>Server terminated</h2>
          <p>R exited with code: <b>${code ?? 0}</b> ${sig ? `(signal: ${sig})` : ''}</p>
          <p>See log:</p>
          <pre style="white-space:pre-wrap">${LOG_FILE.replace(/\\/g,'/')}</pre>
        </body></html>`;
      if (!global.win) {
        global.win = new BrowserWindow({
          width: 1200, height: 800, show: true,
          webPreferences: { contextIsolation: true, nodeIntegration: false }
        });
      }
      global.win.loadURL('data:text/html;charset=utf-8,' + encodeURIComponent(html));
    }
  });

  // Wait for Shiny's stderr "Listening on" message — the only reliable
  // signal that Shiny has actually bound a port and is ready for HTTP.
  // The port file (idep_port.txt) is written *before* runApp() with the
  // requested port, which may differ from the actual port Shiny uses.
  setSplashProgress(0.6, 'Waiting for Shiny to start…');
  const listenDeadline = Date.now() + 600000; // 10 min (covers first-launch downloads)

  while (shinyPortFromLog === null && Date.now() < listenDeadline) {
    if (childProc.exitCode !== null) {
      log('[port detect] R exited before Shiny started (code ' + childProc.exitCode + ')');
      return;
    }
    await new Promise(r => setTimeout(r, 500));
  }

  let targetPort;
  if (shinyPortFromLog !== null) {
    targetPort = shinyPortFromLog;
  } else {
    // Fallback: try the port file, then the originally requested port
    const portFile = path.join(DATA_PARENT, 'idep_port.txt');
    try {
      const val = fs.readFileSync(portFile, 'utf8').trim();
      if (/^\d+$/.test(val)) targetPort = Number(val);
    } catch {}
    if (!targetPort) targetPort = port;
    log('[port fallback] Shiny never reported listening; trying port ' + targetPort);
  }

  const finalURL = `http://${host}:${targetPort}`;
  log(`Final targetURL = ${finalURL}`);
  setSplashProgress(0.7, 'Connecting to Shiny server…');

  // Phase 2d: inject HMAC-signed JWT on every request to the Shiny URL.
  // Done before loadURL so the very first request (HTML fetch) is authenticated.
  if (hmacSecret && identity) {
    setupShinyRequestAuth({ host, port: targetPort, hmacSecret, identity, log });
  }
  setRelayTarget({ host, port: targetPort, hmacSecret, identity });

  try {
    await waitForHttp(finalURL, { timeoutMs: 120000, intervalMs: 1000 });
  } catch (err) {
    log('[waitForHttp] Timeout/Error:', err && (err.stack || String(err)));
    try { dialog.showErrorBox('Startup Timeout', `Shiny reported listening on port ${targetPort} but did not respond to HTTP within 120s.\nSee log: ${LOG_FILE}`); } catch {}
    safeKill(childProc);
    return;
  }

  setSplashProgress(0.9, 'Loading user interface…');

  // Show app
  try {
    if (!global.win) {
      global.win = new BrowserWindow({
        width: 1200, height: 800,
        webPreferences: { contextIsolation: true, nodeIntegration: false, ...relayWebPreferences() }
      });
    }
    await loadAppURL(global.win, finalURL);
    setSplashProgress(-1, ''); // clear taskbar progress
    // 5s delay keeps the GitHub fetch out of Shiny startup contention.
    setTimeout(() => {
      checkForUpdates(global.win).catch(e => log('[update check]', e && e.message ? e.message : String(e)));
    }, 5000);
  } catch (e) {
    const msg = `Failed to load ${finalURL}: ${e && e.stack ? e.stack : String(e)}`;
    log('[loadURL error]', msg);
    try { dialog.showErrorBox('Load Error', msg + `\n\nLog: ${LOG_FILE}`); } catch {}
  }

}

app.whenReady().then(() => {
  diag('[main] startup', 'app=' + app.getVersion(),
       'electron=' + process.versions.electron,
       'chrome=' + process.versions.chrome,
       'platform=' + process.platform + '/' + process.arch,
       'log=' + LOG_FILE);
  attachPowerDiagnostics();
  startMainStallWatch();
  Menu.setApplicationMenu(buildAppMenu());
  return createWindow();
});

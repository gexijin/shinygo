// Main-process side of the Shiny socket relay. See docs/DESKTOP_SLEEP_RELAY.md.

const path = require('path');
const { app, ipcMain, MessageChannelMain, utilityProcess } = require('electron');
const { mintSessionJWT } = require('./hmac');

let diag = () => {};
let log = () => {};
function initShinyRelay(opts) {
  if (opts && typeof opts.diag === 'function') diag = opts.diag;
  if (opts && typeof opts.log === 'function') log = opts.log;
}

const RELAY_ENABLED = process.env.IDEP_SOCKET_RELAY !== '0';
const RELAY_PRELOAD = path.join(__dirname, 'preload', 'shiny-relay-preload.js');

let relayProc = null;
let relayTarget = null; // { host, port, hmacSecret, identity }
const relayConns = new Map(); // connection id -> { ownerId, openedAt }
const relayNavStart = new Map(); // webContents id -> latest main-frame navigation start
const relayWatched = new Set();

function relayWebPreferences() {
  return RELAY_ENABLED ? { preload: RELAY_PRELOAD } : {};
}

function startShinyRelay() {
  if (relayProc) return relayProc;
  const proc = utilityProcess.fork(path.join(__dirname, 'shiny-relay.js'), [], {
    serviceName: 'ShinyGO Shiny relay',
    stdio: 'pipe',
  });
  relayProc = proc;
  proc.on('message', (m) => {
    if (!m || typeof m !== 'object') return;
    if (m.type === 'diag') diag('[relay]', m.msg);
    else if (m.type === 'closed') relayConns.delete(m.id);
  });
  if (proc.stdout) proc.stdout.on('data', (d) => log('[relay stdout]', String(d).trim()));
  if (proc.stderr) proc.stderr.on('data', (d) => log('[relay stderr]', String(d).trim()));
  proc.on('exit', (code) => {
    diag('[relay] process exited code=' + code + ' quitting=' + !!app.isQuitting);
    if (relayProc === proc) relayProc = null;
    relayConns.clear();
  });
  return proc;
}

function stopShinyRelay(why) {
  const proc = relayProc;
  if (!proc) return;
  relayProc = null;
  try { proc.postMessage({ type: 'close-all', why }); } catch {}
  setTimeout(() => { try { proc.kill(); } catch {} }, 300);
}

function relayCloseIds(ids, why) {
  if (!ids.length) return;
  for (const id of ids) relayConns.delete(id);
  if (relayProc) {
    try { relayProc.postMessage({ type: 'close-ids', ids, why }); } catch {}
  }
}

function relayCloseOwner(ownerId, why, before) {
  const ids = [];
  for (const [id, c] of relayConns) {
    if (c.ownerId === ownerId && (before === undefined || c.openedAt < before)) ids.push(id);
  }
  if (ids.length) diag('[relay] closing', ids.length, 'connection(s) of window', ownerId, '-', why);
  relayCloseIds(ids, why);
}

// Close on did-navigate (commit), not on start: a download starts a navigation
// that never replaces the page.
function watchRelayOwner(wc) {
  if (relayWatched.has(wc.id)) return;
  relayWatched.add(wc.id);
  const ownerId = wc.id;
  wc.on('did-start-navigation', (...a) => {
    const d = (a[0] && typeof a[0] === 'object' && 'isMainFrame' in a[0]) ? a[0] : null;
    const isMainFrame = d ? d.isMainFrame : a[3];
    const isSameDocument = d ? d.isSameDocument : a[2];
    if (isMainFrame && !isSameDocument) relayNavStart.set(ownerId, Date.now());
  });
  wc.on('did-navigate', () => {
    const started = relayNavStart.get(ownerId);
    relayCloseOwner(ownerId, 'page replaced', started === undefined ? Date.now() : started);
  });
  wc.on('render-process-gone', () => relayCloseOwner(ownerId, 'renderer gone'));
  wc.once('destroyed', () => {
    relayCloseOwner(ownerId, 'window destroyed');
    relayWatched.delete(ownerId);
    relayNavStart.delete(ownerId);
  });
}

ipcMain.on('idep-relay:open', async (event, req) => {
  const wc = event.sender;
  const id = req && typeof req.id === 'string' ? req.id : '';
  const refuse = (reason) => {
    diag('[relay] refused', reason);
    try { wc.send('idep-relay:refused', { id, reason }); } catch {}
  };
  if (!RELAY_ENABLED) return refuse('relay disabled');
  if (!relayTarget) return refuse('Shiny not ready');
  if (!/^[A-Za-z0-9]{1,64}$/.test(id)) return refuse('bad id');

  let senderUrl;
  try { senderUrl = new URL(event.senderFrame ? event.senderFrame.url : wc.getURL()); } catch { return refuse('bad sender'); }
  if (senderUrl.protocol !== 'http:' ||
      senderUrl.hostname !== relayTarget.host ||
      Number(senderUrl.port) !== relayTarget.port) {
    return refuse('sender is not the iDEP page');
  }

  let p = typeof req.path === 'string' ? req.path : '/';
  if (!/^\/[A-Za-z0-9._~\/-]*$/.test(p)) p = '/';
  if (!p.endsWith('/')) p += '/';
  const url = `ws://${relayTarget.host}:${relayTarget.port}${p}websocket/`;

  // Node's socket doesn't get Chromium's injected Authorization header.
  let authorization = '';
  if (relayTarget.hmacSecret && relayTarget.identity) {
    try {
      authorization = 'Bearer ' + await mintSessionJWT(relayTarget.hmacSecret, relayTarget.identity);
    } catch (e) {
      return refuse('could not sign session: ' + (e && e.message));
    }
  }
  if (wc.isDestroyed()) return;

  const proc = startShinyRelay();
  const connId = `${wc.id}:${id}`;
  watchRelayOwner(wc);
  relayConns.set(connId, { ownerId: wc.id, openedAt: Date.now() });

  const { port1, port2 } = new MessageChannelMain();
  proc.postMessage({ type: 'open', id: connId, ownerId: wc.id, url, authorization }, [port2]);
  wc.postMessage('idep-relay:port', { id }, [port1]);
});

function setRelayTarget(target) {
  relayTarget = target;
  diag('[relay]', RELAY_ENABLED ? 'enabled' : 'DISABLED (IDEP_SOCKET_RELAY=0)', 'target port', target && target.port);
}

function relayStats() {
  return { conns: relayConns.size, alive: !!relayProc };
}

module.exports = {
  RELAY_ENABLED,
  initShinyRelay,
  relayWebPreferences,
  setRelayTarget,
  stopShinyRelay,
  relayStats,
};

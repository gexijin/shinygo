// Holds the real WebSocket to R so computer sleep can't cut it. See docs/DESKTOP_SLEEP_RELAY.md.
const WebSocket = require('ws');

const conns = new Map(); // id -> { ws, port, ownerId }

function report(msg) {
  try { process.parentPort.postMessage({ type: 'diag', msg }); } catch {}
}

function closeConn(id, why) {
  const c = conns.get(id);
  if (!c) return;
  conns.delete(id);
  try {
    if (c.ws.readyState === WebSocket.OPEN || c.ws.readyState === WebSocket.CONNECTING) {
      c.ws.close(1000, 'relay closed');
    }
  } catch {}
  // If R doesn't finish the close handshake, drop the connection anyway.
  setTimeout(() => { try { c.ws.terminate(); } catch {} }, 2000).unref();
  try { c.port.close(); } catch {}
  try { process.parentPort.postMessage({ type: 'closed', id }); } catch {}
  report(`close id=${id} owner=${c.ownerId} why=${why} open=${conns.size}`);
}

function openConn({ id, ownerId, url, authorization }, port) {
  const headers = authorization ? { Authorization: authorization } : {};
  let ws;
  try {
    ws = new WebSocket(url, { headers, perMessageDeflate: false });
  } catch (e) {
    report(`open failed id=${id}: ${e && e.message}`);
    try { port.postMessage({ t: 'close', code: 1006, reason: 'relay could not connect' }); } catch {}
    try { port.close(); } catch {}
    return;
  }
  conns.set(id, { ws, port, ownerId });
  report(`open id=${id} owner=${ownerId} open=${conns.size}`);

  ws.on('open', () => {
    try { port.postMessage({ t: 'open' }); } catch {}
  });

  ws.on('message', (data, isBinary) => {
    const buf = Buffer.isBuffer(data) ? data : Buffer.from(data);
    const payload = isBinary
      ? buf.buffer.slice(buf.byteOffset, buf.byteOffset + buf.byteLength)
      : buf.toString('utf8');
    try { port.postMessage({ t: 'msg', data: payload }); } catch {}
  });

  ws.on('close', (code, reasonBuf) => {
    if (!conns.has(id)) return;
    const reason = reasonBuf ? reasonBuf.toString('utf8') : '';
    try { port.postMessage({ t: 'close', code: code || 1006, reason }); } catch {}
    report(`R side closed id=${id} code=${code} reason=${reason || '(none)'}`);
    closeConn(id, 'R side closed');
  });

  ws.on('error', (err) => report(`ws error id=${id}: ${err && err.message}`));

  port.on('message', (e) => {
    const m = e.data || {};
    if (m.t === 'msg' && ws.readyState === WebSocket.OPEN) ws.send(m.data);
    else if (m.t === 'close') closeConn(id, 'page closed socket');
  });
  port.on('close', () => closeConn(id, 'page port disconnected'));
  port.start();
}

process.parentPort.on('message', (e) => {
  const m = e.data || {};
  if (m.type === 'open' && e.ports && e.ports[0]) {
    openConn(m, e.ports[0]);
  } else if (m.type === 'close-ids' && Array.isArray(m.ids)) {
    for (const id of m.ids) closeConn(id, m.why || 'closed by main');
  } else if (m.type === 'close-all') {
    for (const id of [...conns.keys()]) closeConn(id, m.why || 'close-all');
  }
});

report('relay process started pid=' + process.pid);

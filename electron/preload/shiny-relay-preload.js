// Gives Shiny a stand-in WebSocket backed by the relay. See docs/DESKTOP_SLEEP_RELAY.md.
const { contextBridge, ipcRenderer } = require('electron');

const isShinyPage =
  location.protocol === 'http:' &&
  (location.hostname === '127.0.0.1' || location.hostname === 'localhost');

if (isShinyPage) {
  contextBridge.exposeInMainWorld('__idepRelay', {
    open: (id, path) => {
      if (typeof id !== 'string' || id.length > 64) return;
      if (typeof path !== 'string' || path.length > 512) return;
      ipcRenderer.send('idep-relay:open', { id, path });
    },
  });

  // Ports can't cross the context bridge; window.postMessage can carry them.
  ipcRenderer.on('idep-relay:port', (event, info) => {
    window.postMessage({ idepRelay: 'port', id: info && info.id }, '*', event.ports);
  });
  ipcRenderer.on('idep-relay:refused', (_event, info) => {
    window.postMessage({ idepRelay: 'refused', id: info && info.id, reason: info && info.reason }, '*');
  });

  // executeInMainWorld is experimental in Electron 39. If it fails, Shiny uses
  // its own WebSocket as before.
  try {
    contextBridge.executeInMainWorld({ func: installShinyRelaySocket });
  } catch (e) {
    console.log('[idep-diag] relay stand-in NOT installed: ' + (e && e.message));
  }
}

// Runs in the page's world; must be self-contained.
function installShinyRelaySocket() {
  if (window.__idepRelayInstalled) return;
  window.__idepRelayInstalled = true;

  var bridge = window.__idepRelay;
  if (!bridge || typeof bridge.open !== 'function') return;

  function say(msg) { try { console.log('[idep-diag] ' + msg); } catch (e) {} }

  var waiting = {}; // socket id -> function(port, reason)

  window.addEventListener('message', function (e) {
    if (e.source !== window || !e.data || typeof e.data.id !== 'string') return;
    var cb = waiting[e.data.id];
    if (e.data.idepRelay === 'port') {
      var port = e.ports && e.ports[0];
      if (!cb) { if (port) port.close(); return; }
      delete waiting[e.data.id];
      cb(port || null, port ? '' : 'no port');
    } else if (e.data.idepRelay === 'refused') {
      if (!cb) return;
      delete waiting[e.data.id];
      cb(null, e.data.reason || 'refused');
    }
  });

  function RelaySocket() {
    var target = new EventTarget();
    var self = this;
    var port = null;
    var sendChain = Promise.resolve();
    var id = 's' + Date.now().toString(36) + Math.random().toString(36).slice(2, 10);

    self.CONNECTING = 0; self.OPEN = 1; self.CLOSING = 2; self.CLOSED = 3;
    self.readyState = 0;
    self.binaryType = 'arraybuffer';
    self.url = 'relay:' + location.pathname;
    self.protocol = '';
    self.extensions = '';
    self.bufferedAmount = 0;
    self.onopen = null; self.onmessage = null; self.onclose = null; self.onerror = null;
    self.addEventListener = function (t, f, o) { target.addEventListener(t, f, o); };
    self.removeEventListener = function (t, f, o) { target.removeEventListener(t, f, o); };
    self.dispatchEvent = function (ev) { return target.dispatchEvent(ev); };

    function fire(type, ev) {
      var handler = self['on' + type];
      if (typeof handler === 'function') {
        try { handler.call(self, ev); } catch (err) { setTimeout(function () { throw err; }, 0); }
      }
      target.dispatchEvent(ev);
    }

    function finish(code, reason) {
      if (self.readyState === 3) return;
      self.readyState = 3;
      if (port) { try { port.close(); } catch (e) {} port = null; }
      say('relay socket closed code=' + code + ' reason=' + (reason || '(none)'));
      fire('close', new CloseEvent('close', { code: code, reason: reason || '', wasClean: code === 1000 }));
    }

    waiting[id] = function (p, why) {
      if (self.readyState !== 0) { if (p) p.close(); return; }
      if (!p) {
        fire('error', new Event('error'));
        finish(1006, 'relay refused: ' + why);
        return;
      }
      port = p;
      port.onmessage = function (e) {
        var m = e.data || {};
        if (m.t === 'open') {
          if (self.readyState !== 0) return;
          self.readyState = 1;
          say('relay socket open');
          fire('open', new Event('open'));
        } else if (m.t === 'msg') {
          if (self.readyState !== 1) return;
          fire('message', new MessageEvent('message', { data: m.data }));
        } else if (m.t === 'close') {
          finish(m.code || 1006, m.reason);
        }
      };
      // Fires if the relay process dies.
      port.addEventListener('close', function () { finish(1006, 'relay port closed'); });
      port.start();
    };

    self.send = function (data) {
      if (self.readyState !== 1 || !port) return;
      if (typeof data === 'string' || data instanceof ArrayBuffer || ArrayBuffer.isView(data)) {
        sendChain = sendChain.then(function () { if (port) port.postMessage({ t: 'msg', data: data }); });
      } else if (data && typeof data.arrayBuffer === 'function') {
        sendChain = sendChain.then(function () {
          return data.arrayBuffer().then(function (buf) { if (port) port.postMessage({ t: 'msg', data: buf }); });
        });
      }
    };

    self.close = function (code, reason) {
      if (self.readyState >= 2) return;
      delete waiting[id];
      self.readyState = 2;
      if (port) { try { port.postMessage({ t: 'close' }); } catch (e) {} }
      setTimeout(function () { finish(code || 1000, reason || ''); }, 0);
    };

    bridge.open(id, location.pathname);
  }

  function createSocket() { return new RelaySocket(); }

  // shiny.js throws if window.Shiny already exists, so catch its assignment instead.
  var current;
  try {
    Object.defineProperty(window, 'Shiny', {
      configurable: true,
      enumerable: true,
      get: function () { return current; },
      set: function (v) {
        current = v;
        if (v && typeof v === 'object' && !v.createSocket) {
          v.createSocket = createSocket;
          say('relay stand-in attached to Shiny');
        }
      },
    });
  } catch (e) {
    say('relay stand-in NOT installed: ' + (e && e.message));
  }
}

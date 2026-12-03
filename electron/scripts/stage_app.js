// stage_app.js: copy the ShinyGO app into electron/app/, where main.js and
// bootstrap.R look for it (and electron-builder packs it from).
//
// Run by `npm start`, `npm run dist`, and the build workflows. Plain Node so
// it works the same on Linux, macOS and Windows runners.
const fs = require('fs');
const path = require('path');

const repo = path.join(__dirname, '..', '..');
const dest = path.join(__dirname, '..', 'app');

fs.rmSync(dest, { recursive: true, force: true });
fs.mkdirSync(dest, { recursive: true });
// The two .html files are read by includeHTML() in ui.R and mod_11_about.R.
for (const item of ['global.R', 'ui.R', 'server.R', 'R', 'www',
                    'human_mouse_source.html', 'google_analytics_GA4.html']) {
  fs.cpSync(path.join(repo, item), path.join(dest, item), { recursive: true });
}
console.log('[stage] ShinyGO app copied to', dest);

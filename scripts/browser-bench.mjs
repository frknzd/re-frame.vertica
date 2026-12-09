// Drive the :fixture-bench build in headless Chrome and report analysis timing.
// Usage: node scripts/browser-bench.mjs   (env: N rows, CHROME binary, PORT)
import { spawn } from 'node:child_process';
import http from 'node:http';
import fs from 'node:fs';
import path from 'node:path';

const N = Number(process.env.N || 500);
const PORT = Number(process.env.PORT || 8766);
const DEBUG_PORT = Number(process.env.DEBUG_PORT || 9335);
const ROOT = path.resolve('dist/fixtures/bench');
const CHROME = process.env.CHROME || '/Applications/Google Chrome.app/Contents/MacOS/Google Chrome';
const types = { '.html': 'text/html', '.js': 'text/javascript', '.map': 'application/json' };
const sleep = ms => new Promise(r => setTimeout(r, ms));

const server = http.createServer((req, res) => {
  const file = path.join(ROOT, decodeURIComponent(new URL(req.url, 'http://x').pathname));
  const target = file.endsWith('/') ? path.join(file, 'index.html') : file;
  if (!target.startsWith(ROOT) || !fs.existsSync(target)) { res.writeHead(404); return res.end(); }
  res.writeHead(200, { 'content-type': types[path.extname(target)] || 'application/octet-stream' });
  fs.createReadStream(target).pipe(res);
}).listen(PORT);

const chrome = spawn(CHROME, ['--headless=new', `--remote-debugging-port=${DEBUG_PORT}`,
  `--user-data-dir=${fs.mkdtempSync('/tmp/vertica-bench-')}`, '--window-size=1600,1000', 'about:blank'],
  { stdio: 'ignore' });
let targets;
for (let i = 0; i < 50 && !targets; i++) {
  try { targets = await (await fetch(`http://127.0.0.1:${DEBUG_PORT}/json`)).json(); } catch { await sleep(200); }
}
const ws = new WebSocket(targets.find(t => t.type === 'page').webSocketDebuggerUrl);
await new Promise(r => (ws.onopen = r));
let id = 0; const pending = new Map(); const logs = [];
ws.onmessage = m => {
  const d = JSON.parse(m.data);
  if (d.id && pending.has(d.id)) { pending.get(d.id)(d); pending.delete(d.id); }
  if (d.method === 'Runtime.consoleAPICalled') logs.push(d.params.type);
};
const send = (method, params = {}) => new Promise(r => { const i = ++id; pending.set(i, r); ws.send(JSON.stringify({ id: i, method, params })); });
const evaluate = async e => (await send('Runtime.evaluate', { expression: e, awaitPromise: true, returnByValue: true })).result.result?.value;

try {
  await send('Runtime.enable');
  await send('Page.navigate', { url: `http://127.0.0.1:${PORT}/?n=${N}` });
  await sleep(2500);
  const root = `document.getElementById('__re-frame-vertica-panel').shadowRoot`;
  await evaluate(`__RE_FRAME_VERTICA_PANEL__.show()`);
  await sleep(700);
  await evaluate(`window.__gaps=[];(function tick(last){setTimeout(()=>{const t=performance.now();window.__gaps.push(t-last);tick(t)},16)})(performance.now())`);
  const mid = Math.floor(N / 2);
  const scenarios = [[`tr[data-row="${mid}"] td.name`, 0, 'row component'],
                     [`tr[data-row="${mid}"]`, 2, 'table component'],
                     [`tr[data-inline-row="${mid}"] td.name`, 0, 'inline table']];
  for (const [selector, parents, label] of scenarios) {
    await evaluate(`[...${root}.querySelectorAll('button')].find(b=>b.textContent.includes('Choose')).click()`);
    await sleep(400);
    await evaluate(`window.__gaps=[]`);
    const before = logs.length; const t0 = Date.now();
    await evaluate(`(()=>{const el=document.querySelector('${selector}'); el.scrollIntoView({block:'center'}); const r=el.getBoundingClientRect();
      document.elementFromPoint(r.left+3,r.top+3).dispatchEvent(new MouseEvent('click',{bubbles:true,cancelable:true,clientX:r.left+3,clientY:r.top+3}));})()`);
    for (let u = 0; u < parents; u++) { await sleep(300); await evaluate(`${root}.querySelector('button[title="Select parent element"]').click()`); }
    let status = '', first = null;
    for (let i = 0; i < 8000; i++) {
      await sleep(25);
      status = (await evaluate(`${root}.querySelector('#status')?.innerText`)) || '';
      if (!first && /Verifying|Connected/.test(status)) first = Date.now() - t0;
      if (/Connected/.test(status) && Date.now() - t0 > 200) break;
    }
    const stall = Math.round(Math.max(0, ...(await evaluate('window.__gaps'))));
    const appDb = await evaluate(`${root}.querySelector('.app-db-path .section-count')?.innerText`);
    console.log(`${label.padEnd(16)} first view ${String(first).padStart(5)} ms  done ${String(Date.now() - t0).padStart(6)} ms  max stall ${String(stall).padStart(4)} ms  APP-DB ${appDb}  console msgs ${logs.length - before}`);
  }
} finally {
  chrome.kill(); server.close(); ws.close();
}

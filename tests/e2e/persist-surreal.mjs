// End-to-end: the SaaS demo keeps what it keeps in SurrealDB when the address says so (?store=surreal), from a real browser, over HTTP, into the real engine (the embedded engine of the Node
// package, behind the shim of fsharp-wasm-core: tools/surreal).  The database starts empty (a table that was never written to is an error to SurrealDB 3, and the page must start anyway),
// the settings and a customer are documents of the database and not of the browser's storage, and a reload takes them from there.
//   bash build/build.sh && FSHARP_WASM_CORE_DIR=../fsharp-wasm-core node tests/e2e/persist-surreal.mjs     (a checkout of fsharp-wasm-core: the shim is a tool of it, not a package)
import { fileURLToPath } from 'node:url';
import { resolve as resolvePath } from 'node:path';
import { spawn, execSync } from 'node:child_process';
import { existsSync } from 'node:fs';
import { serve, launch, checker } from '@fsharp-wasm/runtime/testing';

const core = process.env.FSHARP_WASM_CORE_DIR;
if (!core || !existsSync(`${core}/tools/surreal/shim.mjs`)) { console.error('FSHARP_WASM_CORE_DIR must name a checkout of fsharp-wasm-core (the SurrealDB shim is its tools/surreal)'); process.exit(2); }
const shimDir = `${resolvePath(core, 'tools/surreal')}/`;
if (!existsSync(`${shimDir}node_modules/surrealdb`)) execSync('npm install --no-audit --no-fund', { cwd: shimDir, stdio: 'ignore' });
const PORT = 8172, TOKEN = 'e2e-token', NS = 'e2e', DB = 'saas';
const shim = spawn('node', ['shim.mjs', String(PORT)], { cwd: shimDir, env: { ...process.env, SURREAL_TOKEN: TOKEN }, stdio: ['ignore', 'pipe', 'inherit'] });
await new Promise((resolve) => shim.stdout.on('data', (d) => { if (String(d).includes('surreal shim on')) resolve(); }));
const sql = async (statement) => {
  const res = await fetch(`http://127.0.0.1:${PORT}/sql`, { method: 'POST', headers: { authorization: `Bearer ${TOKEN}`, 'surreal-ns': NS, 'surreal-db': DB, accept: 'application/json' }, body: `DEFINE TABLE IF NOT EXISTS doc; ${statement}` });
  return (await res.json())[1].result;
};

const { server, base } = await serve(fileURLToPath(new URL('../..', import.meta.url)));
const { check, failures } = checker();
const { browser, page, errors } = await launch();
const TEXT = 0, BUTTON = 1, NAV = 2, SWITCH = 3;
const OWNER = 1, SUBMIT = 0, CUSTOMERS = 1, SETTINGS = 3, ADD = 5;

try {
  await page.setViewportSize({ width: 1400, height: 900 });
  const open = async () => {
    await page.goto(`${base}/web/index.html?store=surreal&surreal=http://127.0.0.1:${PORT}&ns=${NS}&db=${DB}&token=${TOKEN}`);
    await page.waitForFunction(() => window.__module?.exports?.role, null, { timeout: 60000 });
    await page.waitForTimeout(900);
  };
  const ex = (name, ...args) => page.evaluate(([n, a]) => window.__module.exports[n](...a), [name, args]);
  const click = async (kind, n) => {
    const x = await ex('probeX', kind, n);
    if (x < 0) throw new Error(`nothing to click: ${kind} ${n}`);
    const b = await page.locator('#gfx').boundingBox();
    await page.mouse.click(b.x + x, b.y + (await ex('probeY', kind, n)));
    await page.waitForTimeout(250);
  };
  const type = async (text) => { await page.keyboard.type(text); await page.waitForTimeout(100); };

  await open();
  check('the page starts on an empty database, and says nothing is wrong', (await ex('customerCount')) === 1800 && (await ex('saidLength')) === 0);
  await click(BUTTON, OWNER); await click(BUTTON, SUBMIT);
  await click(NAV, CUSTOMERS);
  await click(TEXT, 1); await type('Surreal Co');
  await click(TEXT, 2); await type('ops@surreal.example');
  await click(BUTTON, ADD);
  await click(NAV, SETTINGS);
  await click(SWITCH, 0);
  await page.waitForTimeout(2000);
  const keys = (await sql('SELECT key FROM doc')).map((r) => r.key).sort();
  check('the customer and the settings are documents of the database', JSON.stringify(keys) === JSON.stringify(['saas/customers/1801', 'saas/settings']), JSON.stringify(keys));
  check('and nothing is in the storage of the browser', (await page.evaluate(() => Object.keys(localStorage))).length === 0);
  const settings = JSON.parse((await sql('SELECT text FROM doc WHERE key = "saas/settings"'))[0].text);
  check('the settings say the dark theme is off', settings.kind === 'saas.settings' && settings.body.dark === false);
  await open();
  check('after a reload: the customer is back, and the dark theme is off, before anybody has signed in', (await ex('role')) === -1 && (await ex('customerCount')) === 1801 && !(await ex('darkTheme')));
  check('and nothing is written back', (await ex('settingsWrites')) === 0);
  check('no errors in the page console', errors.length === 0, errors.join(' | '));
} finally { await browser.close(); server.close(); shim.kill(); }
const failed = failures();
console.log(failed ? `\n${failed} check(s) failed` : '');
process.exit(failed ? 1 : 0);

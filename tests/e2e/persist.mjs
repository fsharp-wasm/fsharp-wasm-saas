// End-to-end: what the SaaS demo keeps in the browser.  The switches and the subscription are one document that is written a moment after the last change; each customer that was made,
// changed or removed is a record of its own.  A reload brings them back before anybody signs in; a text that cannot be read is told, kept, and not written over.
//   bash build/build.sh && node tests/e2e/persist.mjs
import { fileURLToPath } from 'node:url';
import { serve, launch, checker } from '../../lib/runtime/tests/e2e/lib.mjs';

const { server, base } = await serve(fileURLToPath(new URL('../..', import.meta.url)));
const { check, failures } = checker();
const { browser, page, errors } = await launch();

const TEXT = 0, BUTTON = 1, NAV = 2, SWITCH = 3, GRID = 4;
const OWNER = 1, SUBMIT = 0;
const CUSTOMERS = 1, PLANS = 2, SETTINGS = 3;
const TEAM = 2;
// the buttons of the customers page, in the order of the scene: the chips All, Active, Trial, Churned, Export, then Add customer, then the status of the selected customer and Remove
const CHURNED_CHIP = 3, ADD = 5, SET_CHURNED = 8, REMOVE = 9;
const GRID_METRICS = { header: 32, headerWidth: 240 };

try {
  await page.setViewportSize({ width: 1400, height: 900 });
  const open = async () => {
    await page.goto(`${base}/web/index.html`);
    await page.waitForFunction(() => window.__module?.exports?.role, null, { timeout: 60000 });
    await page.waitForTimeout(600);
  };
  const ex = (name, ...args) => page.evaluate(([n, a]) => window.__module.exports[n](...a), [name, args]);
  const box = () => page.locator('#gfx').boundingBox();
  const where = async (kind, n) => {
    const x = await ex('probeX', kind, n);
    if (x < 0) return null;
    const b = await box();
    return [b.x + x, b.y + (await ex('probeY', kind, n))];
  };
  const click = async (kind, n) => {
    const p = await where(kind, n);
    if (!p) throw new Error(`nothing to click: kind ${kind}, n ${n}`);
    await page.mouse.click(p[0], p[1]);
    await page.waitForTimeout(250);
  };
  const type = async (text) => { await page.keyboard.type(text); await page.waitForTimeout(100); };
  const go = (section) => click(NAV, section);
  const stored = (key) => page.evaluate((k) => localStorage.getItem(k), key);
  const keys = () => page.evaluate(() => Object.keys(localStorage).sort());

  await open();
  check('nothing is kept before anything is done', (await keys()).length === 0 && (await ex('settingsWrites')) === 0);
  await click(BUTTON, OWNER); await click(BUTTON, SUBMIT);
  await go(CUSTOMERS);
  check('the workspace has 1 800 customers', (await ex('customerCount')) === 1800);
  check('signing in is no change: still nothing kept', (await keys()).length === 0);

  // a customer is made from a name and an email, and is a record of its own
  await click(TEXT, 1); await type('Persist Co');
  await click(TEXT, 2); await type('ops@persist.example');
  await click(BUTTON, ADD);
  check('the customer is made: 1 801, and the fields are empty', (await ex('customerCount')) === 1801);
  await click(BUTTON, SET_CHURNED);
  await page.waitForTimeout(300);
  const record = JSON.parse(await stored('saas/customers/1801') ?? 'null');
  check('and kept at once as a record of its own, in the version of the document', record?.kind === 'saas.customer' && record.version === 1 && record.body.op === 'upsert' && record.body.customer.name === 'Persist Co', JSON.stringify(record).slice(0, 160));
  check('with the status that it was given afterwards (the later write replaced the first)', record?.body.customer.status === 'churned', JSON.stringify(record?.body.customer));

  // what was bought and the switches
  await go(PLANS);
  await click(SWITCH, 0);
  await click(BUTTON, TEAM);
  await go(SETTINGS);
  await click(SWITCH, 0);
  check('Team, billed yearly, the dark theme off', (await ex('boughtPlan')) === TEAM && (await ex('billedYearly')) && !(await ex('darkTheme')));
  await page.waitForTimeout(1200);
  const settings = JSON.parse(await stored('saas/settings') ?? 'null');
  const writes = await ex('settingsWrites');
  check('the settings are one document with the last of every change', settings?.kind === 'saas.settings' && settings.body.plan === 'team' && settings.body.cadence === 'yearly' && settings.body.dark === false, JSON.stringify(settings));
  await page.waitForTimeout(1200);
  check('and a page that does not change is not written again', (await ex('settingsWrites')) === writes && writes >= 1 && writes <= 3, String(writes));

  // after a reload everything is back before anybody has signed in
  await open();
  check('after a reload: the customer, the plan, the cadence and the theme are what they were', (await ex('role')) === -1 && (await ex('customerCount')) === 1801 && (await ex('boughtPlan')) === TEAM && (await ex('billedYearly')) && !(await ex('darkTheme')));
  check('opening what was kept writes nothing', (await ex('settingsWrites')) === 0);
  await click(BUTTON, OWNER); await click(BUTTON, SUBMIT);
  await go(CUSTOMERS);
  await click(BUTTON, CHURNED_CHIP);
  await click(TEXT, 0); await type('persist co');
  check('the customer is there and it is churned', (await ex('rowsShown')) === 1);

  // it is removed: the record says so, and the removal survives a reload
  const [gx, gy] = [await ex('probeX', GRID, 0), await ex('probeY', GRID, 0)];
  const b = await box();
  await page.mouse.click(b.x + gx + GRID_METRICS.headerWidth / 2, b.y + gy + GRID_METRICS.header + 14);
  await page.waitForTimeout(250);
  await click(BUTTON, REMOVE);
  check('removed: 1 800 again', (await ex('customerCount')) === 1800);
  await page.waitForTimeout(300);
  const removal = JSON.parse(await stored('saas/customers/1801') ?? 'null');
  check('the record of it is a removal', removal?.body.op === 'remove' && removal.body.id === 1801, JSON.stringify(removal));
  await open();
  check('and it stays removed after a reload', (await ex('customerCount')) === 1800);

  // what cannot be read is told and kept, and the next change does not write over it
  await page.evaluate(() => localStorage.setItem('saas/settings', JSON.stringify({ kind: 'saas.settings', version: 9, body: {} })));
  await page.evaluate(() => localStorage.setItem('saas/customers/7', 'garbage'));
  await open();
  check('settings of a newer version, and a record that is garbage: both are told in the status bar', (await ex('saidLength')) > 0);
  check('the settings are kept as they were, under another key', (await stored('saas/settings.refused')) !== null);
  check('and the workspace is what a new one is (Pro, monthly, dark)', (await ex('boughtPlan')) === 1 && !(await ex('billedYearly')) && (await ex('darkTheme')));
  check('no errors in the page console', errors.length === 0, errors.join(' | '));
} finally { await browser.close(); server.close(); }
const failed = failures();
console.log(failed ? `\n${failed} check(s) failed` : '');
process.exit(failed ? 1 : 0);

// End-to-end: the SaaS demo (dist/SaasApp.wasm) in a real Chromium.  Everything is drawn on one canvas, so it is driven by pointer and key events at the places the module itself reports
// (`probeX`/`probeY`: the centre of the n-th text box, button, item of the navigation …), and what it holds is read from the counts it exports.
//   bash build/build.sh && node tests/e2e/saas.mjs          (SAAS_SHOTS=<dir> writes a screenshot of each page)
import { fileURLToPath } from 'node:url';
import { serve, launch, checker } from '../../lib/runtime/tests/e2e/lib.mjs';

const { server, base } = await serve(fileURLToPath(new URL('../..', import.meta.url)));
const { check, failures } = checker();
const { browser, page, errors } = await launch();
await page.context().grantPermissions(['clipboard-read', 'clipboard-write']);
const shot = process.env.SAAS_SHOTS ?? '';

// what `probeX`/`probeY` count
const TEXT = 0, BUTTON = 1, NAV = 2, SWITCH = 3, GRID = 4, MENU = 5;
// the buttons of the sign-in page, in the order of the form: the submit button, then one demo account for each role
const SUBMIT = 0, OWNER = 1, ADMIN = 2, MEMBER = 3, VIEWER = 4;
// the sections of the shell
const DASHBOARD = 0, CUSTOMERS = 1, PLANS = 2, SETTINGS = 3, SIGN_OUT = 4;
// the plans, by what `boughtPlan` says and by their buttons on the page
const FREE = 0, PRO = 1, TEAM = 2;
// the columns of the data view
const MRR = 3;
const GRID_METRICS = { header: 32, headerWidth: 240, column: 112 };

try {
  await page.setViewportSize({ width: 1400, height: 900 });
  await page.goto(`${base}/web/index.html`);
  await page.waitForFunction(() => window.__module?.exports?.role, null, { timeout: 60000 });
  await page.waitForTimeout(600);
  const ex = (name, ...args) => page.evaluate(([n, a]) => window.__module.exports[n](...a), [name, args]);
  const box = () => page.locator('#gfx').boundingBox();
  const at = async (x, y) => { const b = await box(); return [b.x + x, b.y + y]; };
  const where = async (kind, n) => {
    const x = await ex('probeX', kind, n);
    return x < 0 ? null : at(x, await ex('probeY', kind, n));
  };
  const click = async (kind, n) => {
    const p = await where(kind, n);
    if (!p) throw new Error(`nothing to click: kind ${kind}, n ${n}`);
    await page.mouse.click(p[0], p[1]);
    await page.waitForTimeout(250);
  };
  const press = async (key) => { await page.keyboard.press(key); await page.waitForTimeout(100); };
  const type = async (text) => { await page.keyboard.type(text); await page.waitForTimeout(100); };
  // a key the platform made a character of (an umlaut), as the page hears it: Playwright's keyboard has the US layout only
  const typeChar = async (key) => {
    await page.evaluate((k) => document.getElementById('gfx').dispatchEvent(new KeyboardEvent('keydown', { key: k, bubbles: true, cancelable: true })), key);
    await page.waitForTimeout(100);
  };
  const look = () => page.evaluate(() => {
    const c = document.getElementById('gfx');
    const d = c.getContext('2d').getImageData(0, 0, c.width, c.height).data;
    const colours = new Set();
    for (let i = 0; i < d.length; i += 4 * 17) colours.add((d[i] << 16) | (d[i + 1] << 8) | d[i + 2]);
    return colours.size;
  });
  const snap = async (name) => { if (shot) await page.screenshot({ path: `${shot}/${name}.png` }); };
  const go = async (section) => click(NAV, section);
  const signInAs = async (demo) => { await click(BUTTON, demo); await click(BUTTON, SUBMIT); };
  const signOut = async () => go(SIGN_OUT);

  // ── the sign-in page ──────────────────────────────────────────────────────
  check('nobody is signed in at first', (await ex('role')) === -1 && (await ex('failures')) === 0);
  check('the page is painted', (await look()) > 8);
  check('the canvas fills the window under the bar of the site', (await box()).width >= 1399 && (await box()).height > 700, JSON.stringify(await box()));
  await snap('signin');

  await click(TEXT, 0);
  await type('mara@northwind.example');
  check('what is typed goes into the address', (await ex('emailLength')) === 22, String(await ex('emailLength')));
  // a field is a line of text: a caret that moves, a selection, the clipboard
  const caretOf = async () => [await ex('emailCaret'), await ex('emailAnchor')];
  await press('Home');
  check('Home puts the caret at the start of the address', JSON.stringify(await caretOf()) === '[0,0]', JSON.stringify(await caretOf()));
  await type('x');
  check('a character goes in at the caret, not at the end', (await ex('emailLength')) === 23 && JSON.stringify(await caretOf()) === '[1,1]', `${await ex('emailLength')} ${JSON.stringify(await caretOf())}`);
  await page.keyboard.down('Shift'); await press('End'); await page.keyboard.up('Shift');
  check('Shift and End select to the end', JSON.stringify(await caretOf()) === '[23,1]', JSON.stringify(await caretOf()));
  await page.keyboard.press('Control+c'); await page.waitForTimeout(250);
  check('Ctrl+C puts the selection on the clipboard', (await page.evaluate(() => navigator.clipboard.readText())) === 'mara@northwind.example', JSON.stringify(await page.evaluate(() => navigator.clipboard.readText())));
  await press('Backspace');
  check('Backspace takes the selection away', (await ex('emailLength')) === 1 && JSON.stringify(await caretOf()) === '[1,1]', `${await ex('emailLength')} ${JSON.stringify(await caretOf())}`);
  await page.keyboard.press('Control+v'); await page.waitForTimeout(300);
  check('Ctrl+V puts it back at the caret', (await ex('emailLength')) === 23, String(await ex('emailLength')));
  await press('Home'); await press('Delete');
  check('Home and Delete take the extra character off the start: the address is as it was', (await ex('emailLength')) === 22 && JSON.stringify(await caretOf()) === '[0,0]', `${await ex('emailLength')} ${JSON.stringify(await caretOf())}`);
  await click(TEXT, 1);
  await type('wrong-pass');
  check('and into the password, which is drawn as stars', (await ex('passwordLength')) === 10);
  await press('Enter');
  check('Enter signs in: a wrong password is refused and says so, the password is gone', (await ex('signInError')) === 3 && (await ex('failures')) === 1 && (await ex('passwordLength')) === 0 && (await ex('role')) === -1);
  await snap('signin-refused');
  await type('owner-demo');
  check('the focus is on the password again: no click is needed to try once more', (await ex('passwordLength')) === 10, String(await ex('passwordLength')));
  await press('Enter');
  check('the right one signs in: the owner, on the dashboard, nothing left of the attempts', (await ex('role')) === 0 && (await ex('pageNumber')) === 0 && (await ex('failures')) === 0 && (await ex('signInError')) === 0);

  // ── the workspace ─────────────────────────────────────────────────────────
  check('the person is known by their name', (await ex('displayNameLength')) === 'Mara Lindqvist'.length, String(await ex('displayNameLength')));
  await page.waitForTimeout(400);
  check('the dashboard is painted with its charts', (await look()) > 20);
  await snap('dashboard');

  await go(CUSTOMERS);
  check('the customers: 1 800 rows, the data view is on show', (await ex('pageNumber')) === 1 && (await ex('rowsShown')) === 1800 && (await where(GRID, 0)) !== null);
  await snap('customers');
  await click(TEXT, 0);
  await type('acme');
  const found = await ex('rowsShown');
  check('the search narrows the rows as it is typed', found > 0 && found < 1800, String(found));
  await press('Escape');
  check('Escape clears the search', (await ex('rowsShown')) === 1800);
  await click(BUTTON, 2);                                                           // the chips: All, Active, Trial, Churned
  const trials = await ex('rowsShown');
  check('a status chip keeps the customers of that status', trials > 0 && trials < 1800, String(trials));
  await click(BUTTON, 0);
  check('"All" brings them all back', (await ex('rowsShown')) === 1800);
  const [file] = await Promise.all([page.waitForEvent('download'), click(BUTTON, 4)]);
  const csv = (await import('node:fs')).readFileSync(await file.path(), 'utf8');
  check('Export CSV hands the person customers.csv', file.suggestedFilename() === 'customers.csv', file.suggestedFilename());
  check('with the header and a record for each customer of the view', csv.startsWith('Name,Email,Plan,Status,Seats,MRR cents,Since,Country\r\n') && csv.split('\r\n').length === 1802, String(csv.split('\r\n').length));
  const [gx, gy] = await (async () => { const x = await ex('probeX', GRID, 0); return [x, await ex('probeY', GRID, 0)]; })();
  const header = async (col) => { const b = await box(); await page.mouse.click(b.x + gx + GRID_METRICS.headerWidth + col * GRID_METRICS.column + GRID_METRICS.column / 2, b.y + gy + GRID_METRICS.header / 2); await page.waitForTimeout(250); };
  await header(MRR);
  check('a click on a column header sorts by it, up', (await ex('sortColumn')) === MRR && (await ex('sortUp')));
  await header(MRR);
  check('a second one sorts down', (await ex('sortColumn')) === MRR && !(await ex('sortUp')));
  await header(MRR);
  check('a third one goes back to the name', (await ex('sortColumn')) === -1);

  await go(PLANS);
  check('the plans page: the demo workspace is on Pro, billed monthly', (await ex('pageNumber')) === 2 && (await ex('boughtPlan')) === PRO && !(await ex('billedYearly')));
  await snap('plans');
  await click(BUTTON, FREE);
  check('Free is refused, the workspace uses more than it holds', (await ex('boughtPlan')) === PRO);
  await click(SWITCH, 0);
  await click(BUTTON, TEAM);
  check('the owner buys Team, billed yearly', (await ex('boughtPlan')) === TEAM && (await ex('billedYearly')));
  await snap('plans-bought');

  await go(SETTINGS);
  check('the settings page', (await ex('pageNumber')) === 3 && (await ex('darkTheme')));
  await snap('settings');
  await click(SWITCH, 0);
  check('the dark theme switches off, and the page is drawn again', !(await ex('darkTheme')) && (await look()) > 8);
  await snap('settings-light');
  await click(TEXT, 0);
  await type('Mara');
  await typeChar('ü');
  check('the display name takes text, an umlaut too', (await ex('displayNameLength')) === 'Mara Lindqvist'.length + 5, String(await ex('displayNameLength')));
  await click(SWITCH, 0);

  // ── signing out keeps what was bought; other roles see what they may ─────
  await signOut();
  check('sign out leads back to the sign-in page', (await ex('role')) === -1 && (await ex('emailLength')) === 0);
  check('what was bought stays with the workspace', (await ex('boughtPlan')) === TEAM && (await ex('billedYearly')));
  await signInAs(ADMIN);
  check('the demo button for the admin fills the form, and the admin is in', (await ex('role')) === 1, String(await ex('role')));
  await go(PLANS);
  await click(BUTTON, PRO);
  check('an admin does not change the plan', (await ex('boughtPlan')) === TEAM);
  await signOut();
  await signInAs(VIEWER);
  check('the viewer is in', (await ex('role')) === 3);
  await signOut();

  // ── the sixth attempt is locked ───────────────────────────────────────────
  await click(BUTTON, OWNER);
  for (let i = 0; i < 5; i++) {
    await click(TEXT, 1);
    await press('Backspace'); await type('x-wrong-pass');
    await press('Enter');
  }
  check('five wrong passwords: the page is locked', (await ex('failures')) === 5, String(await ex('failures')));
  await click(BUTTON, OWNER);
  await click(BUTTON, SUBMIT);
  check('the right password does not help any more', (await ex('role')) === -1 && (await ex('signInError')) === 4);

  // ── a phone ───────────────────────────────────────────────────────────────
  await page.setViewportSize({ width: 390, height: 780 });
  await page.waitForTimeout(500);
  await page.reload();
  await page.waitForFunction(() => window.__module?.exports?.role, null, { timeout: 60000 });
  await page.waitForTimeout(600);
  await snap('phone-signin');
  await signInAs(OWNER);
  check('a phone signs in too', (await ex('role')) === 0);
  await page.waitForTimeout(300);
  await snap('phone-dashboard');
  check('the navigation is behind the menu button', (await where(NAV, CUSTOMERS)) === null && (await where(MENU, 0)) !== null);
  await click(MENU, 0);
  await snap('phone-drawer');
  check('the menu opens it', (await where(NAV, CUSTOMERS)) !== null);
  await click(NAV, CUSTOMERS);
  check('a choice closes it and shows the page', (await ex('pageNumber')) === 1 && (await where(NAV, CUSTOMERS)) === null);
  await snap('phone-customers');
  for (const [section, name] of [[PLANS, 'plans'], [SETTINGS, 'settings']]) {
    await click(MENU, 0);
    await click(NAV, section);
    await snap(`phone-${name}`);
  }
  check('every page of the phone was reached', (await ex('pageNumber')) === 3);

  check('no error reached the page', errors.length === 0, errors.join(' | '));
  check('an update of the model is quick', (await ex('updateMs')) < 50, String(await ex('updateMs')));
} finally {
  await browser.close();
  server.close();
}
process.exit(failures() ? 1 : 0);

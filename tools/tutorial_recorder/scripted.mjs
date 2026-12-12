// Scripted tutorial recordings: tutorials/interactive/<name>/record.mjs calls recordTutorial()
// with its captions and a drive() function. One call drives jamovi with real mouse input while
// record.mjs captures the steps, replaces the draft captions, exports the player through the
// tutorial builder, and clicks through the result once.
//
// Writes project.json and tutorial.html into `dir`.

import { chromium } from 'playwright-core';
import assert from 'node:assert/strict';
import fs from 'node:fs';
import path from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';
import { attach, startJamoviServer } from './record.mjs';

const builder = path.join(path.dirname(fileURLToPath(import.meta.url)), '..', '..',
  'development-scripts', 'jamovi_tutorial_builder_static_app.html');
const sleep = (ms) => new Promise((r) => setTimeout(r, ms));
const exact = (text) => new RegExp(`^\\s*${text.replace(/[.*+?^${}()|[\]\\]/g, '\\$&')}\\s*$`);

// steps: one row per recorded step, [draft, hint, guidance]. `draft` is a pattern for the
// recorder's own caption; it is checked, so a changed jamovi screen fails loudly instead of
// mislabelling a step. modules: the installed modules to show in the ribbon and Data Library.
export async function recordTutorial({ dir, title, modules, steps, drive }) {
  const out = path.join(dir, 'project.json');
  const { server, url } = await startJamoviServer(modules);
  const browser = await chromium.launch({ channel: 'chrome' });
  const context = await browser.newContext({ viewport: { width: 1280, height: 800 }, acceptDownloads: true });
  const rec = await attach(context, out, title);
  const page = await context.newPage();
  await page.goto(url);

  // Wait until the screen stops changing: a menu has finished drawing, an analysis has finished.
  const settle = async (max = 90000) => {
    const end = Date.now() + max;
    for (let same = 0, prev = null; same < 3 && Date.now() < end;) {
      await sleep(700);
      const shot = await page.screenshot();
      same = prev && shot.equals(prev) ? same + 1 : 0;
      prev = shot;
    }
    await sleep(700); // the recorder's own screenshot loop catches up
  };
  const centre = async (loc) => { const b = await loc.boundingBox(); return [b.x + b.width / 2, b.y + b.height / 2]; };
  const click = async (loc, shift) => {
    const [x, y] = await centre(loc);
    await page.mouse.move(x, y);
    await sleep(500);
    if (shift) await page.keyboard.down('Shift');
    await page.mouse.click(x, y);
    if (shift) await page.keyboard.up('Shift');
    await settle();
  };
  const drag = async (from, to) => {
    const [sx, sy] = await centre(from);
    const [dx, dy] = await centre(to);
    await page.mouse.move(sx, sy); await sleep(500); await page.mouse.down(); await sleep(200);
    for (let i = 1; i <= 15; i++) { await page.mouse.move(sx + (dx - sx) * i / 15, sy + (dy - sy) * i / 15); await sleep(70); }
    await sleep(600); await page.mouse.up();
    await settle();
  };
  // The open list of a dropdown belongs to the operating system and cannot be driven:
  // click the dropdown for real, then set the value.
  const choose = async (select, label) => {
    await click(select);
    await select.selectOption({ label });
    await page.keyboard.press('Escape');
    await settle();
  };
  // Not a step: turn the mouse wheel over the results panel until the newest result with this
  // text (a string matches any part, so use a pattern for an exact match) is near the top. A new analysis starts below the saved ones, often below the fold.
  const showResult = async (text) => {
    const tops = [];
    for (const f of page.frames()) {
      for (const el of await f.getByText(text).all().catch(() => [])) {
        const b = await el.boundingBox().catch(() => null);
        if (b) tops.push(b.y);
      }
    }
    assert.ok(tops.length, `no result with the text "${text}"`);
    await page.mouse.move(950, 450);
    await page.mouse.wheel(0, Math.max(...tops) - 170);
    await page.mouse.move(300, 780); // off the results, which highlight under the pointer
    await settle();
  };
  // Five steps: menu, Open, Data Library, the module's folder, the dataset.
  const openExample = async (folder, name) => {
    await click(page.locator('.jmv-ribbon-tab.file-tab'));
    await click(page.getByText('Open', { exact: true }).first());
    await click(page.getByText('Data Library', { exact: true }).first());
    await click(page.getByText(folder, { exact: true }).first());
    await click(page.locator('.silky-bs-fslist-entry-name:visible', { hasText: exact(name) }).first());
  };
  // Two steps: the ribbon menu, the analysis. Returns the options panel, which is its own frame.
  const openAnalysis = async (menu, name) => {
    await click(page.getByRole('menuitem', { name: menu, exact: true }).first());
    await click(page.getByRole('menuitem', { name, exact: true }).first());
    const item = '.silky-list-item.silky-format-variable';
    const counts = await Promise.all(page.frames().map((f) => f.locator(item).count().catch(() => 0)));
    const frame = page.frames()[counts.findIndex(Boolean)];
    return {
      frame,
      variable: (v) => frame.locator(item, { hasText: exact(v) }).first(),
      arrow: (n = 0) => frame.locator('.jmv-variable-transfer').nth(n), // n-th target box, from the top
      target: (n = 0) => frame.locator('.silky-variable-target').nth(n),
      section: (label) => frame.locator('.silky-options-collapse-button', { hasText: label }).first(),
      checkbox: (label) => frame.locator('label:visible', { hasText: label }).first(),
      select: (n = 0) => frame.locator('select').nth(n),
    };
  };

  let project;
  try {
    await settle();
    await drive({ page, click, drag, choose, settle, showResult, openExample, openAnalysis });
  } finally {
    project = await rec.finish();
    server.kill();
  }

  console.log(project.steps.map((s, i) => `${i + 1}. ${s.hint}`).join('\n'));
  assert.equal(project.steps.length, steps.length, 'recorded steps differ from the script');
  project.steps.forEach((s, i) => {
    const [draft, hint, guidance] = steps[i];
    assert.match(s.hint, draft, `step ${i + 1}`);
    Object.assign(s, { title: hint, hint, guidance });
  });
  fs.writeFileSync(out, JSON.stringify(project));

  // Export the player with the builder, then click through it once.
  const html = path.join(dir, 'tutorial.html');
  const b = await context.newPage();
  await b.goto(pathToFileURL(builder).href);
  await b.setInputFiles('#importJson', out);
  await sleep(1500);
  const [download] = await Promise.all([b.waitForEvent('download'), b.click('#exportHtml')]);
  await download.saveAs(html);
  const player = await context.newPage();
  const errors = [];
  player.on('pageerror', (e) => errors.push(e.message));
  await player.goto(pathToFileURL(html).href);
  for (let i = 0; i < steps.length - 1; i++) { await player.locator('.hs').first().click(); await sleep(300); }
  assert.equal(await player.textContent('#hint'), steps.at(-1)[1], 'the player reaches the last step');
  assert.ok(await player.evaluate(() => document.documentElement.scrollHeight <= innerHeight), 'the player fits the window');
  assert.deepEqual(errors, []);
  await browser.close();
  assert.equal(JSON.parse(fs.readFileSync(out, 'utf8')).steps.length, steps.length, 'nothing recorded after finish');
  console.log(`ok: ${steps.length} steps -> ${html}`);
}

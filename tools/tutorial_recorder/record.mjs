#!/usr/bin/env node
// Record a click-through jamovi tutorial.
//
//   npm install --save-dev playwright-core        (once; uses the installed Google Chrome)
//   node tools/tutorial_recorder/record.mjs <name> [--url <jamovi url>]
//   node tools/tutorial_recorder/record.mjs --selftest
//
// Opens jamovi in a Chrome window. Use jamovi normally: every click becomes one step
// (screenshot of the screen as it was before the click + the clicked control's rectangle
// + its label as a draft caption). Close the window, or press Ctrl+C, to stop.
//
// Also recorded: double-clicks; typing (one step per field: 'Type "0.95" in "Confidence level"',
// password values are never stored); drag-and-drop, pointer-based or native (two steps:
// 'Drag "A"', then 'Drop it on "Variables"' over a screenshot taken mid-drag); choices in a native dropdown
// ('Choose "Median" in "Statistic"', one step, hotspot on the dropdown: its open list is drawn
// by the operating system and never appears in a screenshot).
//
// Output: tutorials/interactive/<name>/project.json, in the format of
// development-scripts/jamovi_tutorial_builder_static_app.html. Open that page, use
// "Import" to load the file, fix captions / delete stray steps, then "Export tutorial.html".
//
// The result is published: record with the bundled example datasets only, never patient data.
//
// Without --url the script starts jamovi's own server (macOS install; set JAMOVI_APP to
// point at another jamovi.app) with a throwaway profile: your installed modules, but none of
// your settings or recent files. On other systems start the server yourself and pass --url.

import { chromium } from 'playwright-core';
import { spawn } from 'node:child_process';
import assert from 'node:assert/strict';
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import { fileURLToPath } from 'node:url';

const VIEWPORT = { width: 1280, height: 800 };
// ponytail: polls a screenshot on a timer instead of holding each click until one is taken.
// The paired image can be up to ~SHOT_EVERY_MS + capture time old. If stale images show up,
// lower this, or switch to pausing the click.
const SHOT_EVERY_MS = 300;
const SHOT_OPTS = { type: 'png', scale: 'css', caret: 'initial' };
const sleep = (ms) => new Promise((r) => setTimeout(r, ms));

// Runs inside every frame of every page. Reports clicks, double-clicks, drags, typing and
// dropdown choices.
function installListener() {
  if (window.__tutInstalled) return;
  window.__tutInstalled = true;
  const send = (m) => { if (typeof window.__tutEvent === 'function') window.__tutEvent(m); };
  const INTERACTIVE = 'button, a, input, select, textarea, label, summary, [role="button"], ' +
    '[role="menuitem"], [role="tab"], [role="option"], [role="checkbox"], [role="radio"], [tabindex]';
  // A container, not a control. Wide-but-short rows (collapse headers, list rows) still count as
  // controls. Drop targets are boxes by nature, so they get a looser limit (k).
  const tooBig = (r, k) => r.height > 150 * k || r.width * r.height > 50000 * k;
  const text = (v) => String(v || '').trim().split('\n')[0].slice(0, 60);
  const editable = (el) => el instanceof Element && (el.isContentEditable || el.tagName === 'TEXTAREA' ||
    (el.tagName === 'INPUT' && !/^(checkbox|radio|range|file|color|button|submit|reset|image|hidden)$/.test(el.type)));
  // What a control is called. Never its value: a text field's value is the user's own input.
  const labelledBy = (el) => (el.getAttribute('aria-labelledby') || '').split(/\s+/).filter(Boolean)
    .map((id) => { const l = document.getElementById(id); return l ? l.innerText : ''; }).join(' ');
  const named = (el) => text(el.getAttribute('aria-label')) || text(labelledBy(el)) || text(el.getAttribute('title')) ||
    text(el.labels && el.labels[0] && el.labels[0].innerText) || text(el.getAttribute('placeholder')) ||
    (/^(button|submit|reset)$/.test(el.type) ? text(el.value) : '');
  // The control at a point: element, rectangle (frame coordinates) and name.
  const pick = (target, cx, cy, isDrop) => {
    const k = isDrop ? 3 : 1;
    let el = target.closest(INTERACTIVE) || target;
    // A drop lands on whatever the box already holds; the target is the box: the outermost
    // named container around the pointer that is still control-sized.
    if (isDrop) {
      for (let p = el.parentElement; p && !tooBig(p.getBoundingClientRect(), k); p = p.parentElement) {
        if (p.hasAttribute('aria-label') || p.hasAttribute('aria-labelledby')) el = p;
      }
    }
    let r = el.getBoundingClientRect();
    if (tooBig(r, k)) { el = target; r = el.getBoundingClientRect(); }
    if (tooBig(r, k)) r = { x: cx - 24, y: cy - 24, width: 48, height: 48 };
    // A drop target's visible text is its current contents, so its own name comes first.
    const shown = el.tagName === 'SELECT' ? '' : text(el.innerText); // a select's text is its whole option list
    const label = isDrop ? named(el) || shown : shown || named(el);
    return { el, x: r.x, y: r.y, w: r.width, h: r.height, label };
  };

  let lastPress = { t: 0, x: 0, y: 0 };
  let down = null;      // the press in progress: where it started and on which control
  let clickedEl = null; // element of the latest press, until typing claims it
  let typingEl = null;  // field of the typing burst in progress

  addEventListener('pointerdown', (e) => {
    if (e.button !== 0) return;
    const t = Date.now();
    const hit = e.composedPath()[0];
    const target = hit instanceof Element ? hit : e.target;
    const dbl = t - lastPress.t < 500 && Math.abs(e.clientX - lastPress.x) < 6 && Math.abs(e.clientY - lastPress.y) < 6;
    lastPress = { t, x: e.clientX, y: e.clientY };
    const { el, ...where } = pick(target, e.clientX, e.clientY, false);
    down = { x: e.clientX, y: e.clientY, el };
    clickedEl = target;
    typingEl = null;
    send(dbl ? { kind: 'dbl' } : { kind: 'click', t, ...where });
  }, true);

  // Pointer-based drags (what jamovi uses): a press, a move, a release on another control.
  addEventListener('pointerup', (e) => {
    if (e.button !== 0 || !down) return;
    const from = down;
    down = null;
    if (Math.hypot(e.clientX - from.x, e.clientY - from.y) <= 10 || editable(clickedEl)) return; // a click, or a text selection
    const under = document.elementFromPoint(e.clientX, e.clientY);
    if (!under) return;
    const { el, ...where } = pick(under, e.clientX, e.clientY, true);
    if (el !== from.el) { send({ kind: 'drag' }); send({ kind: 'drop', t: Date.now(), ...where }); }
  }, true);

  // Native drag-and-drop: the browser takes the pointer over, so there is no pointerup. A drop
  // with no dragstart before it is something dragged in from outside the page (a file).
  // Checked after the page's own handlers ran: one that cancels dragstart is doing a pointer drag.
  addEventListener('dragstart', (e) => setTimeout(() => {
    if (!e.defaultPrevented) { down = null; send({ kind: 'drag' }); }
  }), true);
  addEventListener('drop', (e) => {
    const hit = e.composedPath()[0];
    const { el, ...where } = pick(hit instanceof Element ? hit : e.target, e.clientX, e.clientY, true);
    send({ kind: 'drop', t: Date.now(), ...where });
  }, true);

  const typed = (e, enter) => {
    const el = e.target;
    if (!editable(el) || /Drop|Drag/.test(e.inputType || '')) return; // dropped text is the drop step
    const first = el !== typingEl;
    if (first && enter) return; // Enter with nothing typed is not a typing step
    const merge = first && !!clickedEl && (clickedEl === el || el.contains(clickedEl));
    clickedEl = null;
    typingEl = enter ? null : el; // Enter ends the burst: jamovi reuses one input for every cell
    const r = el.getBoundingClientRect();
    const secret = el.type === 'password';
    send({ kind: 'type', t: Date.now(), first, merge, enter, secret, field: named(el),
      value: secret ? '' : String(el.value ?? el.innerText ?? '').trim().split('\n')[0].slice(0, 80),
      x: r.x, y: r.y, w: r.width, h: r.height });
  };
  addEventListener('input', (e) => typed(e, false), true);
  addEventListener('keydown', (e) => { if (e.key === 'Enter' && e.target === typingEl) typed(e, true); }, true);

  // A native dropdown's open list belongs to the operating system: no events while it is open.
  // The choice is reported when it lands, and joins the click that opened the list.
  // ponytail: a dropdown changed several times by keyboard alone gives one step per change.
  addEventListener('change', (e) => {
    const el = e.target;
    if (!(el instanceof Element) || el.tagName !== 'SELECT') return;
    const merge = !!clickedEl && el.contains(clickedEl);
    clickedEl = typingEl = null;
    const r = el.getBoundingClientRect();
    send({ kind: 'choose', t: Date.now(), merge, field: named(el),
      value: Array.from(el.selectedOptions, (o) => text(o.label)).join(', '),
      x: r.x, y: r.y, w: r.width, h: r.height });
  }, true);
}

// Attach the recorder to a browser context; every step is written to outFile as it happens,
// so a crash loses nothing.
export async function attach(context, outFile, title) {
  const project = { meta: { title, author: '', created: new Date().toISOString() }, steps: [] };
  let saveTimer;
  const save = () => { // write-then-rename: an interrupted write never corrupts the recording
    clearTimeout(saveTimer);
    fs.mkdirSync(path.dirname(outFile), { recursive: true });
    fs.writeFileSync(outFile + '.tmp', JSON.stringify(project));
    fs.renameSync(outFile + '.tmp', outFile);
  };
  const saveSoon = () => { clearTimeout(saveTimer); saveTimer = setTimeout(save, 500); }; // per keystroke
  const shots = new Map(); // page -> the last few { buf, done }
  let queue = Promise.resolve(); // keeps steps in event order
  let lastShot = null; // newest screenshot of any page: the result of the final action
  let typing = null; // the step the current typing burst belongs to
  let clicked = null; // the latest click: its frame and step, for typing or a choice that follows it
  let stopped = false; // after finish(): the caller may go on using the browser, unrecorded

  // Page text is untrusted and the builder writes titles into innerHTML and an inline <script>.
  const clean = (v) => String(v || '').replace(/[<>]/g, '').trim();
  const caption = (step, text) => { step.title = step.hint = text; };
  const log = (step, text) => console.log(`  step ${project.steps.indexOf(step) + 1}: ${text}`);

  // One step: the newest screenshot finished before the event + the control's rectangle.
  const addStep = async (page, frame, c, text) => {
    // ponytail: ignores an iframe's own border/padding (jamovi's frames have none).
    let ox = 0, oy = 0;
    if (frame !== page.mainFrame()) {
      const box = await (await frame.frameElement()).boundingBox();
      if (box) { ox = box.x; oy = box.y; }
    }
    const list = shots.get(page) || [];
    const shot = list.findLast((s) => s.done < c.t) || list.at(-1) ||
      { buf: await page.screenshot(SHOT_OPTS) };
    const vp = page.viewportSize() || VIEWPORT;
    const clamp = (v, max) => Math.min(Math.max(v, 0), max);
    const x0 = clamp(c.x + ox, vp.width), x1 = clamp(c.x + ox + c.w, vp.width);
    const y0 = clamp(c.y + oy, vp.height), y1 = clamp(c.y + oy + c.h, vp.height);
    const pct = (v, total) => +(v / total * 100).toFixed(3);
    const step = {
      title: text, hint: text, guidance: '',
      imgData: 'data:image/png;base64,' + shot.buf.toString('base64'),
      hotspots: [{ x: pct(x0, vp.width), y: pct(y0, vp.height), w: pct(x1 - x0, vp.width),
        h: pct(y1 - y0, vp.height), action: 'next', info: '', gotoIndex: 1 }],
    };
    project.steps.push(step);
    if (text) log(step, text);
    return step;
  };

  const onEvent = async (page, frame, c) => {
    const prev = project.steps.at(-1);
    const label = clean(c.label);
    // The press this event continues (typing, a choice, a drag), if it is still the latest step.
    // Each frame tracks its own last press, so one from another frame may have come in between.
    const press = clicked && clicked.frame === frame && clicked.step === prev ? prev : null;
    if (c.kind === 'type') {
      // Typing right after clicking the field reuses that click's step; otherwise it gets its own.
      if (c.first) typing = (c.merge && press) || await addStep(page, frame, c, '');
      if (!typing) return;
      const value = clean(c.value), field = clean(c.field);
      if (c.first) log(typing, 'typing' + (field ? ` in "${field}"` : ''));
      caption(typing, (c.secret ? 'Type the password' : value ? `Type "${value}"` : 'Clear the text') +
        (field ? ` in "${field}"` : '') + (c.enter ? ', then press Enter' : ''));
      return saveSoon();
    }
    typing = null;
    if (c.kind === 'dbl') {
      if (prev) { caption(prev, prev.hint.replace(/^Click/, 'Double-click')); log(prev, prev.hint); }
    } else if (c.kind === 'choose') {
      // Reuses the click that opened the list; a choice made by keyboard gets its own step.
      const step = (c.merge && press) || await addStep(page, frame, c, '');
      const field = clean(c.field);
      caption(step, `Choose "${clean(c.value)}"` + (field ? ` in "${field}"` : ''));
      log(step, step.hint);
    } else if (c.kind === 'drag') {
      // The press that started the drag is already a step; the release becomes the next one.
      if (press) { caption(press, press.hint.replace(/^(Double-click|Click)/, 'Drag')); log(press, press.hint); }
    } else if (c.kind === 'drop') {
      await addStep(page, frame, c, label ? `Drop it on "${label}"` : 'Drop it here');
    } else {
      clicked = { frame, step: await addStep(page, frame, c, label ? `Click "${label}"` : 'Click the highlighted area') };
    }
    save();
  };

  const watch = async (page) => {
    shots.set(page, []);
    while (!page.isClosed() && !stopped) {
      try {
        if (await page.evaluate(() => document.visibilityState === 'visible')) {
          const buf = await page.screenshot(SHOT_OPTS);
          const list = shots.get(page);
          list.push({ buf, done: Date.now() });
          lastShot = buf;
          if (list.length > 4) list.shift();
        }
      } catch { /* page navigating or closing */ }
      await sleep(SHOT_EVERY_MS);
    }
    shots.delete(page);
  };

  await context.exposeBinding('__tutEvent', ({ page, frame }, c) => {
    if (stopped) return;
    queue = queue.then(() => onEvent(page, frame, c)).catch((e) => console.error('  step lost:', e.message));
  });
  await context.addInitScript(installListener);
  context.pages().forEach(watch);
  context.on('page', watch);
  // Call once when recording stops: adds the screen after the last action as a closing step.
  const finish = async () => {
    stopped = true;
    await queue;
    if (project.steps.length && lastShot) {
      project.steps.push({ title: 'Result', hint: 'Result', guidance: '',
        imgData: 'data:image/png;base64,' + lastShot.toString('base64'), hotspots: [] });
    }
    if (project.steps.length) save(); // also flushes a pending typing caption
    return project;
  };
  return { finish };
}

// only: names of the installed modules to show (default: all of them).
export function startJamoviServer(only) {
  // Not JAMOVI_HOME: the server reads that name itself, as its own root folder.
  const macos = path.join(process.env.JAMOVI_APP || '/Applications/jamovi.app', 'Contents', 'MacOS');
  const conf = fs.readFileSync(path.join(macos, '..', 'Resources', 'env.conf'), 'utf8');
  const env = { ...process.env };
  for (const line of conf.split('\n')) {
    const m = line.match(/^([A-Z_]+)=(.*)$/);
    if (m && m[1] !== 'JAMOVI_SERVER_CMD') env[m[1]] = m[2];
  }
  // A throwaway profile: jamovi's menu lists the recent files and the Documents folder of
  // whoever records, and the recording is published. Installed modules are linked in, and
  // the Open panel starts in an empty folder.
  const modules = path.join(os.homedir(), 'Library', 'Application Support', 'jamovi', 'modules');
  env.HOME = fs.mkdtempSync(path.join(os.tmpdir(), 'tutrec-home-'));
  const profile = path.join(env.HOME, 'Library', 'Application Support', 'jamovi');
  fs.mkdirSync(profile, { recursive: true });
  const docs = path.join(env.HOME, 'Documents');
  fs.mkdirSync(docs);
  fs.writeFileSync(path.join(profile, 'settings.json'), JSON.stringify({ main: { mainWorkingDir: docs } }));
  if (only) {
    fs.mkdirSync(path.join(profile, 'modules'));
    for (const m of only) fs.symlinkSync(path.join(modules, m), path.join(profile, 'modules', m));
  } else if (fs.existsSync(modules)) fs.symlinkSync(modules, path.join(profile, 'modules'));
  // --stdin-slave: the server exits when this process (its stdin) goes away.
  const server = spawn('./python', ['-u', '-m', 'jamovi.server', '0', '--stdin-slave'],
    { cwd: macos, env, stdio: ['pipe', 'pipe', 'pipe'] });
  return new Promise((resolve, reject) => {
    let out = '';
    const onData = (d) => {
      out += d;
      const m = out.match(/ports: (\d+).*access_key: (\w+)/);
      if (m) resolve({ server, url: `http://127.0.0.1:${m[1]}/?access_key=${m[2]}` });
    };
    server.stdout.on('data', onData);
    server.stderr.on('data', onData);
    server.on('error', reject);
    server.on('exit', (code) => reject(new Error(`jamovi server exited (${code}):\n${out}`)));
  });
}

async function record(name, url) {
  if (!/^[\w-]+$/.test(name || '')) throw new Error('usage: record.mjs <name> [--url <jamovi url>]   (name: letters, digits, - and _)');
  const repo = path.resolve(path.dirname(fileURLToPath(import.meta.url)), '..', '..');
  const outFile = path.join(repo, 'tutorials', 'interactive', name, 'project.json');
  if (fs.existsSync(outFile)) throw new Error(`${outFile} already exists; delete it or pick another name`);

  let server;
  if (!url) ({ server, url } = await startJamoviServer());
  const browser = await chromium.launch({ headless: false, channel: 'chrome', handleSIGINT: false });
  const context = await browser.newContext({ viewport: VIEWPORT });
  const rec = await attach(context, outFile, name);
  const page = await context.newPage();
  await page.goto(url);
  console.log('Recording. Use bundled example data only. Close the window (or Ctrl+C) to stop.');

  await new Promise((done) => {
    const check = () => { if (context.pages().length === 0) done(); };
    context.on('page', (p) => p.on('close', check));
    page.on('close', check);
    browser.on('disconnected', done);
    process.on('SIGINT', done);
  });
  const project = await rec.finish();
  await browser.close().catch(() => {});
  server?.kill();
  if (!project.steps.length) { console.log('\nNo clicks recorded; nothing written.'); return; }
  console.log(`\n${project.steps.length} steps -> ${outFile}`);
  console.log('Next: open development-scripts/jamovi_tutorial_builder_static_app.html, Import this file, edit, Export tutorial.html');
}

// Smallest check of each recorded gesture: click inside a frame (rectangle -> percent, frame
// offset), double-click, typing, a password field, a pointer drag, dropdown choices, and a native drag.
async function selftest() {
  const out = path.join(fs.mkdtempSync(path.join(os.tmpdir(), 'tutrec-')), 'project.json');
  const browser = await chromium.launch({ channel: 'chrome' });
  const context = await browser.newContext({ viewport: VIEWPORT });
  const rec = await attach(context, out, 'selftest');
  const page = await context.newPage();
  const box = (id, x, y, w, h) => `id="${id}" style="position:absolute;left:${x}px;top:${y}px;width:${w}px;height:${h}px;box-sizing:border-box"`;
  // goto, not setContent: setContent rewrites the document in place, which drops window listeners.
  await page.goto('data:text/html,' + encodeURIComponent(`<body style="margin:0"><iframe style="position:absolute;left:200px;top:100px;width:400px;height:300px;border:0"
    srcdoc="<body style='margin:0'><button style='position:absolute;left:30px;top:20px;width:100px;height:40px'>Go</button>"></iframe>
    <input aria-label="Name" ${box('name', 700, 100, 200, 30)}><input type="password" aria-label="Secret" ${box('pw', 700, 200, 200, 30)}>
    <div draggable="true" ondragstart="event.preventDefault()" ${box('src', 700, 300, 100, 40)}>Item</div><span id="cap">Basket</span><div aria-labelledby="cap" ${box('dst', 1000, 500, 160, 100)}><div tabindex="0" style="height:100%">Old</div></div>
    <select aria-label="Size" ${box('size', 100, 500, 120, 30)}><option>Small<option>Large</select>
    <select ${box('plain', 100, 600, 120, 30)}><option>One<option>Two</select>
    <div draggable="true" ${box('card', 400, 500, 100, 40)}>Card</div>
    <div aria-label="Bin" ondragover="event.preventDefault()" ondrop="event.preventDefault()" ${box('bin', 400, 620, 160, 100)}>Empty</div>`));
  await page.frameLocator('iframe').locator('button').waitFor();
  const pause = () => sleep(800); // longer than the double-click window, and lets a screenshot land
  await pause();
  await page.mouse.click(280, 140); await pause();    // centre of the framed button, page coordinates
  await page.mouse.dblclick(280, 140); await pause();
  await page.mouse.click(800, 115); await page.keyboard.type('abc'); await page.keyboard.press('Enter'); await pause();
  await page.keyboard.type('d'); await pause();        // same field after Enter: a step of its own
  await page.mouse.click(800, 215); await page.keyboard.type('hunter2'); await pause();
  await page.mouse.move(750, 320); await page.mouse.down(); // the page cancels dragstart: a pointer drag
  await page.mouse.move(900, 400, { steps: 5 }); await page.mouse.move(1080, 550, { steps: 5 });
  await page.mouse.up(); await pause();
  // selectOption() stands in for picking from the open list, which cannot be driven.
  await page.mouse.click(160, 515); await page.selectOption('#size', 'Large'); await page.keyboard.press('Escape'); await pause();
  // Open and dismiss a list, click in another frame, then choose by keyboard: a step of its own.
  await page.mouse.click(160, 615); await page.keyboard.press('Escape'); await pause();
  await page.mouse.click(280, 140); await pause();
  await page.selectOption('#plain', 'Two'); await pause();
  await page.mouse.move(450, 520); await page.mouse.down();   // draggable="true": the browser's own drag
  await page.mouse.move(460, 600, { steps: 5 }); await page.mouse.move(480, 670, { steps: 5 });
  await page.mouse.up(); await pause();
  await rec.finish();
  await page.mouse.click(280, 140); await pause(); // after finish(): not recorded
  await browser.close();
  const raw = fs.readFileSync(out, 'utf8');
  const { steps } = JSON.parse(raw);
  assert.deepEqual(steps.map((s) => s.hint), ['Click "Go"', 'Double-click "Go"',
    'Type "abc" in "Name", then press Enter', 'Type "abcd" in "Name"', 'Type the password in "Secret"',
    'Drag "Item"', 'Drop it on "Basket"', 'Choose "Large" in "Size"',
    'Click the highlighted area', 'Click "Go"', 'Choose "Two"', 'Drag "Card"', 'Drop it on "Bin"', 'Result']);
  assert.deepEqual(steps[0].hotspots[0], { x: 17.969, y: 15, w: 7.813, h: 5, action: 'next', info: '', gotoIndex: 1 });
  assert.deepEqual(steps[6].hotspots[0], { x: 78.125, y: 62.5, w: 12.5, h: 12.5, action: 'next', info: '', gotoIndex: 1 });
  assert.deepEqual(steps[7].hotspots[0], { x: 7.813, y: 62.5, w: 9.375, h: 3.75, action: 'next', info: '', gotoIndex: 1 });
  assert.deepEqual(steps[12].hotspots[0], { x: 31.25, y: 77.5, w: 12.5, h: 12.5, action: 'next', info: '', gotoIndex: 1 });
  assert.ok(!raw.includes('hunter2'), 'a password value is never stored');
  assert.match(steps[0].imgData, /^data:image\/png;base64,iVBOR/);
  assert.deepEqual(steps.at(-1).hotspots, [], 'closing step has no hotspot');
  console.log('selftest ok');
}

if (process.argv[1] === fileURLToPath(import.meta.url)) {
  const args = process.argv.slice(2);
  const i = args.indexOf('--url');
  const url = i >= 0 ? args.splice(i, 2)[1] : undefined;
  (args[0] === '--selftest' ? selftest() : record(args[0], url))
    .catch((e) => { console.error(e.message); process.exit(1); });
}

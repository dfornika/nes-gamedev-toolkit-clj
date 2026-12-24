// Check the hot-swap demo page in headless Chromium, at a phone's size:
// it loads, the game plays by itself, a tap on the swap button swaps the
// faster build in with the score, the hopper's spot and the frame count
// kept, and it swaps back. Saves screenshots along the way.
//
//   npm run demo                         # builds target/demo/public
//   npm install --no-save playwright     # if it isn't there
//   npx playwright install chromium
//   node live/demo/smoke.mjs
//
// Environment: SITE_DIR (default target/demo/public), SHOTS (default
// target/demo/shots), CHROMIUM_PATH (a Chromium of your own).

import http from 'node:http';
import fs from 'node:fs';
import path from 'node:path';
import {chromium} from 'playwright';

const siteDir = path.resolve(process.env.SITE_DIR || 'target/demo/public');
const shotDir = path.resolve(process.env.SHOTS || 'target/demo/shots');
fs.mkdirSync(shotDir, {recursive: true});
const types = {'.html': 'text/html', '.js': 'text/javascript', '.css': 'text/css', '.map': 'application/json'};

const server = http.createServer((req, res) => {
  const urlPath = decodeURIComponent(new URL(req.url, 'http://x').pathname);
  let file = path.join(siteDir, urlPath);
  if (!file.startsWith(siteDir)) { res.writeHead(403).end(); return; }
  if (fs.existsSync(file) && fs.statSync(file).isDirectory()) file = path.join(file, 'index.html');
  fs.readFile(file, (err, data) => {
    if (err) { res.writeHead(404).end(); return; }
    res.writeHead(200, {'Content-Type': types[path.extname(file)] || 'application/octet-stream'}).end(data);
  });
});
await new Promise(resolve => server.listen(0, '127.0.0.1', resolve));
const url = `http://127.0.0.1:${server.address().port}/`;

const problems = [];
const check = (ok, message) => {
  console.log(`${ok ? 'ok  ' : 'FAIL'} ${message}`);
  if (!ok) problems.push(message);
};

const browser = await chromium.launch(process.env.CHROMIUM_PATH ? {executablePath: process.env.CHROMIUM_PATH} : {});
try {
  // about an iPhone 14 or a Pixel 7
  const context = await browser.newContext({
    viewport: {width: 390, height: 844}, deviceScaleFactor: 2, isMobile: true, hasTouch: true,
  });
  const page = await context.newPage();
  page.setDefaultTimeout(20000);
  const errors = [];
  page.on('pageerror', e => errors.push(e.message));
  page.on('console', m => { if (m.type() === 'error') errors.push(m.text()); });

  const text = id => page.textContent('#' + id);
  const num = async id => Number(await text(id));
  const shot = name => page.screenshot({path: path.join(shotDir, name + '.png'), fullPage: true});

  await page.goto(url);
  await page.waitForSelector('body[data-ready="true"]');
  check(true, 'page loaded and both builds made: ' + (await text('loading')));

  // let it play by itself for a while: past the title, into the game
  await page.waitForFunction(() => Number(document.getElementById('frames').textContent) > 360);
  const t0 = Date.now(), f0 = await num('frames');
  await page.waitForTimeout(2000);
  const fps = ((await num('frames')) - f0) / ((Date.now() - t0) / 1000);
  console.log(`     about ${fps.toFixed(0)} frames a second here`);
  await page.waitForSelector('body[data-state="playing"]');
  check((await text('version')) === 'original', 'playing the original build');
  await shot('1-before-swap');

  await page.tap('#swap');
  await page.waitForSelector('body[data-swaps="1"]');
  check((await text('version')) === 'faster, new colours', 'the faster build is in');
  const rows = await page.$$eval('#proof tr', trs => trs.slice(1).map(tr =>
    [...tr.querySelectorAll('th,td')].map(c => c.textContent)));
  for (const [label, before, after] of rows) {
    check(before === after, `${label} kept across the swap: ${before} -> ${after}`);
  }
  check(rows.length === 4, 'four numbers in the before/after panel');
  await shot('2-right-after-swap');
  const scoreAtSwap = await num('score');
  // how often auto-play loses: watch for 6 s and count games over
  let overs = 0, last = 'playing';
  for (let i = 0; i < 24; i++) {
    const st = await page.evaluate(() => document.body.dataset.state);
    if (process.env.DEMO_DEBUG) console.log('     ' + JSON.stringify(await page.evaluate(() => cartridj.demo.debug_info())));
    if (st === 'game-over' && last !== 'game-over') overs++;
    last = st;
    if (i === 11) await shot('3-three-seconds-later');
    await page.waitForTimeout(250);
  }
  console.log(`     auto-play lost ${overs} game(s) in 6 s`);
  console.log(`     score at the swap ${scoreAtSwap}, 6 s later ${await num('score')}`);

  await page.tap('#swap');
  await page.waitForSelector('body[data-swaps="2"]');
  check((await text('version')) === 'original', 'swapped the original back');

  // the touch pad takes over from auto-play
  await page.tap('[data-button="a"]');
  await page.waitForFunction(() => document.getElementById('auto').textContent.startsWith('Auto-play: off'),
                             null, {timeout: 2000}).catch(() => {});
  check((await text('auto')).startsWith('Auto-play: off'), 'a tap on the pad turns auto-play off');

  check(errors.length === 0, 'no errors on the page' + (errors.length ? ': ' + errors.join(' | ') : ''));
} catch (e) {
  check(false, e.message.split('\n')[0]);
  const page = browser.contexts()[0]?.pages()[0];
  if (page) {
    console.log('     body: ' + JSON.stringify(await page.evaluate(() => ({...document.body.dataset}))));
    await page.screenshot({path: path.join(shotDir, 'failed.png')}).catch(() => {});
  }
} finally {
  await browser.close();
  server.close();
}

if (problems.length) {
  console.log(`\n${problems.length} problem(s)`);
  process.exit(1);
}

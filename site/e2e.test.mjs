// E2E tests for the static site (landing page, tutorial, playground) using Playwright.
// Run: node site/e2e.test.mjs
//
// Requires: npm install playwright
// Also requires site/pkg/ to be built:
//   wasm-pack build --target web --no-default-features --features wasm
//   mv pkg site/pkg
//
// The tutorial sweep runs EVERY lesson in the browser and compares against the
// expectation recorded in content/lessons.txt (which scripts/check-site-snippets.mjs
// generated from a native mutsu run cross-checked against raku). Set
// SKIP_LESSON_SWEEP=1 to skip it while iterating locally.

import { chromium } from 'playwright';
import { spawn, spawnSync } from 'child_process';
import { copyFileSync, existsSync, readFileSync, writeFileSync, rmSync } from 'fs';

import { parseCorpus } from './assets/corpus.js';
import landingEn from './content/landing.en.js';
import manualEn from './content/manual.en.js';
import manualJa from './content/manual.ja.js';
import internalsEn from './content/internals.en.js';
import internalsJa from './content/internals.ja.js';
import INSTALL from './content/install.js';

const PORT = 18765;
const BASE = `http://localhost:${PORT}`;
let server;
let browser;
let passed = 0;
let failed = 0;

function assert(condition, message) {
  if (condition) {
    console.log(`  PASS: ${message}`);
    passed++;
  } else {
    console.error(`  FAIL: ${message}`);
    failed++;
  }
}

/** Feed one line to the REPL and return the text it logged (may be ''). */
async function replEval(page, line) {
  const before = await page.locator('#repl-log > div').count();
  const echoesBefore = await page.locator('#repl-log > div.echo').count();
  await page.fill('#repl-input', line);
  await page.press('#repl-input', 'Enter');
  await page.waitForFunction(count =>
    document.querySelectorAll('#repl-log > div.echo').length > count
      && !document.getElementById('repl-input').disabled, echoesBefore);
  const after = await page.locator('#repl-log > div').count();
  if (after <= before + 1) return '';   // echo only: no output (e.g. continuation)
  return (await page.locator('#repl-log > div').last().textContent()).trim();
}

/** Run the playground's editor buffer and return the output pane's text. */
async function runEditor(page, code) {
  await page.fill('#code', code);
  await page.click('#run-btn');
  await page.waitForFunction(() => !document.getElementById('run-btn').disabled,
                             { timeout: 30000 });
  return (await page.textContent('#output')).trim();
}

/** Press a snippet's Run button and return its output text. */
async function runSnippet(page, scope = '') {
  const btn = `${scope} .run-btn`.trim();
  await page.click(btn);
  await page.waitForFunction(
    (sel) => { const b = document.querySelector(sel); return b && !b.disabled; },
    btn, { timeout: 60000 });
  return (await page.locator(`${scope} .output`.trim()).first().textContent()).trim();
}

// Check pkg exists
if (!existsSync('site/pkg/mutsu.js')) {
  console.error('Error: site/pkg/ not found. Build WASM first.');
  process.exit(1);
}

const lessons = parseCorpus(readFileSync('site/content/lessons.txt', 'utf8'));
const highlights = parseCorpus(readFileSync('site/content/highlights.txt', 'utf8'));

// The bench dashboard is generated at deploy time from the bench-data branch.
// Render one here from a synthetic history so its site chrome is covered by the
// same suite as the hand-written pages — it is a page of the site, and it is
// easy to forget when the shared chrome changes.
const BENCH_HTML = 'site/bench-trend.html';
const BENCH_TSV = 'site/.bench-history.e2e.tsv';
const benchRows = [
  'date\tcommit\tbenchmark\tmutsu_median_s\tmutsu_min_s\traku_median_s\tratio_mutsu_over_raku\truns\trunner\trakudo'
    + '\trakupp_median_s\tratio_mutsu_over_rakupp\trakupp',
];
// 24 commits, more than the 10 the robust figures (medians) read:
// - bench-fib halves at commit 12; it loses to rakupp (1.10x) and has no
//   tracking entry;
// - hash-access jitters by 1% around a flat line; it loses
//   to rakupp (1.05x) and is tracked (its entry is the real one in
//   benchmarks/bench-tracking.toml);
// - bench-json-fast is slower than rakupp only because rakupp parses JSON
//   natively, which its note says: that is not a loss;
// - the runner's rakudo moves from 2026.07 to 2026.11 at commit 20, and every
//   rakudo ratio steps from a loss (1.30x / 1.20x) to a win (0.80x / 0.70x)
//   there without mutsu changing: the ten-commit median must read only the
//   four commits since, or every card would claim a loss against rakudo.
const benchSpecs = [
  ['bench-fib', (i) => (i < 12 ? 0.2 : 0.1), '1.10'],
  ['hash-access', (i) => 0.04 * (i % 2 ? 1.01 : 0.99), '1.05'],
  ['bench-json-fast', (i) => 0.1 * (1 + i / 50), '1.10'],
];
for (let i = 0; i < 24; i++) {
  const sha = `${i}`.padStart(2, '0').repeat(20);
  const day = String(1 + i).padStart(2, '0');
  for (const [name, secs, ratioPp] of benchSpecs) {
    const t = secs(i).toFixed(4);
    // The first commits predate the rakupp columns, as on bench-data: their
    // rows have ten fields, not thirteen.
    const pp = i < 3 ? '' : `\t0.2000\t${ratioPp}\tRaku++ 5.0.1 (2026-09-29) x86_64-linux`;
    const rk = `Welcome to Rakudo™ v${i < 20 ? '2026.07' : '2026.11'}.`;
    const [r, rj] = i < 20 ? ['1.30', '1.20'] : ['0.80', '0.70'];
    benchRows.push(`2026-07-${day}T00:00:00Z\t${sha}\t${name}\t${t}\t${t}\t0.3000\t${r}\t7\tci\t${rk}${pp}`);
    benchRows.push(`2026-07-${day}T00:00:00Z\t${sha}\t${name}+jit\t${t}\t${t}\t0.3000\t${rj}\t7\tci\t${rk}${pp}`);
     // bench-fib also has a section series (its in-process time, startup excluded)
    // that starts at commit 8: its card headlines it, the whole-script series
    // above stays as the secondary one, and no separate @section card appears.
    // Its rakudo ratios step at the rakudo change like every other series, so
    // the headline reads the same win-vs-rakudo / loss-vs-rakupp standing.
    if (name === 'bench-fib' && i >= 8) {
      for (const [lane, ratio] of [['', r], ['+jit', rj]]) {
        benchRows.push(`2026-07-${day}T00:00:00Z\t${sha}\t${name}@section${lane}\t0.0500\t0.0500\t0.0400\t${ratio}\t7\tci\t${rk}${pp}`);
      }
    }
  }
}
writeFileSync(BENCH_TSV, benchRows.join('\n') + '\n');
const rendered = spawnSync('python3', ['scripts/bench-visualize.py', '--standalone',
                                       '--site-chrome', BENCH_TSV, '-o', BENCH_HTML],
                           { encoding: 'utf8' });
if (rendered.status !== 0) {
  console.error('Error: could not render the bench dashboard:', rendered.stderr);
  process.exit(1);
}

// The ecosystem parity chart is copied out of the ledger at deploy time
// (pages.yml), and the manifest's `has_chart` is what makes the page ask for it.
// Stage it the same way here so that wiring is exercised rather than 404ing --
// when this checkout has a ledger (`scripts/ecosystem-ledger.sh pull`; the
// chart lives on the `ecosystem-data` branch, not on main).
const ECO_CHART = 'site/history.svg';
const ECO_CHART_STAGED = !existsSync(ECO_CHART) && existsSync('ecosystem/history.svg');
if (ECO_CHART_STAGED) copyFileSync('ecosystem/history.svg', ECO_CHART);

// Start HTTP server
server = spawn('python3', ['-m', 'http.server', String(PORT), '-d', 'site'], {
  stdio: ['ignore', 'pipe', 'pipe'],
});
await new Promise(r => setTimeout(r, 1500));

try {
  browser = await chromium.launch();
  const page = await browser.newPage();

  const errors = [];
  page.on('pageerror', err => errors.push(err.message));

  // Every generated data file under content/ must be fetched through
  // assets/data.js, which revalidates rather than accept a copy cached under
  // GitHub Pages' fixed max-age=600 — those files are regenerated at deploy
  // time while the page reading them is not. Collected across the whole run and
  // asserted at the end, once every page has been visited. Module imports of
  // content/*.js are source, not measurements, and are exempt by design.
  const dataReqs = new Map();
  page.on('request', (req) => {
    const m = /\/content\/([^?]*\.(?:json|txt))$/.exec(req.url());
    if (m) dataReqs.set(m[1], req);
  });

  /* =============================================================== *
   * Landing page
   * =============================================================== */

  console.log('Test: landing page');
  await page.goto(`${BASE}/index.html?lang=en`, { waitUntil: 'networkidle' });
  await page.waitForFunction(() => document.body.dataset.ready === '1', { timeout: 30000 });

  assert((await page.textContent('#hero-title')).length > 0, 'the hero has a title');
  assert(await page.locator('#why-cards .card').count() === highlights.length,
         `every highlight snippet has a card (${highlights.length})`);
  assert(await page.locator('#feature-cards .card').count() === landingEn.features.cards.length,
         `every feature has a card (${landingEn.features.cards.length})`);
  assert(await page.locator('#stat-row .stat').count() === 3,
         'the headline numbers are shown');
  assert(/^\d+(\.\d+)?%$/.test((await page.textContent('#stat-row .stat-value')).trim()),
         'the roast figure renders as a percentage');
  assert(await page.locator('.site-nav .nav-links a').count() >= 4, 'the nav lists the pages');
  assert((await page.textContent('.site-footer')).includes('Raku/doc'),
         'the footer credits the official Raku documentation');

  console.log('Test: install recipes');
  assert(await page.locator('#install-tabs button').count() === INSTALL.length,
         `every install recipe has a tab (${INSTALL.length})`);
  const firstRecipe = (await page.textContent('#install-panels pre')).trim();
  assert(firstRecipe === INSTALL[0].code.trim(),
         `the ${INSTALL[0].id} recipe is shown first`);
  await page.click(`#install-tabs button:nth-child(${INSTALL.length})`);
  assert((await page.textContent('#install-panels pre')).trim()
           === INSTALL[INSTALL.length - 1].code.trim(),
         'picking another tab swaps in its recipe');
  await page.click('#install-tabs button:nth-child(1)');

  console.log('Test: landing page language switch');
  const enTitle = await page.textContent('#hero-title');
  await page.click('.lang-switch button[data-lang="ja"]');
  const jaTitle = await page.textContent('#hero-title');
  assert(enTitle !== jaTitle, 'switching to Japanese re-renders the hero');
  assert((await page.textContent('.site-footer')).includes('Artistic License 2.0'),
         'the Japanese footer keeps the licence credit');
  assert(new URL(page.url()).searchParams.get('lang') === 'ja',
         'the language lands in the URL so links stay shareable');
  await page.click('.lang-switch button[data-lang="en"]');
  assert(await page.textContent('#hero-title') === enTitle, 'switching back restores English');

  console.log('Test: landing page snippet runs');
  const firstHighlight = highlights[0];
  const cardOut = await runSnippet(page, `#card-${firstHighlight.id}`);
  assert(cardOut === firstHighlight.expect,
         `the "${firstHighlight.key}" card produces its expected output`);
  assert(await page.locator(`#card-${firstHighlight.id} .verdict.ok`).count() === 1,
         'a matching run is marked as matching');

  /* =============================================================== *
   * Benchmark dashboard — a generated page, but still a page of the site
   * =============================================================== */

  console.log('Test: benchmark dashboard wears the site chrome');
  await page.goto(`${BASE}/bench-trend.html?lang=en`, { waitUntil: 'networkidle' });
  await page.waitForFunction(() => document.querySelector('.site-nav a') !== null,
                             { timeout: 15000 });
  assert(await page.locator('.site-nav .nav-links a').count() >= 4,
         'it has the shared navigation');
  assert(await page.textContent('.site-nav a[aria-current="page"]') === 'Benchmarks',
         'with itself marked as the current page');
  assert((await page.textContent('.site-footer')).includes('Raku/doc'),
         'and the shared footer credit');
  assert(await page.locator('.lang-switch button').count() === 2,
         'and the language switch');
  assert(await page.locator('.bench-card svg').count() === 3,
         'the charts still render (one per benchmark)');
  // The last-updated stamp shows JST and UTC, the language's zone first, and follows
  // the language switch without a reload.
  assert((await page.textContent('#updated')) === 'updated 2026-07-24 00:00 UTC (09:00 JST)',
         'the English last-updated stamp is UTC first, with JST beside it');
  await page.click('.lang-switch button[data-lang="ja"]');
  assert((await page.textContent('#updated')) === '更新 2026-07-24 09:00 JST (00:00 UTC)',
         'the Japanese last-updated stamp is JST first, with UTC beside it');
  await page.click('.lang-switch button[data-lang="en"]');
  assert((await page.textContent('#updated')) === 'updated 2026-07-24 00:00 UTC (09:00 JST)',
         'and switching back restores the English order');
  // A benchmark's `@section` series is its card's headline, not a card of its own.
  const secCard = page.locator('.bench-card[data-name="bench-fib"]');
  assert(await page.locator('.bench-card[data-name="bench-fib@section"]').count() === 0
         && (await secCard.locator('.headline-tag').textContent()) === 'section'
         && (await secCard.locator('.standing .wholeline').count()) === 1
         && (await secCard.locator('.sectionfrom').count()) === 1,
         'a section series is the headline of its benchmark\'s card, with the whole-script ratios secondary and its start marked');
  // The vs rakupp ratio is on every card whatever the metric, so the card whose
  // ratio rakupp wins by parsing JSON natively carries that note throughout.
  assert(await page.locator('.bench-note').count() === 1
         && await page.locator('.bench-card[data-name="bench-json-fast"] .bench-note').count() === 1,
         'only the card whose shown ratio has a caveat carries a note');

  // Where mutsu loses is marked in the ordinary cards, quietly: the losing
  // ratio in red, the tracking issues as small links.
  console.log('Test: benchmark dashboard marks the ratios mutsu loses');
  assert(await page.locator('#losing').count() === 0,
         'there is no separate losers section');
  const fib = page.locator('.bench-card[data-name="bench-fib"] .standing');
  assert(await fib.locator('.lose').count() === 1 && await fib.locator('.win').count() === 1,
         'a card carries its ratios against both references, the losing one flagged');
  const ha = page.locator('.bench-card[data-name="hash-access"] .standing');
  assert(await ha.locator('a[href$="/issues/10951"]').count() === 1,
         'a losing card links the issue benchmarks/bench-tracking.toml names for it');
  assert(await fib.locator('a').count() === 0,
         'and a losing card with no tracking entry links nothing');
  const json = page.locator('.bench-card[data-name="bench-json-fast"]');
  assert((await json.locator('.bench-note').textContent()).startsWith('rakupp does not run JSON::Fast'),
         'a ratio rakupp wins by parsing JSON natively is explained by its note');
  assert(await json.locator('.standing .lose').count() === 0
         && await json.locator('.standing a').count() === 0,
         'and is neither flagged nor linked as a loss');
  // The reference versions behind the ratios: named at the top, marked on the
  // ratio charts where they change, and never read across by a median.
  console.log('Test: benchmark dashboard shows the reference versions');
  assert(await page.textContent('#refs') === 'vs Rakudo 2026.11 · Raku++ v5.0.1',
         'the header names the rakudo and rakupp the current ratios are measured against');
  assert(await fib.locator('.win').textContent() === '0.70×'
         && (await fib.locator('.since').textContent()).trim() === 'n=4',
         'a ratio median reads only the commits since the latest rakudo change, and says how few');
  // The headline ratio's own span, not the whole-script line's (which names it too).
  assert((await fib.locator(':scope > span[title*="against Rakudo 2026.11"]').count()) === 1,
         'and its tooltip names the version it is measured against');
  assert(await page.locator('.bench-card line.refchange').count() === 0
         && await page.locator('#legendRef.hidden').count() === 1,
         'the seconds charts carry no reference-version marker');
  // Run-to-run motion on the CI runners is instance noise, so the page shows
  // no change figure at all -- neither a single-commit delta nor a trend.
  assert(await page.locator('.bench-card .chip').count() === 0
         && !(await page.textContent('body')).includes('Δ latest'),
         'no change-since-earlier figure is presented anywhere');

  await page.click('#view button[data-v="table"]');
  assert(await page.locator('#tableWrap tbody tr').count() === 3,
         'and the table view still works');
  assert(await page.locator('#tableWrap th[data-k="trend"]').count() === 0
         && await page.locator('#tableWrap tbody td.lose').count() === 2,
         'with no trend column and the losing ratios flagged');

  // The controls are the page's whole state, so a link has to carry them --
  // otherwise "look at the instruction counts over the last 1000 commits" cannot
  // be sent to anyone, and a reload silently discards it.
  console.log('Test: benchmark dashboard state lands in the URL');
  assert(new URL(page.url()).hash === '#view=table',
         'switching to the table view records it in the hash');
  await page.click('#window button[data-v="1000"]');
  assert(new URL(page.url()).hash === '#window=1000&view=table',
         'and so does the commit window');
  await page.click('#view button[data-v="charts"]');
  assert(new URL(page.url()).hash === '#window=1000',
         'a control back at its default drops out of the hash again');
  await page.click('#yaxis button[data-v="zero"]');
  assert(new URL(page.url()).hash === '#window=1000&y=zero',
         'the y-axis origin is recorded too');
  assert(await page.evaluate(() =>
    [...document.querySelectorAll('.bench-card svg')].every(svg =>
      svg.querySelectorAll('text.axis')[1].textContent.startsWith('0'))),
    'and every chart\'s axis then starts at zero');
  await page.click('#window button[data-v="300"]');
  await page.click('#yaxis button[data-v="fit"]');
  assert(new URL(page.url()).hash === '',
         'the 300-commit window and the fitted axis are the defaults');

  await page.goto(`${BASE}/bench-trend.html?lang=en#metric=ratio&view=table&sort=jit&dir=desc`,
                  { waitUntil: 'networkidle' });
  assert(await page.getAttribute('#view button[data-v="table"]', 'aria-pressed') === 'true',
         'reopening such a link restores the view');
  assert(await page.getAttribute('#metric button[data-v="ratio"]', 'aria-pressed') === 'true',
         'and the metric');
  assert(await page.locator('#legendRef.hidden').count() === 1,
         'the table view shows no marker legend');
  assert(await page.locator('#tableWrap tbody tr').count() === 3,
         'with the table actually rendered');
  assert((await page.textContent('#tableWrap th[data-k="jit"]')).includes('↓'),
         'and the table sorted the way the link asked');

  await page.goto(`${BASE}/bench-trend.html?lang=en#view=table&sort=pp&dir=desc`,
                  { waitUntil: 'networkidle' });
  assert(await page.textContent('#tableWrap tbody tr:first-child td:first-child') === 'bench-fib',
         'the table sorts by the ratio vs rakupp, worst first');
  // A fresh load, not a same-document hash change (which re-renders on a later
  // `hashchange` this assertion would race).
  await page.goto('about:blank');
  await page.goto(`${BASE}/bench-trend.html?lang=en#view=table&sort=dpct`,
                  { waitUntil: 'networkidle' });
  assert(new URL(page.url()).hash === '#view=table',
         'an old link sorted by the retired single-commit delta falls back to the name');

  await page.goto(`${BASE}/bench-trend.html?lang=en#metric=ratio&window=1000`,
                  { waitUntil: 'networkidle' });
  assert(await page.locator('.bench-card line.refchange').count() === 3,
         'a reopened link to the rakudo ratio marks the rakudo change on every chart');
  assert((await page.textContent('.bench-card line.refchange title'))
           .startsWith('Rakudo 2026.07 → Rakudo 2026.11'),
         'and the marker names the two versions');
  assert(await page.locator('#legendRef:not(.hidden)').count() === 1,
         'with the marker in the legend');
  assert(await page.evaluate(() =>
    [...document.querySelectorAll('.bench-card .now')].every(n => n.textContent.startsWith('0.70'))),
    'and each card\'s big ratio is the median since the change, not across it');

  // Ratios are read on the JIT-on series only: a ratio chart draws no JIT-off
  // line (and the legend drops its swatch), the seconds chart draws both.
  assert(await page.locator('.bench-card svg path.serie.base').count() === 0
         && await page.locator('.bench-card svg path.serie.jit').count() >= 3
         && await page.locator('#legendBase.hidden').count() === 1,
         'a ratio chart draws the JIT-on series only');
  await page.goto(`${BASE}/bench-trend.html?lang=en#metric=seconds`, { waitUntil: 'networkidle' });
  assert(await page.locator('.bench-card svg path.serie.base').count() >= 3
         && await page.locator('#legendBase:not(.hidden)').count() === 1,
         'the seconds chart still draws the JIT-off series as mutsu\'s own baseline');

  // Each ratio tab emphasizes only its own reference: the rakudo tab shows no
  // rakupp ratio and none of the rakupp notes, and the rakupp tab the reverse.
  await page.goto(`${BASE}/bench-trend.html?lang=en#metric=ratio`, { waitUntil: 'networkidle' });
  assert(await page.locator('.bench-card .standing', { hasText: 'vs rakupp' }).count() === 0
         && await page.locator('.bench-note').count() === 0,
         'the rakudo tab shows no rakupp ratio and no rakupp note');
  await page.goto(`${BASE}/bench-trend.html?lang=en#metric=ratiopp`, { waitUntil: 'networkidle' });
  assert(await page.locator('.bench-card .standing', { hasText: 'vs rakudo' }).count() === 0,
         'the rakupp tab shows no rakudo ratio');
  await page.goto(`${BASE}/bench-trend.html?lang=en#metric=ratiopp`,
                  { waitUntil: 'networkidle' });
  assert(await page.getAttribute('#metric button[data-v="ratiopp"]', 'aria-pressed') === 'true',
         'the rakupp ratio is offered once the history has a rakupp column');
  assert(await page.evaluate(() =>
    [...document.querySelectorAll('.bench-card text.axis')].some(t => t.textContent === 'rakupp')),
    'and its reference line is labelled rakupp');
  assert(await page.locator('.bench-card line.refchange').count() === 0,
         'a reference that never changed version draws no marker');
  // rakupp answers JSON::Fast::from-json natively, so the JSON rows' rakupp
  // ratio carries a caveat on that card -- and only on that card.
  assert(await page.locator('.bench-card[data-name="bench-json-fast"] .bench-note').count() === 1
         && await page.locator('.bench-note').count() === 1,
         'the JSON::Fast card notes that rakupp parses JSON natively');

  // A link to a metric this history cannot show (no deterministic series here)
  // must fall back rather than render an empty page -- and say so in the URL.
  await page.goto(`${BASE}/bench-trend.html?lang=en#metric=instr`,
                  { waitUntil: 'networkidle' });
  assert(await page.getAttribute('#metric button[data-v="seconds"]', 'aria-pressed') === 'true',
         'an impossible metric falls back to seconds');
  assert(new URL(page.url()).hash === '',
         'and the hash is rewritten to the state actually on screen');

  await page.goto(`${BASE}/bench-trend.html?lang=en`, { waitUntil: 'networkidle' });
  assert(await page.evaluate(() =>
    getComputedStyle(document.body).backgroundImage.includes('gradient')),
    'it uses the site background rather than its own');
  assert(await page.evaluate(() =>
    document.documentElement.scrollWidth <= document.documentElement.clientWidth),
    'and does not scroll sideways');

  /* =============================================================== *
   * Batteries — the bundled-library listing (no WASM needed)
   * =============================================================== */

  console.log('Test: batteries page lists the bundled libraries');
  const battManifest = JSON.parse(readFileSync('site/content/batteries.json', 'utf8'));
  await page.goto(`${BASE}/batteries.html?lang=en`, { waitUntil: 'networkidle' });
  await page.waitForFunction(() => document.body.dataset.ready === '1', { timeout: 15000 });

  assert(await page.locator('.site-nav .nav-links a').count() >= 5,
         'the nav now includes the batteries page');
  assert(await page.textContent('.site-nav a[aria-current="page"]') === 'Bundled Libraries',
         'with itself marked as the current page');
  assert(await page.locator('.bat-card').count() === battManifest.libraries.length,
         `every bundled library has a card (${battManifest.libraries.length})`);
  assert((await page.locator('.bat-card h2').first().textContent()).trim()
           === battManifest.libraries[0].name,
         'the first card names the first bundled library');
  assert(await page.locator('.bat-card .bat-chip-license').first().textContent()
           === battManifest.libraries[0].license,
         'the license is shown as a chip');
  assert(await page.locator('.bat-card .bat-mod').count() > 0,
         'the provided modules are listed');

  console.log('Test: batteries README renders from Markdown');
  // Pick a library whose README actually carries an example, rather than
  // whichever happens to sort first: bundling a new library reorders the cards,
  // and some upstream READMEs are a title and two lines. Both code-block styles
  // count -- older dists (DateTime::Parse) indent their Synopsis instead of
  // fencing it.
  const readmeIdx = battManifest.libraries.findIndex(
    (lib) => /^```/m.test(lib.readme ?? '') || /^(?: {4}|\t)\S/m.test(lib.readme ?? ''));
  assert(readmeIdx >= 0, 'at least one bundled README carries a code example');
  const details = page.locator('.bat-readme').nth(readmeIdx);
  await details.locator('summary').click();
  assert(await details.locator('.bat-readme-body h2, .bat-readme-body h3').count() > 0,
         'the README renders headings');
  assert(await details.locator('.bat-readme-body pre code').count() > 0,
         'the README renders code blocks');
  assert(await details.locator('.bat-readme-body img').count() === 0,
         'badge images are stripped, not rendered');
  assert(await page.evaluate(() =>
    document.documentElement.scrollWidth <= document.documentElement.clientWidth),
    'the batteries page does not scroll sideways');

  console.log('Test: batteries page language switch');
  const battEnTitle = await page.textContent('#page-title');
  await page.click('.lang-switch button[data-lang="ja"]');
  assert(await page.textContent('#page-title') !== battEnTitle,
         'switching to Japanese re-renders the heading');
  assert(await page.locator('.bat-card').count() === battManifest.libraries.length,
         'and the library cards survive the re-render');
  await page.click('.lang-switch button[data-lang="en"]');

  /* =============================================================== *
   * Ecosystem — "does my module work on mutsu?" (no WASM needed)
   * =============================================================== */

  console.log('Test: ecosystem page lists the measured distributions');
  const ecoManifest = JSON.parse(readFileSync('site/content/ecosystem.json', 'utf8'));
  await page.goto(`${BASE}/ecosystem.html?lang=en`, { waitUntil: 'networkidle' });
  await page.waitForFunction(() => document.body.dataset.ready === '1', { timeout: 15000 });

  assert(await page.textContent('.site-nav a[aria-current="page"]') === 'Ecosystem',
         'the ecosystem page is in the nav and marked current');
  // Every measured distribution gets a row: the table is not capped, so the
  // count printed above it and the rows below it cannot disagree. (A 400-row cap
  // used to hide every green distribution, since the default sort is
  // worst-first.)
  const ecoExpected = ecoManifest.distributions.length;
  assert(await page.locator('table.eco tbody tr.eco-row').count() === ecoExpected,
         `every measured distribution has a row (${ecoExpected})`);
  assert(await page.evaluate(() =>
    document.documentElement.scrollWidth <= document.documentElement.clientWidth),
    'the ecosystem page does not scroll sideways');
  // A ledger older than two days is flagged above the numbers, and only then.
  {
    const m = ecoManifest.measured || {};
    const at = new Date(m.at || m.date || '');
    const days = isNaN(at) ? null : Math.floor((Date.now() - at.getTime()) / 86400000);
    const expectStale = days !== null && days > 2;
    assert(await page.locator('#eco-stale').isVisible() === expectStale,
           `the stale-data banner shows exactly when the ledger is over two days old (${days} days)`);
  }
  assert(await page.locator('#eco-chart').isVisible() === !!ecoManifest.has_chart,
         `the parity chart follows the manifest's has_chart (${!!ecoManifest.has_chart})`);

  if (ecoManifest.distributions.length) {
    console.log('Test: ecosystem search narrows the table');
    const first = ecoManifest.distributions[0].dist;
    // Exactly the rows the filter matches -- not "at most the full count", which
    // a truncating table would also satisfy.
    const ecoMatching = ecoManifest.distributions.filter(
      (d) => d.dist.toLowerCase().includes(first.toLowerCase())).length;
    await page.fill('#eco-search', first);
    await page.waitForFunction(
      (n) => document.querySelectorAll('table.eco tbody tr.eco-row').length === n,
      ecoMatching, { timeout: 5000 });
    const narrowed = await page.locator('table.eco tbody tr.eco-row').count();
    assert(narrowed === ecoMatching && narrowed <= ecoExpected,
           `searching for ${first} narrows the table to ${narrowed} row(s)`);
    assert((await page.textContent('table.eco tbody tr td')).includes(first.split('::')[0]),
           'and the match is the distribution searched for');

    // A filtered view is the thing people send each other ("is JSON::Fast
    // green?", "here are the ones that do not load"), so it has to be a link.
    console.log('Test: ecosystem filters land in the URL');
    assert(new URL(page.url()).hash === '#q=' + encodeURIComponent(first),
           'the search query is recorded in the hash');
    await page.goto(`${BASE}/ecosystem.html?lang=en#q=${encodeURIComponent(first)}`,
                    { waitUntil: 'networkidle' });
    await page.waitForFunction(() => document.body.dataset.ready === '1', { timeout: 15000 });
    assert(await page.inputValue('#eco-search') === first,
           'reopening that link restores the search box');
    assert(await page.locator('table.eco tbody tr.eco-row').count() === ecoMatching,
           'and the rows it narrows to');

    const ecoStatus = ecoManifest.distributions[0].status;
    const ecoStatusRows = ecoManifest.distributions.filter(
      (d) => d.status === ecoStatus).length;
    await page.goto(`${BASE}/ecosystem.html?lang=en#status=${encodeURIComponent(ecoStatus)}`,
                    { waitUntil: 'networkidle' });
    await page.waitForFunction(() => document.body.dataset.ready === '1', { timeout: 15000 });
    assert(await page.inputValue('#eco-status') === ecoStatus,
           'a status link selects that status once the manifest has loaded');
    assert(await page.locator('table.eco tbody tr.eco-row').count() === ecoStatusRows,
           `and shows only its ${ecoStatusRows} distribution(s)`);

    // A status this corpus does not have must not leave the URL describing a
    // filter the page is not applying.
    await page.goto(`${BASE}/ecosystem.html?lang=en#status=no-such-status`,
                    { waitUntil: 'networkidle' });
    await page.waitForFunction(() => document.body.dataset.ready === '1', { timeout: 15000 });
    assert(new URL(page.url()).hash === '',
           'an unknown status is dropped from the hash');
    assert(await page.locator('table.eco tbody tr.eco-row').count() === ecoExpected,
           'and the full table is shown');
  }

  await page.goto(`${BASE}/ecosystem.html?lang=en`, { waitUntil: 'networkidle' });
  await page.waitForFunction(() => document.body.dataset.ready === '1', { timeout: 15000 });

  console.log('Test: ecosystem page language switch');
  const ecoEnTitle = await page.textContent('#page-title');
  await page.click('.lang-switch button[data-lang="ja"]');
  assert(await page.textContent('#page-title') !== ecoEnTitle,
         'switching to Japanese re-renders the heading');
  assert(await page.locator('table.eco tbody tr.eco-row').count() === ecoExpected,
         'and the rows survive the re-render');
  // The measurement time is shown in JST and UTC, the language's zone first;
  // a ledger without `measured.at` shows its day-only date.
  const ecoAt = ecoManifest.measured?.at;
  if (ecoAt) {
    assert(/計測時点: \d{4}-\d\d-\d\d \d\d:\d\d JST \((\d{4}-\d\d-\d\d )?\d\d:\d\d UTC\)/
             .test(await page.textContent('#eco-provenance')),
           'the Japanese measurement time is JST first, with UTC beside it');
  }
  await page.click('.lang-switch button[data-lang="en"]');
  const ecoProv = await page.textContent('#eco-provenance');
  assert(ecoAt
           ? /measured: \d{4}-\d\d-\d\d \d\d:\d\d UTC \((\d{4}-\d\d-\d\d )?\d\d:\d\d JST\)/.test(ecoProv)
           : ecoProv.includes(`measured: ${ecoManifest.measured?.date ?? '?'}`),
         'the English measurement time is UTC first, with JST beside it (or an older ledger\'s bare date)');

  // The REA-only section follows the manifest's `rea` block: hidden without
  // one, and with one it lists exactly its regressions and failing rows. The
  // committed manifest may predate the first REA publish, so the shown case is
  // exercised with a `rea` block injected into the served manifest.
  console.log('Test: ecosystem page REA-only section');
  assert(await page.locator('#rea').isVisible() === !!ecoManifest.rea,
         `the REA section follows the manifest's rea block (${!!ecoManifest.rea})`);
  {
    const rea = {
      generated_at: '2026-12-15T16:30:00+00:00', run_url: 'https://example.invalid/run/1',
      measured: { date: '2026-12-15', mutsu_commit: 'abc12345', mutsu_version: '1.0.0', raku_version: '2026.11' },
      dist_parity: 98.4, file_parity: 99.1, graded: 569, green: 560, fixed: ['Fixed::One'],
      regressions: [{ dist: 'Was::Green', version: '1', status: 'partial', passed: 1, baseline: 2,
                      reason: 'boom', new: true,
                      last_green: { date: '2026-12-14', mutsu_commit: 'def67890' } }],
      failing: [{ dist: 'Was::Green', version: '1', status: 'partial', passed: 1, baseline: 2, reason: 'boom' },
                { dist: 'Never::Green', version: '2', status: 'blocked_load', passed: 0, baseline: 0, reason: 'x' }],
    };
    await page.route('**/content/ecosystem.json', async route => {
      const res = await route.fetch();
      const body = await res.json();
      await route.fulfill({ response: res, json: { ...body, rea } });
    });
    await page.goto(`${BASE}/ecosystem.html?lang=en`, { waitUntil: 'networkidle' });
    await page.waitForFunction(() => document.body.dataset.ready === '1', { timeout: 15000 });
    assert(await page.locator('#rea').isVisible(), 'a manifest with a rea block shows the REA section');
    assert(await page.locator('tr.rea-reg-row').count() === 1, 'one regression row');
    assert((await page.textContent('tr.rea-reg-row')).includes('def67890'),
           'the regression row names its last green commit');
    assert(await page.locator('tr.rea-fail-row').count() === 2, 'one row per failing distribution');
    assert(await page.locator('table.eco tbody tr.eco-row').count() === ecoExpected,
           'the zef table is unchanged by the REA section');
    await page.unroute('**/content/ecosystem.json');
    // Load the page once more unrouted: the cache-mode test at the end reads
    // the last recorded request for each data file, and a routed one carries
    // no Cache-Control of its own.
    await page.goto(`${BASE}/ecosystem.html?lang=en`, { waitUntil: 'networkidle' });
    await page.waitForFunction(() => document.body.dataset.ready === '1', { timeout: 15000 });
  }

  /* =============================================================== *
   * Manual — mutsu's own user documentation (no WASM needed)
   * =============================================================== */

  console.log('Test: manual sections and contents');
  await page.goto(`${BASE}/manual.html?lang=en`, { waitUntil: 'networkidle' });
  await page.waitForFunction(() => document.body.dataset.ready === '1', { timeout: 15000 });

  assert(await page.textContent('.site-nav a[aria-current="page"]') === 'Manual',
         'the nav includes the manual and marks it current');
  assert(await page.locator('.manual-section').count() === manualEn.sections.length,
         `every section renders (${manualEn.sections.length})`);
  assert(await page.locator('.toc .lesson-link').count() === manualEn.sections.length,
         'the contents list one entry per section');
  // The ids are the URL fragments and the contents keys, so the two languages
  // must agree on them or a shared link breaks on a language switch.
  assert(manualJa.sections.map(s => s.id).join() === manualEn.sections.map(s => s.id).join(),
         'the Japanese manual has the same sections, in the same order');
  assert(await page.locator('#modules .opt-table, #modules ol').count() > 0,
         'the module-path section documents the search order');
  assert((await page.textContent('#compat')).includes('roast'),
         'the compatibility section names the spec suite');
  assert(!(await page.textContent('#manual-body')).includes('{roast'),
         'the roast figures are substituted, not left as placeholders');
  assert(await page.evaluate(() =>
    document.documentElement.scrollWidth <= document.documentElement.clientWidth),
    'the manual does not scroll sideways');

  console.log('Test: manual contents track the reader');
  await page.evaluate(() => document.getElementById('modules').scrollIntoView());
  await page.waitForTimeout(200);
  assert(await page.getAttribute('.toc .lesson-link[aria-current="true"]', 'data-section')
           === 'modules',
         'scrolling to a section marks it in the contents');

  console.log('Test: manual language switch');
  await page.click('.lang-switch button[data-lang="ja"]');
  assert(await page.textContent('#manual-title') === manualJa.title,
         'switching to Japanese re-renders the manual');
  assert(await page.locator('.manual-section').count() === manualJa.sections.length,
         'and every section is still there');
  await page.click('.lang-switch button[data-lang="en"]');

  /* =============================================================== *
   * Internals — the hub and its two generated reference pages
   * =============================================================== */

  console.log('Test: internals hub');
  await page.goto(`${BASE}/internals.html?lang=en`, { waitUntil: 'networkidle' });
  await page.waitForFunction(() => document.body.dataset.ready === '1', { timeout: 15000 });
  assert(await page.textContent('.site-nav a[aria-current="page"]') === 'Internals',
         'the nav includes the internals section and marks it current');
  assert(await page.locator('.manual-section').count() === internalsEn.sections.length,
         `every internals section renders (${internalsEn.sections.length})`);
  assert(internalsJa.sections.map(s => s.id).join() === internalsEn.sections.map(s => s.id).join(),
         'the Japanese internals page has the same sections, in the same order');
  assert(await page.locator('#manual-body a[href="opcodes.html"]').count() > 0 &&
         await page.locator('#manual-body a[href="types.html"]').count() > 0,
         'the hub links both generated reference pages');
  assert(await page.evaluate(() =>
    document.documentElement.scrollWidth <= document.documentElement.clientWidth),
    'the internals page does not scroll sideways');
  await page.click('.lang-switch button[data-lang="ja"]');
  assert(await page.textContent('#manual-title') === internalsJa.title,
         'switching to Japanese re-renders the internals page');
  assert(!(await page.textContent('#manual-body')).includes('バイトコード インタプリタ'),
         'Japanese prose is not broken up by source line breaks');
  await page.click('.lang-switch button[data-lang="en"]');

  // The two reference pages render data that scripts/gen-internals-manifest.py
  // generated from the source, so the counts to expect come from those files.
  const opManifest = JSON.parse(readFileSync('site/content/opcodes.json', 'utf8'));
  const typeManifest = JSON.parse(readFileSync('site/content/types.json', 'utf8'));

  console.log('Test: opcode reference lists every opcode');
  await page.goto(`${BASE}/opcodes.html?lang=en`, { waitUntil: 'networkidle' });
  await page.waitForFunction(() => document.body.dataset.ready === '1', { timeout: 15000 });
  assert(await page.locator('.op-card').count() === opManifest.ops.length,
         `one card per opcode (${opManifest.ops.length})`);
  assert(await page.locator('.toc .lesson-link').count() === opManifest.categories.length,
         `the contents list every opcode family (${opManifest.categories.length})`);
  assert((await page.textContent('#op-LoadConst .op-cost')).startsWith('O('),
         'an opcode card shows the Cost line from the dispatch arm');
  assert(await page.evaluate(() =>
    document.documentElement.scrollWidth <= document.documentElement.clientWidth),
    'the opcode page does not scroll sideways');

  console.log('Test: opcode filter lives in the URL');
  await page.fill('#op-search', 'GetLocal');
  const filtered = await page.locator('.op-card').count();
  assert(filtered > 0 && filtered < opManifest.ops.length,
         `the filter narrows the listing (${filtered} cards)`);
  assert(new URL(page.url()).hash === '#q=GetLocal', 'the filter is written to the hash');
  await page.goto(`${BASE}/opcodes.html?lang=en#q=GetLocal`, { waitUntil: 'networkidle' });
  await page.waitForFunction(() => document.body.dataset.ready === '1', { timeout: 15000 });
  assert(await page.locator('.op-card').count() === filtered,
         'a #q= link reopens the same filtered view');
  await page.fill('#op-search', '');
  assert(new URL(page.url()).hash === '', 'clearing the filter leaves a bare URL');

  console.log('Test: values and types page');
  await page.goto(`${BASE}/types.html?lang=en`, { waitUntil: 'networkidle' });
  await page.waitForFunction(() => document.body.dataset.ready === '1', { timeout: 15000 });
  assert(await page.locator('.type-table tbody tr').count() === typeManifest.kinds.length,
         `one row per value kind (${typeManifest.kinds.length})`);
  const catalogued = await page.locator('.type-node a.type-label').count();
  assert(catalogued === typeManifest.types.length,
         `every catalogued built-in type appears once in the tree (${catalogued})`);
  assert(await page.locator('.type-root > li > .type-line .type-label').textContent() === 'Mu',
         'the type tree is rooted at Mu');
  assert(await page.evaluate(() =>
    document.documentElement.scrollWidth <= document.documentElement.clientWidth),
    'the types page does not scroll sideways');

  /* =============================================================== *
   * Tutorial
   * =============================================================== */

  console.log('Test: tutorial page');
  await page.goto(`${BASE}/tutorial.html?lang=en`, { waitUntil: 'networkidle' });
  await page.waitForFunction(() => document.body.dataset.ready === '1', { timeout: 30000 });

  assert(await page.locator('.toc .lesson-link').count() === lessons.length,
         `the table of contents lists every lesson (${lessons.length})`);
  assert(await page.locator('.toc .chapter').count() ===
         new Set(lessons.map(l => l.group)).size, 'chapters are grouped');
  assert(await page.textContent('#lesson-title') !== '', 'the first lesson renders');
  assert(await page.locator('#prev-btn').isDisabled(), 'Previous is disabled on lesson 1');

  console.log('Test: tutorial navigation');
  await page.click('#next-btn');
  assert(new URL(page.url()).hash === `#${lessons[1].key}`,
         'Next moves to the second lesson and records it in the URL');
  const secondTitle = await page.textContent('#lesson-title');
  await page.click('#prev-btn');
  assert(await page.textContent('#lesson-title') !== secondTitle, 'Previous goes back');

  console.log('Test: tutorial deep link');
  const deep = lessons.find(l => l.group === 'regex');
  await page.goto(`${BASE}/tutorial.html?lang=en#${deep.key}`, { waitUntil: 'networkidle' });
  await page.waitForFunction(() => document.body.dataset.ready === '1', { timeout: 30000 });
  assert((await page.inputValue('.editor-wrap textarea')).trim() === deep.code.trim(),
         'a deep link opens that lesson with its code loaded');
  assert(await page.locator('details.expected').count() === 1,
         'the lesson shows its expected output');

  console.log('Test: tutorial language switch keeps your edits');
  await page.fill('.editor-wrap textarea', 'say "mine";');
  const titleBefore = await page.textContent('#lesson-title');
  await page.click('.lang-switch button[data-lang="ja"]');
  assert(await page.textContent('#lesson-title') !== titleBefore,
         'the lesson title switches to Japanese');
  assert(await page.inputValue('.editor-wrap textarea') === 'say "mine";',
         'switching language does not discard what you typed');
  await page.click('.lang-switch button[data-lang="en"]');
  await page.click('.reset-btn');

  console.log('Test: tutorial marks a lesson done when its output matches');
  await runSnippet(page);
  assert(await page.locator('.toc .lesson-link.done').count() >= 1,
         'a matching run marks the lesson done in the table of contents');
  await page.click('#clear-progress');
  assert(await page.locator('.toc .lesson-link.done').count() === 0, 'progress can be cleared');

  console.log('Test: a lesson the WASM build cannot run says so');
  const blocked = lessons.find(l => l.flags.includes('no-browser'));
  if (blocked) {
    await page.evaluate(k => { location.hash = k; }, blocked.key);
    await page.waitForFunction(() => !document.querySelector('.snippet-note').hidden,
                               { timeout: 10000 }).catch(() => {});
    assert(!(await page.locator('.snippet-note').isHidden()),
           `${blocked.key} explains why it cannot run in the browser`);
    assert(await page.locator('.run-btn').isDisabled(), 'and its Run button is disabled');
    assert((await page.textContent('.output')).trim() === blocked.expect,
           'and it shows the output recorded from a native run');
    await page.evaluate(k => { location.hash = k; }, deep.key);
    await page.waitForFunction(() => document.querySelector('.snippet-note').hidden,
                               { timeout: 10000 });
    assert(!(await page.locator('.run-btn').isDisabled()),
           'moving to a runnable lesson re-enables Run');
  }

  console.log('Test: tutorial edits are runnable');
  await page.fill('.editor-wrap textarea', 'say "edited";');
  const editedOut = await runSnippet(page);
  assert(editedOut === 'edited', `an edited lesson runs (got: ${JSON.stringify(editedOut)})`);
  assert(await page.locator('.verdict.differs').count() === 1,
         'output that differs from the expectation says so');
  await page.fill('.editor-wrap textarea', 'loop {}');
  await page.click('.run-btn');
  await page.locator('.stop-btn').click({ timeout: 5000 });
  assert((await page.locator('.output').first().textContent()).trim() === 'Execution stopped.',
         'a tutorial snippet can stop a non-terminating run');
  await page.fill('.editor-wrap textarea', 'say "again";');
  assert(await runSnippet(page) === 'again', 'the snippet runs after Stop');
  await page.click('.reset-btn');
  assert((await page.inputValue('.editor-wrap textarea')).trim() === deep.code.trim(),
         'Reset restores the lesson code');

  /* =============================================================== *
   * Every lesson actually runs in the browser
   * =============================================================== */

  if (!process.env.SKIP_LESSON_SWEEP) {
    const runnable = lessons.filter(l => !l.flags.includes('no-browser'));
    console.log(`Test: all ${runnable.length} browser-runnable lessons produce their expected output`);
    let sweepFailures = 0;
    for (const lesson of runnable) {
      // Navigate by hash rather than reloading: one page load means one WASM
      // instance for the whole sweep instead of ~20 MB recompiled per lesson.
      await page.evaluate(k => { location.hash = k; }, lesson.key);
      await page.waitForFunction(
        (code) => document.querySelector('.editor-wrap textarea').value.trim() === code,
        lesson.code.trim(), { timeout: 10000 });
      const out = await runSnippet(page);
      if (out !== lesson.expect) {
        sweepFailures++;
        console.error(`  ${lesson.key}\n    expected: ${JSON.stringify(lesson.expect)}` +
                      `\n    got:      ${JSON.stringify(out)}`);
      }
    }
    assert(sweepFailures === 0,
           `every lesson matches its recorded output (${sweepFailures} mismatched)`);
  }

  /* =============================================================== *
   * Playground — write a program, run it, read the output
   * =============================================================== */

  console.log('Test: playground WASM initialization');
  await page.goto(`${BASE}/playground.html?lang=en`, { waitUntil: 'networkidle' });
  await page.waitForFunction(() => document.body.dataset.ready === '1', { timeout: 30000 });
  assert(await page.locator('#repl-input').count() === 0,
         'the playground has no REPL prompt — that is a page of its own');
  assert(await page.locator('#repl-cta').count() === 1,
         'and it links to the REPL for people who want a session');

  // --- Test: running the buffer shows what it printed ---
  console.log('Test: playground run');
  assert(await runEditor(page, 'say "hi";') === 'hi', 'Run shows what the program printed');
  assert(await runEditor(page, 'my $x = 1;') === '(no output)',
         'a program that prints nothing says so');

  // --- Test: every run starts from a clean interpreter ---
  console.log('Test: playground runs are isolated');
  await runEditor(page, 'our $shared = 40; say "set";');
  assert(await runEditor(page, 'say $GLOBAL::shared.defined') === 'False',
         'the previous run left nothing behind');

  // The loop runs in a worker: Stop must remain clickable, and the next run
  // must use a fresh WASM instance rather than the terminated one.
  console.log('Test: playground stop and restart');
  await page.fill('#code', 'loop {}');
  await page.click('#run-btn');
  await page.locator('#stop-btn').click({ timeout: 5000 });
  assert((await page.textContent('#output')).trim() === 'Execution stopped.',
         'Stop terminates a non-terminating program without freezing the page');
  assert(await runEditor(page, 'say 42;') === '42',
         'a fresh worker runs the next program after Stop');

  // --- Test: FizzBuzz example button ---
  console.log('Test: FizzBuzz example');
  await page.click('button:has-text("FizzBuzz")');
  await page.click('#run-btn');
  await page.waitForFunction(() => !document.getElementById('run-btn').disabled, { timeout: 30000 });
  const fbLines = (await page.textContent('#output')).trim().split('\n');
  assert(fbLines.length === 20, `FizzBuzz has 20 lines (got: ${fbLines.length})`);
  assert(fbLines[0] === '1', `FizzBuzz line 1 = "1" (got: ${JSON.stringify(fbLines[0])})`);
  assert(fbLines[2] === 'Fizz', `FizzBuzz line 3 = "Fizz"`);
  assert(fbLines[4] === 'Buzz', `FizzBuzz line 5 = "Buzz"`);
  assert(fbLines[14] === 'FizzBuzz', `FizzBuzz line 15 = "FizzBuzz"`);

  // --- Test: Reset code restores the loaded example ---
  console.log('Test: Reset code');
  await page.fill('#code', 'say "mine";');
  await page.click('#reset-btn');
  assert((await page.inputValue('#code')).startsWith('for 1..20'),
         'Reset restores the example that was loaded');

  // --- Test: Ctrl+Enter shortcut ---
  console.log('Test: Ctrl+Enter shortcut');
  await page.fill('#code', 'say 42;');
  await page.press('#code', 'Control+Enter');
  await page.waitForFunction(() => !document.getElementById('run-btn').disabled, { timeout: 30000 });
  assert((await page.textContent('#output')).trim() === '42', 'Ctrl+Enter runs the editor buffer');

  // --- Test: Error handling ---
  console.log('Test: playground error handling');
  const pgErr = await runEditor(page, 'die "oops";');
  assert(pgErr.includes('Error'), `die produces an error message (got: ${JSON.stringify(pgErr)})`);
  assert(await page.locator('#output.error').count() === 1,
         'error output carries the error CSS class');

  // --- Test: syntax highlighting ---
  console.log('Test: syntax highlighting');
  await page.fill('#code', 'my $n = 42;  # comment');
  assert(await page.locator('#highlight .tok-keyword').count() > 0, 'keywords are highlighted');
  assert(await page.locator('#highlight .tok-var').count() > 0, 'variables are highlighted');
  assert(await page.locator('#highlight .tok-number').count() > 0, 'numbers are highlighted');
  assert(await page.locator('#highlight .tok-comment').count() > 0, 'comments are highlighted');
  const highlighted = await page.textContent('#highlight');
  assert(highlighted.includes('my $n = 42;  # comment'),
         'the highlight layer reproduces the source verbatim');
  await page.fill('#code', '<script>alert(1)</script>');
  assert(await page.locator('#highlight script').count() === 0,
         'the highlighter escapes HTML rather than injecting it');

  // --- Test: permalink round-trip ---
  console.log('Test: permalink');
  const shared = 'say "unicode: こんにちは";';
  await page.fill('#code', shared);
  await page.evaluate(() => document.getElementById('share-btn').click());
  await page.waitForFunction(() => location.hash.startsWith('#code=') ||
                                   navigator.clipboard !== undefined, { timeout: 5000 });
  const hash = await page.evaluate(() => {
    // Read the link the button produced, whether it went to the clipboard or
    // the address bar.
    const enc = (text) => {
      const bytes = new TextEncoder().encode(text);
      let bin = ''; for (const b of bytes) bin += String.fromCharCode(b);
      return btoa(bin).replace(/\+/g, '-').replace(/\//g, '_').replace(/=+$/, '');
    };
    return enc(document.getElementById('code').value);
  });
  await page.goto(`${BASE}/playground.html#code=${hash}`, { waitUntil: 'networkidle' });
  await page.waitForFunction(() => document.body.dataset.ready === '1', { timeout: 30000 });
  assert(await page.inputValue('#code') === shared,
         'a permalink restores the code, non-ASCII included');
  const sharedOut = await runEditor(page, await page.inputValue('#code'));
  assert(sharedOut === 'unicode: こんにちは',
         `the restored code runs (got: ${JSON.stringify(sharedOut)})`);

  // --- Test: old index.html permalinks still work ---
  console.log('Test: legacy permalink redirect');
  await page.goto(`${BASE}/index.html#code=${hash}`, { waitUntil: 'networkidle' });
  await page.waitForFunction(() => document.body.dataset.ready === '1', { timeout: 30000 });
  assert(new URL(page.url()).pathname.endsWith('/playground.html'),
         'an old index.html permalink redirects to the playground');
  assert(await page.inputValue('#code') === shared, 'and still carries its code');

  /* =============================================================== *
   * Embeddable Web Component
   * =============================================================== */

  console.log('Test: drop-in mutsu-code component');
  await page.goto(`${BASE}/embed-demo.html`, { waitUntil: 'networkidle' });
  assert((await page.locator('main').textContent()).includes('npm install @tokuhirom/mutsu'),
         'the demo includes npm installation guidance');
  assert(await page.locator('a[aria-current="page"]').textContent() === 'Embed',
         'the embedding guide is linked from the site navigation');
  await page.locator('.lang-switch button[data-lang="ja"]').click();
  assert(await page.locator('#embed-title').textContent() === 'mutsu を Web ページに組み込む',
         'switching to Japanese translates the embedding guide');
  assert((await page.locator('#npm-body').textContent()).includes('WebAssembly バイナリ'),
         'the Japanese view translates the integration instructions');
  await page.locator('.lang-switch button[data-lang="en"]').click();
  const component = page.locator('mutsu-code');
  await component.locator('output').waitFor({ state: 'visible', timeout: 30000 });
  await page.waitForFunction(
    () => document.querySelector('mutsu-code').shadowRoot
      .querySelector('.status').textContent === 'Ready',
    { timeout: 30000 });
  assert((await component.locator('output').textContent()).includes('Hello from an embedded mutsu!'),
         'autorun executes the embedded Raku source');

  await component.locator('textarea').fill('say 6 * 7;');
  await component.locator('.run').click();
  await page.waitForFunction(
    () => !document.querySelector('mutsu-code').shadowRoot.querySelector('.run').disabled);
  assert((await component.locator('output').textContent()).trim() === '42',
         'the Run button evaluates edited source');

  await component.locator('textarea').fill('loop {}');
  await component.locator('.run').click();
  await component.locator('.stop').click({ timeout: 5000 });
  await component.locator('textarea').fill('say 43;');
  await component.locator('.run').click();
  await page.waitForFunction(
    () => !document.querySelector('mutsu-code').shadowRoot.querySelector('.run').disabled);
  assert((await component.locator('output').textContent()).trim() === '43',
         'an embedded example runs after its worker is stopped');

  await component.locator('.reset').click();
  assert((await component.locator('textarea').inputValue()).includes('Hello from an embedded mutsu!'),
         'Reset restores the original source');

  await page.evaluate(() => {
    const el = document.createElement('mutsu-code');
    el.setAttribute('session', '');
    el.textContent = 'my $answer = 42;';
    el.id = 'session-example';
    document.body.appendChild(el);
  });
  const sessionComponent = page.locator('#session-example');
  await page.waitForFunction(
    () => !document.querySelector('#session-example').shadowRoot.querySelector('.run').disabled);
  await sessionComponent.locator('.run').click();
  await page.waitForFunction(
    () => !document.querySelector('#session-example').shadowRoot.querySelector('.run').disabled);
  await sessionComponent.locator('textarea').fill('say $answer;');
  await sessionComponent.locator('.run').click();
  await page.waitForFunction(
    () => !document.querySelector('#session-example').shadowRoot.querySelector('.run').disabled);
  assert((await sessionComponent.locator('output').textContent()).trim() === '42',
         'the session attribute retains declarations between runs');

  /* =============================================================== *
   * REPL — one line at a time, in a session that remembers
   * =============================================================== */

  console.log('Test: REPL WASM initialization');
  await page.goto(`${BASE}/repl.html?lang=en`, { waitUntil: 'networkidle' });
  await page.waitForFunction(() => document.body.dataset.ready === '1', { timeout: 30000 });
  assert(!(await page.isDisabled('#repl-input')), 'the prompt is enabled once WASM is ready');
  assert(await page.locator('#code').count() === 0,
         'the REPL page has no editor — the playground is where programs are written');

  // --- Test: an expression shows its value ---
  console.log('Test: REPL expression value');
  assert(await replEval(page, '1 + 2') === '3', 'bare expression shows its value');
  assert(await replEval(page, 'say "hi"') === 'hi', 'say prints its argument');

  // --- Test: state persists across lines (the whole point of the page) ---
  console.log('Test: REPL session state');
  await replEval(page, 'my $x = 40');
  assert(await replEval(page, '$x + 2') === '42', 'a variable declared earlier is still in scope');
  await replEval(page, 'sub double($n) { $n * 2 }');
  assert(await replEval(page, 'double(21)') === '42', 'a sub declared earlier is callable');
  await replEval(page, 'class Point { has $.x; method twice { $.x * 2 } }');
  assert(await replEval(page, 'Point.new(x => 21).twice') === '42',
         'a class declared earlier can be instantiated');

  // --- Test: multi-line continuation ---
  console.log('Test: multi-line continuation');
  assert(await replEval(page, 'if True {') === '', 'an unbalanced line produces no output');
  assert(await page.textContent('#repl-prompt') === '*',
         'the prompt switches to the continuation marker');
  assert(await replEval(page, '  say "inside" }') === 'inside', 'the buffered block runs once closed');
  assert(await page.textContent('#repl-prompt') === '>', 'the prompt returns to normal');

  // --- Test: history recall ---
  console.log('Test: history');
  await page.press('#repl-input', 'ArrowUp');
  assert((await page.inputValue('#repl-input')).includes('say "inside"'),
         'ArrowUp recalls the previous line');
  await page.press('#repl-input', 'ArrowDown');
  assert(await page.inputValue('#repl-input') === '', 'ArrowDown returns to the fresh line');

  // --- Test: the "Try" chips load a line without running it ---
  console.log('Test: try chips');
  const chip = page.locator('.chip-code').first();
  const chipText = (await chip.textContent()).trim();
  await chip.click();
  assert(await page.inputValue('#repl-input') === chipText,
         'clicking a suggestion puts it in the prompt, ready to be read');
  await page.fill('#repl-input', '');

  // --- Test: Error handling ---
  console.log('Test: REPL error handling');
  const errOut = await replEval(page, 'die "oops"');
  assert(errOut.includes('Error'), `die produces an error message (got: ${JSON.stringify(errOut)})`);
  assert(await page.locator('#repl-log > div.out.error').count() > 0,
         'error output carries the error CSS class');

  // --- Test: Clear screen keeps the session ---
  console.log('Test: Clear screen');
  await page.click('#clear-btn');
  assert(await page.locator('#repl-log > div').count() === 0, 'Clear empties the transcript');
  assert(await replEval(page, '$x') === '40', 'but the session still knows what was declared');

  // --- Test: Reset session ---
  console.log('Test: Reset session');
  await page.click('#reset-btn');
  await page.waitForFunction(() => document.querySelector('#repl-log > div.note')
    ?.textContent.includes('Session reset') && !document.getElementById('repl-input').disabled);
  // An undeclared `$x` is a compile error in Raku, so probe it through EVAL.
  const afterReset = await replEval(page, 'say (try EVAL q[$x]) // "gone"');
  assert(afterReset === 'gone', `reset clears declarations (got: ${JSON.stringify(afterReset)})`);

  // --- Test: the generated data files are never read from a stale cache ---
  // Chromium puts the `cache: 'no-cache'` mode on the wire as
  // `Cache-Control: max-age=0` (cold load included, measured), and a plain
  // fetch sends no cache directive at all — so this fails the moment a page
  // reaches for a generated file with a bare `fetch`.
  console.log('Test: generated data files are revalidated, not read from a cache');
  for (const name of ['ecosystem.json', 'batteries.json', 'stats.json',
                      'opcodes.json', 'types.json',
                      'highlights.txt', 'lessons.txt']) {
    const req = dataReqs.get(name);
    assert(req !== undefined, `some page fetched content/${name}`);
    const cc = req ? (await req.allHeaders())['cache-control'] ?? '' : '';
    assert(/(^|,\s*)(no-cache|max-age=0)(\s*,|$)/.test(cc),
           `content/${name} is fetched with a revalidating cache mode` +
           ` (Cache-Control: ${JSON.stringify(cc)})`);
  }

  // --- Test: No page errors (unreachable traps) ---
  console.log('Test: No WASM crashes');
  assert(errors.length === 0, `No page errors (got ${errors.length}: ${errors.join(', ')})`);

  await browser.close();
} catch (err) {
  console.error('Test runner error:', err.stack || err.message);
  failed++;
} finally {
  server.kill();
  rmSync(BENCH_TSV, { force: true });
  rmSync(BENCH_HTML, { force: true });
  if (ECO_CHART_STAGED) rmSync(ECO_CHART, { force: true });
}

console.log(`\nResults: ${passed} passed, ${failed} failed`);
process.exit(failed > 0 ? 1 : 0);

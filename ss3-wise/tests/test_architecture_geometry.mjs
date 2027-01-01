// Check measurements from a live Chromium presentation capture.
// Usage: node ss3-wise/tests/test_architecture_geometry.mjs geometry.json geometry-before.json
import { readFileSync } from 'node:fs';

const [measuredFile, referenceFile] = process.argv.slice(2);
if (!measuredFile || !referenceFile) throw new Error('Supply current and reference geometry JSON files.');
const read = file => JSON.parse(readFileSync(file, 'utf8'));
const measured = read(measuredFile);
const reference = read(referenceFile);
const historical = reference.find(run => run.phase === 'approved');
if (!historical) throw new Error('Reference JSON must contain the retained approved architecture deck.');

const ids = historical.rows.filter(row => row.arch).map(row => row.id);
const population = 'population-sub-model';
const populationHash = '29b04e263ab0dfe4d783a36f87bd285f134242cfc981ed7b66d9720d35fcbd54';
const repairedPanels = {
  CBH: ['compositions', 'retrospective'],
  Pandalus: ['length-compositions', 'retrospective'],
  YFT: ['compositions']
};
const failures = [];
let architecture = 0, animations = 0, compared = 0;
const check = (ok, label) => { if (!ok) failures.push(label); };
const close = (lhs, rhs, tolerance) => Math.abs(lhs - rhs) <= tolerance;
function within(inner, outer, tolerance = 2) {
  return inner.x >= outer.x - tolerance && inner.y >= outer.y - tolerance &&
    inner.right <= outer.right + tolerance && inner.bottom <= outer.bottom + tolerance;
}
function fit(run) {
  const title = run.stock + ' ' + run.width + ' × ' + run.height;
  const rows = run.rows.filter(row => row.arch);
  check(rows.length === 12 && rows.map(row => row.id).join() === ids.join(), title + ': architecture order');
  for (const row of rows) {
    const key = title + ' / ' + row.id;
    check(row.images.length === 1, key + ': exactly one architecture image');
    if (!row.images.length) continue;
    const image = row.images[0];
    const box = image.bounds;
    const slide = row.slide;
    const approval = historical.rows.find(r => r.id === row.id);
    const original = approval?.images[0];
    check(image.width > 0 && image.height > 0, key + ': image decoded');
    check(row.assetDigest === (row.id === population ? populationHash : approval?.assetDigest),
      key + ': original image bytes');
    check(box.width >= .30 * slide.width && box.height >= .25 * slide.height,
      key + ': illustration must dominate its slide');
    check(close(box.width / box.height, image.width / image.height, .02), key + ': aspect ratio');
    if (original) {
      const expected = original.bounds.width / approval.slide.width;
      const fraction = box.width / slide.width;
      check(fraction >= expected * .77 && fraction <= expected * 1.22, key + ': approved size range');
    }
    check(image.horizontalCenterError <= .015 * slide.width, key + ': horizontal centring');
    check(within(box, slide) && !image.clipping.length, key + ': figure clipping');
    check(image.caption && within(image.caption, slide) && image.caption.y >= box.bottom - 2,
      key + ': caption must fit below the image');
    check(!row.heading || box.y >= row.heading.bottom - 2, key + ': heading overlap');
    if (run.stock === 'CBH' && run.width === 1536 && image.mime.includes('gif')) {
      check(row.animated === true, key + ': changing rendered GIF frames');
      if (row.animated) animations++;
    }
    architecture++;
  }
  if (run.width !== 1536) return;
  const previous = reference.find(snapshot => snapshot.phase === 'before' && snapshot.stock === run.stock &&
    snapshot.width === run.width);
  if (!previous) return;
  check(previous.rows.map(r => r.id).join() === run.rows.map(r => r.id).join(),
    title + ': complete slide order');
  for (const row of run.rows.filter(row => !row.arch)) {
    const old = previous.rows.find(p => p.id === row.id);
    if (!old) continue;
    const key = title + ' / ' + row.id;
    check(old.images.length === row.images.length, key + ': no scientific images lost');
    if (repairedPanels[run.stock]?.includes(row.id)) {
      check(row.images.some(im => im.bounds.width > .40 * row.slide.width &&
        im.bounds.height > .30 * row.slide.height && !im.clipping.length && within(im.bounds, row.slide)),
        key + ': wide figure stays visible');
    } else for (const [i, image] of row.images.entries()) {
      if (!old.images[i]) continue;
      const b = old.images[i].bounds;
      check(close(image.bounds.x, b.x, 6) && close(image.bounds.y, b.y, 6) &&
        close(image.bounds.width, b.width, 6) && close(image.bounds.height, b.height, 6),
        key + ': unrelated image geometry unchanged');
      check(image.clipping.length <= old.images[i].clipping.length, key + ': no added clipping');
    }
    compared++;
  }
}
measured.forEach(fit);
check(animations === 3, 'all three architecture animations were tested');
if (failures.length) {
  for (const failure of failures.slice(0, 25)) console.error('FAIL', failure);
  throw new Error(failures.length + ' visual checks failed.');
}
console.log('PASS', architecture, 'architecture renderings;', animations, 'playing GIFs;',
  compared, 'other slides compared with their prior screen geometry.');


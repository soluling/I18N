import { test, beforeEach } from 'node:test';
import assert from 'node:assert/strict';
import { GUID, CDN, API, server, publish, item, options, resetBrowser, setLanguages, settle } from './setup.mjs';
import { loadOtaFile, getOtaLanguages, getCandidateIds, withParents, resetOta, readManifest } from '../dist/index.js';

const FI = { item: item('locales/fi.json', 'fi', 'h1'), data: '{"hello":"Moi"}' };
const DE = { item: item('locales/de.json', 'de', 'h2'), data: '{"hello":"Hallo"}' };

beforeEach(() =>
{
  resetBrowser();
  resetOta();
});

test('the first load downloads the file and saves it', async () =>
{
  publish([FI, DE]);

  let file = await loadOtaFile(GUID, ['fi', 'en'], options);

  assert.deepEqual(file, { id: 'fi', data: FI.data });
  assert.equal(server.count(FI.item.url), 1);
  assert.equal(server.count(DE.item.url), 0);

  // Saved with the key that @soluling/angular has always used
  assert.ok(localStorage.getItem(`soluling-ota:${GUID}:fi`));
});

test('a saved file is used at once, without a download', async () =>
{
  publish([FI]);
  await loadOtaFile(GUID, ['fi'], options);
  resetOta();
  server.requests = [];

  let file = await loadOtaFile(GUID, ['fi'], options);
  await settle();

  assert.equal(file.data, FI.data);
  assert.equal(server.requests.length, 0, 'checked less than a day ago');
});

test('a newer file is downloaded in the background and used on the next load', async () =>
{
  publish([FI]);
  await loadOtaFile(GUID, ['fi'], options);
  resetOta();

  let newer = { item: item('locales/fi.json', 'fi', 'h9'), data: '{"hello":"Terve"}' };
  publish([newer]);

  // This load uses the saved file, and checks in the background (checkInterval 0)
  let first = await loadOtaFile(GUID, ['fi'], { ...options, checkInterval: 0 });
  await settle();
  resetOta();

  let second = await loadOtaFile(GUID, ['fi'], { ...options, checkInterval: 0 });

  assert.equal(first.data, FI.data);
  assert.equal(second.data, newer.data);
});

test('the API is read when the CDN has no manifest', async () =>
{
  server.put(`${API}/artifacts/${GUID}/manifest`, [FI.item]);
  server.put(FI.item.url, FI.data);

  let file = await loadOtaFile(GUID, ['fi'], options);

  assert.equal(file.data, FI.data);
  assert.equal(server.count(`${CDN}/${GUID}/manifest.json`), 1);
});

test('the first published candidate is used', async () =>
{
  publish([FI, DE]);

  let file = await loadOtaFile(GUID, ['sv', 'de', 'fi'], options);

  assert.equal(file.id, 'de');
});

test('null when nothing is published or the servers fail', async () =>
{
  assert.equal(await loadOtaFile(GUID, ['fi'], options), null);

  publish([DE]);
  resetOta();
  assert.equal(await loadOtaFile(GUID, ['fi'], options), null);
});

test('the file filter and the cache name separate the files', async () =>
{
  let common = { item: item('locales/fi/common.json', 'fi', 'h3'), data: '{"ok":"OK"}' };
  let translation = { item: item('locales/fi/translation.json', 'fi', 'h4'), data: '{"hello":"Moi"}' };
  publish([common, translation]);

  let a = await loadOtaFile(GUID, ['fi'], { ...options, cacheName: 'common', fileFilter: f => f.endsWith('/common.json') });
  let b = await loadOtaFile(GUID, ['fi'], { ...options, cacheName: 'translation', fileFilter: f => f.endsWith('/translation.json') });

  assert.equal(a.data, common.data);
  assert.equal(b.data, translation.data);
  assert.ok(localStorage.getItem(`soluling-ota:${GUID}:fi:common`));
});

test('the published languages of the filtered files', async () =>
{
  let readme = { item: item('README.md', null, 'h5'), data: '#' };
  let arb = { item: item('locales/ja.arb', 'ja', 'h6'), data: '{}' };
  publish([FI, DE, readme, arb]);

  let languages = await getOtaLanguages(GUID, { ...options, fileFilter: f => f.endsWith('.json') });

  assert.deepEqual(languages, ['fi', 'de']);
});

test('the manifest is read once, and again with refresh', async () =>
{
  publish([FI]);
  await readManifest(GUID, options, 1000);
  publish([FI, DE]);

  assert.equal((await readManifest(GUID, options, 1000)).length, 1);
  assert.equal((await readManifest(GUID, { ...options, refresh: true }, 1000)).length, 2);
});

test('the candidates follow the browser, with the parents and the fallback', () =>
{
  setLanguages(['de-CH', 'fi']);

  assert.deepEqual(getCandidateIds(), ['de-CH', 'de', 'fi', 'en']);
  assert.deepEqual(getCandidateIds({ locale: 'sv;ja', fallbackId: 'fi' }), ['sv', 'ja', 'fi']);
  assert.deepEqual(getCandidateIds({ ingoreCountry: true }), ['de', 'fi', 'en']);
  assert.deepEqual(withParents(['zh-Hant-TW']), ['zh-Hant-TW', 'zh-Hant', 'zh']);
});

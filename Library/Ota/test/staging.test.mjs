import { test, beforeEach, afterEach } from 'node:test';
import assert from 'node:assert/strict';
import { GUID, CDN, API, server, item, options, resetBrowser, settle } from './setup.mjs';
import { loadOtaFile, getOtaLanguages, resetOta } from '../dist/index.js';

// The staging channel of in-context editing (channel: 'staging'): the files of the in-context
// editor's Update page, read from the API's staging manifest

const STAGING = { ...options, channel: 'staging' };
const MANIFEST = `${API}/artifacts/${GUID}/staging/manifest`;

function stagingItem(fileName, language, hash)
{
  return { fileName, language, hash, size: 10, url: `${CDN}/12/staging/${hash}/${fileName}` };
}

// Publishes files to the staging channel: the manifest in the API, and each file at its URL
function publishStaging(files)
{
  server.put(MANIFEST, files.map(f => f.item));

  for (let f of files)
    server.put(f.item.url, f.data);
}

const FI1 = { item: stagingItem('locales/fi.json', 'fi', 's1'), data: '{"hello":"Moi‌"}' };
const FI2 = { item: stagingItem('locales/fi.json', 'fi', 's2'), data: '{"hello":"Terve‌"}' };
const DE1 = { item: stagingItem('locales/de.json', 'de', 's3'), data: '{"hello":"Hallo‌"}' };

beforeEach(() =>
{
  resetBrowser();
  resetOta();
  delete globalThis.window;
});

afterEach(() =>
{
  delete globalThis.window;
});

test('the staging manifest is read from the API only, never from the CDN', async () =>
{
  publishStaging([FI1]);

  let file = await loadOtaFile(GUID, ['fi'], STAGING);

  assert.deepEqual(file, { id: 'fi', data: FI1.data });
  assert.equal(server.count(MANIFEST), 1);
  assert.equal(server.count(`${CDN}/${GUID}/manifest.json`), 0);
  assert.equal(server.count(`${API}/artifacts/${GUID}/manifest`), 0);
});

test('every load uses the newest staging build at once, not on the next load', async () =>
{
  publishStaging([FI1]);
  await loadOtaFile(GUID, ['fi'], STAGING);

  // Update page published a new build, and the page reloads
  resetOta();
  publishStaging([FI2]);

  let file = await loadOtaFile(GUID, ['fi'], STAGING);

  assert.equal(file.data, FI2.data);
});

test('an unchanged staging file is not downloaded again', async () =>
{
  publishStaging([FI1]);
  await loadOtaFile(GUID, ['fi'], STAGING);
  resetOta();

  let file = await loadOtaFile(GUID, ['fi'], STAGING);

  assert.equal(file.data, FI1.data);
  assert.equal(server.count(FI1.item.url), 1);
  assert.equal(server.count(MANIFEST), 2, 'the manifest is read on every load');
});

test('the staging files are saved apart from the published ones', async () =>
{
  publishStaging([FI1]);
  await loadOtaFile(GUID, ['fi'], STAGING);

  assert.ok(localStorage.getItem(`soluling-ota:staging:${GUID}:fi`));
  assert.equal(localStorage.getItem(`soluling-ota:${GUID}:fi`), null);

  // The normal channel doesn't see the staging file: nothing is published there
  resetOta();
  let normal = await loadOtaFile(GUID, ['fi'], options);

  assert.equal(normal, null);
});

test('the saved staging file is used when the staging manifest can\'t be read', async () =>
{
  publishStaging([FI1]);
  await loadOtaFile(GUID, ['fi'], STAGING);

  resetOta();
  server.reset();

  let file = await loadOtaFile(GUID, ['fi'], STAGING);

  assert.equal(file.data, FI1.data);
});

test('nothing in the staging channel and nothing saved: the application\'s own files', async () =>
{
  let file = await loadOtaFile(GUID, ['fi'], STAGING);

  assert.equal(file, null);
});

test('the staging languages are the newest build\'s', async () =>
{
  publishStaging([FI1]);
  assert.deepEqual(await getOtaLanguages(GUID, STAGING), ['fi']);

  resetOta();
  publishStaging([FI1, DE1]);

  assert.deepEqual(await getOtaLanguages(GUID, STAGING), ['fi', 'de']);
});

test('the staging originals list is read from the staging folder', async () =>
{
  let original = { fileName: 'locales/en.json', language: 'en', hash: 'o1', url: `${CDN}/12/staging/original/o1/locales/en.json`, files: ['locales/fi.json'] };

  publishStaging([FI1]);
  server.put(`${CDN}/${GUID}/staging/originals.json`, [original]);
  server.put(original.url, '{"hello":"Hello"}');

  let file = await loadOtaFile(GUID, ['fi'], { ...STAGING, originals: true });

  assert.equal(file.original, '{"hello":"Hello"}');
  assert.equal(server.count(`${CDN}/${GUID}/originals.json`), 0);
});

test('the page is marked for the in-context editing script', async () =>
{
  let events = [];

  globalThis.window = new EventTarget();
  window.addEventListener('soluling-staging', event => events.push(event.detail));

  publishStaging([FI1]);
  await loadOtaFile(GUID, ['fi'], STAGING);

  assert.deepEqual(window.solulingStaging, { project: GUID });
  assert.deepEqual(events.at(-1), { project: GUID });
});

test('the normal channel doesn\'t mark the page', async () =>
{
  globalThis.window = new EventTarget();

  server.put(`${CDN}/${GUID}/manifest.json`, [item('locales/fi.json', 'fi', 'h1')]);
  server.put(item('locales/fi.json', 'fi', 'h1').url, '{"hello":"Moi"}');

  await loadOtaFile(GUID, ['fi'], options);
  await settle();

  assert.equal(window.solulingStaging, undefined);
});

import { test, beforeEach } from 'node:test';
import assert from 'node:assert/strict';
import { GUID, CDN, server, publish, item, options, resetBrowser, settle } from './setup.mjs';
import { loadOtaFile, guardMessages, parseJson, readOriginals, resetOta } from '../dist/index.js';

// Version 2 of an application: the text of "save" changed from "Save" to "Save and close", with
// the same key. The published Finnish file is translated for version 2.
const ORIGINAL_V1 = { title: 'Driving Time', save: 'Save' };
const ORIGINAL_V2 = { title: 'Driving Time', save: 'Save and close', added: 'New in version 2' };
const FI_V2 = { title: 'Ajoaika', save: 'Tallenna ja sulje', added: 'Uusi versiossa 2' };

const FI = { item: item('locales/fi.json', 'fi', 'f1'), data: JSON.stringify(FI_V2) };
const ORIGINALS_URL = `${CDN}/${GUID}/originals.json`;

function original(hash, data, files = ['locales/fi.json'])
{
  return { entry: { fileName: 'locales/en.json', language: 'en', hash, url: `${CDN}/12/original/${hash}/locales/en.json`, files }, data };
}

// Publishes the originals list and each original at its URL
function publishOriginals(originals)
{
  server.put(ORIGINALS_URL, originals.map(o => o.entry));

  for (let o of originals)
    server.put(o.entry.url, JSON.stringify(o.data));
}

const withOriginals = { ...options, originals: true };

beforeEach(() =>
{
  resetBrowser();
  resetOta();
});

test('the original of the file is loaded with it, and saved with it', async () =>
{
  let en = original('o1', ORIGINAL_V2);
  publish([FI]);
  publishOriginals([en]);

  let file = await loadOtaFile(GUID, ['fi'], withOriginals);

  assert.equal(file.data, FI.data);
  assert.deepEqual(JSON.parse(file.original), ORIGINAL_V2);

  // The next load has both at once, without a request
  resetOta();
  server.requests = [];

  let saved = await loadOtaFile(GUID, ['fi'], withOriginals);
  await settle();

  assert.deepEqual(JSON.parse(saved.original), ORIGINAL_V2);
  assert.equal(server.requests.length, 0);
});

test('without the originals option, nothing changes', async () =>
{
  publish([FI]);
  publishOriginals([original('o1', ORIGINAL_V2)]);

  let file = await loadOtaFile(GUID, ['fi'], options);

  assert.deepEqual(file, { id: 'fi', data: FI.data });
  assert.equal(server.count(ORIGINALS_URL), 0);
});

test('no original when Soluling Cloud has none: the file is used as before', async () =>
{
  publish([FI]);

  let file = await loadOtaFile(GUID, ['fi'], withOriginals);

  assert.equal(file.data, FI.data);
  assert.equal(file.original, null);
});

test('no original when the list has none for the file', async () =>
{
  publish([FI]);
  publishOriginals([original('o1', ORIGINAL_V2, ['locales/de.json'])]);

  let file = await loadOtaFile(GUID, ['fi'], withOriginals);

  assert.equal(file.original, null);
});

test('a failed read of the originals is not taken for no originals', async () =>
{
  publish([FI]);
  server.put(ORIGINALS_URL, 'error', 500);

  // The application uses its own translations, and tries again on the next load
  assert.equal(await loadOtaFile(GUID, ['fi'], withOriginals), null);
  assert.equal(localStorage.getItem(`soluling-ota:${GUID}:fi`), null);

  assert.equal(await readOriginals(GUID, options, 1000), null);
});

test('a file saved without its original gets it in the background', async () =>
{
  publish([FI]);
  publishOriginals([original('o1', ORIGINAL_V2)]);

  // Saved by an application that didn't use originals
  await loadOtaFile(GUID, ['fi'], options);
  resetOta();

  // Used at once without an original, which is downloaded in the background
  let first = await loadOtaFile(GUID, ['fi'], withOriginals);
  await settle();
  resetOta();

  let second = await loadOtaFile(GUID, ['fi'], withOriginals);

  assert.equal(first.original, null);
  assert.deepEqual(JSON.parse(second.original), ORIGINAL_V2);
});

test('an original that changed without the file is downloaded again', async () =>
{
  publish([FI]);
  publishOriginals([original('o1', ORIGINAL_V1)]);
  await loadOtaFile(GUID, ['fi'], withOriginals);

  publishOriginals([original('o2', ORIGINAL_V2)]);

  let file = await loadOtaFile(GUID, ['fi'], { ...withOriginals, refresh: true });

  assert.deepEqual(JSON.parse(file.original), ORIGINAL_V2);
  assert.equal(server.count(FI.item.url), 1, 'the file itself was not downloaded again');
});

test('version 1 gets only the translations of its own texts', () =>
{
  let guarded = guardMessages(FI_V2, ORIGINAL_V2, ORIGINAL_V1);

  // save changed, and added is not in version 1: the application's own translations are used
  assert.deepEqual(guarded, { title: 'Ajoaika' });

  // Version 2 gets them all
  assert.deepEqual(guardMessages(FI_V2, ORIGINAL_V2, ORIGINAL_V2), FI_V2);
});

test('without an original there is nothing to compare: the translations are used as they are', () =>
{
  assert.equal(guardMessages(FI_V2, null, ORIGINAL_V1), FI_V2);
  assert.equal(guardMessages(FI_V2, ORIGINAL_V2, null), FI_V2);
});

test('nested messages are guarded key by key', () =>
{
  let published = { Driving: { title: 'Ajoaika', save: 'Tallenna ja sulje' }, Ota: { check: 'Tarkista' } };
  let po = { Driving: { title: 'Driving Time', save: 'Save and close' }, Ota: { check: 'Check' } };
  let ao = { Driving: { title: 'Driving Time', save: 'Save' }, Ota: { check: 'Check' } };

  assert.deepEqual(guardMessages(published, po, ao), { Driving: { title: 'Ajoaika' }, Ota: { check: 'Tarkista' } });
});

test('the descriptors of React Intl are compared by their text', () =>
{
  let published = { title: 'Ajoaika', save: 'Tallenna ja sulje' };
  let po = { title: { defaultMessage: 'Driving Time', description: 'Title' }, save: { defaultMessage: 'Save and close' } };

  // The application's extracted file, or its messages as strings
  let ao = { title: { defaultMessage: 'Driving Time', description: 'The title' }, save: { defaultMessage: 'Save' } };

  assert.deepEqual(guardMessages(published, po, ao), { title: 'Ajoaika' });
  assert.deepEqual(guardMessages(published, po, { title: 'Driving Time', save: 'Save and close' }), published);
});

test('plural keys are compared with all the original forms', () =>
{
  // Polish has forms that English doesn't
  let published = { hours_one: '{{count}} godzina', hours_few: '{{count}} godziny', hours_many: '{{count}} godzin', hours_other: '{{count}} godziny' };
  let po = { hours_one: '{{count}} hour', hours_other: '{{count}} hours' };

  assert.deepEqual(guardMessages(published, po, po, { pluralKeys: true }), published);

  // Without the option, a form that English doesn't have has no original
  assert.deepEqual(guardMessages(published, po, po), { hours_one: published.hours_one, hours_other: published.hours_other });

  // A changed form changes the whole plural
  let ao = { hours_one: '{{count}} hour', hours_other: '{{count}} hours driving' };
  assert.deepEqual(guardMessages(published, po, ao, { pluralKeys: true }), {});
});

test('arrays are compared as a whole', () =>
{
  let published = { days: ['ma', 'ti'], lines: ['Rivi 1', 'Rivi 2'] };
  let po = { days: ['Mon', 'Tue'], lines: ['Line 1', 'Line 2'] };
  let ao = { days: ['Mon', 'Tue'], lines: ['Line 1', 'Line two'] };

  assert.deepEqual(guardMessages(published, po, ao), { days: ['ma', 'ti'] });
});

test('parseJson', () =>
{
  assert.deepEqual(parseJson('{"a":"b"}'), { a: 'b' });
  assert.equal(parseJson('[1]'), null);
  assert.equal(parseJson('nope'), null);
  assert.equal(parseJson(null), null);
});

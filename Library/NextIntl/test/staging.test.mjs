// The staging channel of in-context editing on a server: every request reads the newest staging build,
// because the process outlives the reviewer's page reloads
import { test, beforeEach } from 'node:test';
import assert from 'node:assert/strict';
import { GUID, CDN, API, server, publish, item, options, resetBrowser } from './setup.mjs';
import { resetOta } from '@soluling/ota';
import { loadOtaMessages, getOtaLanguages, resetOtaMessages } from '../dist/index.js';

const STAGING = { ...options, channel: 'staging' };
const MANIFEST = `${API}/artifacts/${GUID}/staging/manifest`;

const OWN_FI = { Driving: { title: 'Ajoaika (own)', calculate: 'Laske' } };

function stagingFile(language, hash, title)
{
  let fileName = `messages/${language}.json`;
  return { item: { fileName, language, hash, size: 10, url: `${CDN}/12/staging/${hash}/${fileName}` }, data: JSON.stringify({ Driving: { title } }) };
}

function publishStaging(files)
{
  server.put(MANIFEST, files.map(f => f.item));

  for (let f of files)
    server.put(f.item.url, f.data);
}

beforeEach(() =>
{
  resetBrowser();
  delete globalThis.localStorage;
  resetOta();
  resetOtaMessages();
});

test('every request gets the newest staging build', async () =>
{
  publishStaging([stagingFile('fi', 's1', 'Ajoaika‌')]);
  let first = await loadOtaMessages(GUID, 'fi', OWN_FI, STAGING);

  // Update page published a new build, and the reviewer reloads: no resetOta, the same process
  publishStaging([stagingFile('fi', 's2', 'Ajoaika uusi‌')]);
  let second = await loadOtaMessages(GUID, 'fi', OWN_FI, STAGING);

  assert.equal(first.Driving.title, 'Ajoaika‌');
  assert.equal(second.Driving.title, 'Ajoaika uusi‌');
  assert.equal(second.Driving.calculate, 'Laske', 'the own messages fill in the rest');
});

test('the staging channel and the published files are kept apart', async () =>
{
  publish([{ item: item('messages/fi.json', 'fi', 'h1'), data: JSON.stringify({ Driving: { title: 'Ajoaika (OTA)' } }) }]);
  publishStaging([stagingFile('fi', 's1', 'Ajoaika‌')]);

  let normal = await loadOtaMessages(GUID, 'fi', OWN_FI, options);
  let staging = await loadOtaMessages(GUID, 'fi', OWN_FI, STAGING);
  let normalAgain = await loadOtaMessages(GUID, 'fi', OWN_FI, options);

  assert.equal(normal.Driving.title, 'Ajoaika (OTA)');
  assert.equal(staging.Driving.title, 'Ajoaika‌');
  assert.equal(normalAgain.Driving.title, 'Ajoaika (OTA)');
});

test('the staging languages are read on every request', async () =>
{
  publishStaging([stagingFile('fi', 's1', 'Ajoaika')]);
  assert.deepEqual(await getOtaLanguages(GUID, STAGING), ['fi']);

  publishStaging([stagingFile('fi', 's1', 'Ajoaika'), stagingFile('de', 's3', 'Fahrzeit')]);
  assert.deepEqual(await getOtaLanguages(GUID, STAGING), ['fi', 'de']);
});

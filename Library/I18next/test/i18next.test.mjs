import { test, beforeEach } from 'node:test';
import assert from 'node:assert/strict';
import i18next from 'i18next';
import { GUID, CDN, server, publish, item, options, resetBrowser } from './setup.mjs';
import { resetOta } from '@soluling/ota';
import { SolulingOtaBackend, updateOtaTranslations } from '../dist/index.js';

const OWN = 'https://app.test/locales';

beforeEach(() =>
{
  resetBrowser();
  resetOta();

  // The application's own files
  server.put(`${OWN}/fi.json`, { hello: 'Moi (own)', bye: 'Hei hei', hours_one: '{{count}} tunti', hours_other: '{{count}} tuntia' });
  server.put(`${OWN}/en.json`, { hello: 'Hello', bye: 'Bye', hours_one: '{{count}} hour', hours_other: '{{count}} hours' });
});

function read(backend, language, namespace = 'translation')
{
  return new Promise((resolve, reject) =>
    backend.read(language, namespace, (error, data) => error ? reject(error) : resolve(data)));
}

function createBackend(extra = {})
{
  let backend = new SolulingOtaBackend();
  backend.init(null, { ...options, projectGuid: GUID, loadPath: `${OWN}/{{lng}}.json`, ...extra }, { defaultNS: 'translation' });
  return backend;
}

test('the published file of the language', async () =>
{
  publish([{ item: item('src/locales/fi.json', 'fi', 'h1'), data: '{"hello":"Moi (OTA)"}' }]);

  assert.deepEqual(await read(createBackend(), 'fi'), { hello: 'Moi (OTA)' });
});

test('the application\'s own file when nothing is published', async () =>
{
  assert.equal((await read(createBackend(), 'fi')).hello, 'Moi (own)');
  assert.equal((await read(createBackend(), 'en')).hello, 'Hello');
});

test('without a project GUID, only the own files', async () =>
{
  publish([{ item: item('fi.json', 'fi', 'h1'), data: '{"hello":"Moi (OTA)"}' }]);

  assert.equal((await read(createBackend({ projectGuid: '' }), 'fi')).hello, 'Moi (own)');
  assert.equal(server.requests.filter(r => r.includes('manifest')).length, 0);
});

test('namespaces: the file named by the namespace', async () =>
{
  publish([
    { item: item('public/locales/fi/common.json', 'fi', 'h2'), data: '{"ok":"Selvä"}' },
    { item: item('public/locales/fi/translation.json', 'fi', 'h3'), data: '{"hello":"Moi (OTA)"}' },
  ]);

  let backend = createBackend();

  assert.deepEqual(await read(backend, 'fi', 'common'), { ok: 'Selvä' });
  assert.deepEqual(await read(backend, 'fi', 'translation'), { hello: 'Moi (OTA)' });
});

test('an invalid published file falls back to the own file', async () =>
{
  publish([{ item: item('fi.json', 'fi', 'h1'), data: 'not json' }]);

  assert.equal((await read(createBackend(), 'fi')).hello, 'Moi (own)');
});

test('i18next uses the published translations, its plurals, and its fallback', async () =>
{
  // The published Finnish has a fixed "hello" and lacks "bye"
  publish([{ item: item('src/locales/fi.json', 'fi', 'h1'), data: '{"hello":"Moi (OTA)","hours_one":"{{count}} tunti","hours_other":"{{count}} tuntia"}' }]);

  let instance = i18next.createInstance();

  await instance.use(SolulingOtaBackend).init({
    lng: 'fi',
    fallbackLng: 'en',
    backend: { ...options, projectGuid: GUID, loadPath: `${OWN}/{{lng}}.json` },
  });

  assert.equal(instance.t('hello'), 'Moi (OTA)');
  assert.equal(instance.t('hours', { count: 1 }), '1 tunti');
  assert.equal(instance.t('hours', { count: 3 }), '3 tuntia');

  // Not in the published file: i18next's fallback language
  assert.equal(instance.t('bye'), 'Bye');
});

test('updateOtaTranslations applies a newer published file at once', async () =>
{
  publish([{ item: item('fi.json', 'fi', 'h1'), data: '{"hello":"Moi (OTA)"}' }]);

  let instance = i18next.createInstance();

  await instance.use(SolulingOtaBackend).init({
    lng: 'fi',
    fallbackLng: 'en',
    backend: { ...options, projectGuid: GUID, loadPath: `${OWN}/{{lng}}.json` },
  });

  assert.equal(instance.t('hello'), 'Moi (OTA)');

  // A fix is published: the saved file stays in use until updateOtaTranslations
  publish([{ item: item('fi.json', 'fi', 'h2'), data: '{"hello":"Moi (fixed)"}' }]);

  assert.equal(await updateOtaTranslations(instance), true);
  assert.equal(instance.t('hello'), 'Moi (fixed)');
});

// Several versions of the application: the original that the published files were built from
function publishOriginal(fileName, data, files)
{
  let url = `${CDN}/12/original/o1/${fileName}`;
  server.put(`${CDN}/${GUID}/originals.json`, [{ fileName, language: 'en', hash: 'o1', url, files }]);
  server.put(url, data);
}

// Version 2 changed the text of "hello" but kept the key; this application is version 1, whose own
// en.json has "Hello"
const ORIGINAL_V2 = { hello: 'Hello there', bye: 'Bye', hours_one: '{{count}} hour', hours_other: '{{count}} hours' };
const FI_V2 = '{"hello":"Moi siellä","bye":"Näkemiin","hours_one":"{{count}} tunti (OTA)","hours_other":"{{count}} tuntia (OTA)"}';

test('a translation of a text changed in a later version is not used', async () =>
{
  publish([{ item: item('locales/fi.json', 'fi', 'h1'), data: FI_V2 }]);
  publishOriginal('locales/en.json', ORIGINAL_V2, ['locales/fi.json']);

  let instance = i18next.createInstance();

  await instance.use(SolulingOtaBackend).init({
    lng: 'fi',
    fallbackLng: 'en',
    backend: { ...options, projectGuid: GUID, loadPath: `${OWN}/{{lng}}.json` },
  });

  // hello changed: the application's own Finnish
  assert.equal(instance.t('hello'), 'Moi (own)');

  // The same texts: the published translations, the plural too
  assert.equal(instance.t('bye'), 'Näkemiin');
  assert.equal(instance.t('hours', { count: 3 }), '3 tuntia (OTA)');
});

test('the guard can be turned off', async () =>
{
  publish([{ item: item('locales/fi.json', 'fi', 'h1'), data: FI_V2 }]);
  publishOriginal('locales/en.json', ORIGINAL_V2, ['locales/fi.json']);

  let data = await read(createBackend({ guard: false }), 'fi');

  assert.equal(data.hello, 'Moi siellä');
  assert.equal(server.requests.filter(r => r.endsWith('originals.json')).length, 0);
});

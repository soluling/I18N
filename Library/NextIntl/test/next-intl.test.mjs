// loadOtaMessages, refreshOtaMessages, and getOtaLanguages on a server: no browser storage
import { test, beforeEach } from 'node:test';
import assert from 'node:assert/strict';
import { createTranslator } from 'use-intl/core';
import { GUID, CDN, server, publish, item, options, resetBrowser, settle } from './setup.mjs';
import { resetOta } from '@soluling/ota';
import { loadOtaMessages, refreshOtaMessages, getOtaLanguages, mergeMessages, resetOtaMessages } from '../dist/index.js';

const OWN_FI = {
  Driving: { title: 'Ajoaika (own)', calculate: 'Laske' },
  Language: { label: 'Kieli' },
};

const MANIFEST = 'https://cdn.test/artifacts/' + GUID + '/manifest.json';

beforeEach(() =>
{
  resetBrowser();

  // A server: no localStorage
  delete globalThis.localStorage;

  resetOta();
  resetOtaMessages();
});

function fiFile(hash, title)
{
  return { item: item('messages/fi.json', 'fi', hash), data: JSON.stringify({ Driving: { title } }) };
}

test('the published messages over the own ones, namespace by namespace', async () =>
{
  publish([fiFile('h1', 'Ajoaika (OTA)')]);

  let messages = await loadOtaMessages(GUID, 'fi', OWN_FI, options);

  assert.deepEqual(messages, {
    Driving: { title: 'Ajoaika (OTA)', calculate: 'Laske' },
    Language: { label: 'Kieli' },
  });
});

test('the next requests get them from memory, without a download', async () =>
{
  publish([fiFile('h1', 'Ajoaika (OTA)')]);
  await loadOtaMessages(GUID, 'fi', OWN_FI, options);
  let count = server.requests.length;

  let messages = await loadOtaMessages(GUID, 'fi', OWN_FI, options);

  assert.equal(messages.Driving.title, 'Ajoaika (OTA)');
  assert.equal(server.requests.length, count);
});

test('after revalidate, the old messages at once and the new ones on the next request', async () =>
{
  publish([fiFile('h1', 'Ajoaika (OTA)')]);
  await loadOtaMessages(GUID, 'fi', OWN_FI, { ...options, revalidate: 0 });

  publish([fiFile('h2', 'Ajoaika (fixed)')]);

  let first = await loadOtaMessages(GUID, 'fi', OWN_FI, { ...options, revalidate: 0 });
  await settle();
  let second = await loadOtaMessages(GUID, 'fi', OWN_FI, { ...options, revalidate: 0 });

  assert.equal(first.Driving.title, 'Ajoaika (OTA)');
  assert.equal(second.Driving.title, 'Ajoaika (fixed)');
});

test('refreshOtaMessages checks at once', async () =>
{
  publish([fiFile('h1', 'Ajoaika (OTA)')]);
  await loadOtaMessages(GUID, 'fi', OWN_FI, options);

  publish([fiFile('h2', 'Ajoaika (fixed)')]);
  await refreshOtaMessages(GUID, null, options);

  assert.equal((await loadOtaMessages(GUID, 'fi', OWN_FI, options)).Driving.title, 'Ajoaika (fixed)');
});

test('a failed check keeps the messages there were', async () =>
{
  publish([fiFile('h1', 'Ajoaika (OTA)')]);
  await loadOtaMessages(GUID, 'fi', OWN_FI, options);

  server.reset();
  await refreshOtaMessages(GUID, 'fi', options);

  assert.equal((await loadOtaMessages(GUID, 'fi', OWN_FI, options)).Driving.title, 'Ajoaika (OTA)');
});

test('the own messages when nothing is published, or without a GUID', async () =>
{
  assert.deepEqual(await loadOtaMessages(GUID, 'fi', OWN_FI, options), OWN_FI);

  publish([fiFile('h1', 'Ajoaika (OTA)')]);
  assert.equal(await loadOtaMessages('', 'fi', OWN_FI, options), OWN_FI);
});

test('a language added only in Soluling Cloud, and a locale with a region', async () =>
{
  publish([{ item: item('messages/sv.json', 'sv', 'h3'), data: '{"Driving":{"title":"Körtid"}}' }]);

  assert.deepEqual(await loadOtaMessages(GUID, 'sv-SE', null, options), { Driving: { title: 'Körtid' } });
});

test('the published languages, from memory after the first read', async () =>
{
  publish([fiFile('h1', 'x'), { item: item('messages/de.json', 'de', 'h4'), data: '{}' }]);

  assert.deepEqual(await getOtaLanguages(GUID, options), ['fi', 'de']);

  let count = server.count(MANIFEST);
  assert.deepEqual(await getOtaLanguages(GUID, options), ['fi', 'de']);
  assert.equal(server.count(MANIFEST), count);
});

test('next-intl formats the merged messages, plurals included', async () =>
{
  publish([{ item: item('messages/fi.json', 'fi', 'h5'), data: JSON.stringify({ Driving: { hours: '{count, plural, one {# tunti} other {# tuntia}}' } }) }]);

  let messages = await loadOtaMessages(GUID, 'fi', OWN_FI, options);
  let t = createTranslator({ locale: 'fi', messages, namespace: 'Driving' });

  assert.equal(t('hours', { count: 1 }), '1 tunti');
  assert.equal(t('hours', { count: 3 }), '3 tuntia');
  assert.equal(t('calculate'), 'Laske');
});

test('mergeMessages keeps the own namespaces and replaces the messages', () =>
{
  assert.deepEqual(
    mergeMessages({ A: { x: '1', y: '2' }, B: 'b' }, { A: { y: '3' }, C: 'c' }),
    { A: { x: '1', y: '3' }, B: 'b', C: 'c' });
});

// Several versions of the application: version 2 changed the text of Driving.title but kept the
// key. This application is version 1.
function publishOriginal(data)
{
  let url = `${CDN}/12/original/o1/messages/en.json`;
  server.put(`${CDN}/${GUID}/originals.json`, [{ fileName: 'messages/en.json', language: 'en', hash: 'o1', url, files: ['messages/fi.json'] }]);
  server.put(url, JSON.stringify(data));
}

const ORIGINAL_V1 = { Driving: { title: 'Driving Time', calculate: 'Calculate', result: 'It takes {hours, plural, one {# hour} other {# hours}}' } };
const ORIGINAL_V2 = { Driving: { title: 'Driving Time Calculator', calculate: 'Calculate', result: 'It takes {hours, plural, one {# hour} other {# hours}}' } };
const FI_V2 = { Driving: { title: 'Ajoaikalaskin', calculate: 'Laske (OTA)', result: 'Aikaa kuluu {hours, plural, one {# tunti} other {# tuntia}}' } };

test('a translation of a text changed in a later version is not used', async () =>
{
  publish([{ item: item('messages/fi.json', 'fi', 'h1'), data: JSON.stringify(FI_V2) }]);
  publishOriginal(ORIGINAL_V2);

  let messages = await loadOtaMessages(GUID, 'fi', OWN_FI, { ...options, original: ORIGINAL_V1 });
  let t = createTranslator({ locale: 'fi', messages, namespace: 'Driving' });

  // title changed: the application's own Finnish
  assert.equal(t('title'), 'Ajoaika (own)');

  // The same texts: the published translations
  assert.equal(t('calculate'), 'Laske (OTA)');
  assert.equal(t('result', { hours: 2 }), 'Aikaa kuluu 2 tuntia');

  // Version 2 gets them all; without the original, nothing is compared
  let v2 = await loadOtaMessages(GUID, 'fi', OWN_FI, { ...options, original: ORIGINAL_V2 });
  assert.equal(v2.Driving.title, 'Ajoaikalaskin');
});

test('the originals are kept in memory with the messages', async () =>
{
  publish([{ item: item('messages/fi.json', 'fi', 'h1'), data: JSON.stringify(FI_V2) }]);
  publishOriginal(ORIGINAL_V2);

  let opts = { ...options, original: ORIGINAL_V1 };
  await loadOtaMessages(GUID, 'fi', OWN_FI, opts);
  server.requests = [];

  let messages = await loadOtaMessages(GUID, 'fi', OWN_FI, opts);

  assert.equal(messages.Driving.title, 'Ajoaika (own)');
  assert.equal(server.requests.length, 0);
});
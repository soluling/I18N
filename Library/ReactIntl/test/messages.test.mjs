import { test, beforeEach } from 'node:test';
import assert from 'node:assert/strict';
import { GUID, CDN, server, publish, item, options, resetBrowser } from './setup.mjs';
import { resetOta } from '@soluling/ota';
import { loadOtaMessages } from '../dist/index.js';

const OWN_FI = { hello: 'Moi (own)', bye: 'Hei hei' };

beforeEach(() =>
{
  resetBrowser();
  resetOta();
});

test('the published messages over the own ones', async () =>
{
  publish([{ item: item('src/translations/fi.json', 'fi', 'h1'), data: '{"hello":"Moi (OTA)"}' }]);

  let messages = await loadOtaMessages(GUID, 'fi', OWN_FI, options);

  assert.deepEqual(messages, { hello: 'Moi (OTA)', bye: 'Hei hei' });
});

test('the own messages when nothing is published or there is no GUID', async () =>
{
  assert.equal(await loadOtaMessages(GUID, 'fi', OWN_FI, options), OWN_FI);

  publish([{ item: item('fi.json', 'fi', 'h1'), data: '{"hello":"Moi (OTA)"}' }]);
  resetOta();

  assert.equal(await loadOtaMessages('', 'fi', OWN_FI, options), OWN_FI);
  assert.equal(await loadOtaMessages(GUID, 'en', undefined, options), undefined);
});

test('a language with a region uses its language\'s file', async () =>
{
  publish([{ item: item('fi.json', 'fi', 'h1'), data: '{"hello":"Moi (OTA)"}' }]);

  assert.equal((await loadOtaMessages(GUID, 'fi-FI', null, options)).hello, 'Moi (OTA)');
});

test('a language added only in Soluling Cloud', async () =>
{
  publish([{ item: item('sv.json', 'sv', 'h1'), data: '{"hello":"Hej"}' }]);

  assert.deepEqual(await loadOtaMessages(GUID, 'sv', undefined, options), { hello: 'Hej' });
});

test('values in the extracted format, and an invalid file', async () =>
{
  publish([{ item: item('fi.json', 'fi', 'h1'), data: '{"hello":{"defaultMessage":"Moi","description":"Greeting"},"bye":{"message":"Hei"}}' }]);

  assert.deepEqual(await loadOtaMessages(GUID, 'fi', null, options), { hello: 'Moi', bye: 'Hei' });

  resetBrowser();
  resetOta();
  publish([{ item: item('fi.json', 'fi', 'h2'), data: 'not json' }]);

  assert.equal(await loadOtaMessages(GUID, 'fi', OWN_FI, options), OWN_FI);
});

test('only the .json files by default', async () =>
{
  publish([
    { item: item('fi.xlf', 'fi', 'h1'), data: '<xliff/>' },
    { item: item('fi.json', 'fi', 'h2'), data: '{"hello":"Moi (OTA)"}' },
  ]);

  assert.equal((await loadOtaMessages(GUID, 'fi', null, options)).hello, 'Moi (OTA)');
});

// Several versions of the application: version 2 changed the text of "hello" but kept the id. The
// original that Soluling Cloud publishes is the extracted en.json of version 2.
function publishOriginal(data)
{
  let url = `${CDN}/12/original/o1/src/translations/en.json`;
  server.put(`${CDN}/${GUID}/originals.json`, [{ fileName: 'src/translations/en.json', language: 'en', hash: 'o1', url, files: ['src/translations/fi.json'] }]);
  server.put(url, data);
}

const EXTRACTED_V1 = { hello: { defaultMessage: 'Hello', description: 'Greeting' }, bye: { defaultMessage: 'Bye' } };
const EXTRACTED_V2 = { hello: { defaultMessage: 'Hello there', description: 'Greeting' }, bye: { defaultMessage: 'Bye' } };

test('a translation of a text changed in a later version is not used', async () =>
{
  publish([{ item: item('src/translations/fi.json', 'fi', 'h1'), data: '{"hello":"Moi siellä","bye":"Näkemiin"}' }]);
  publishOriginal(EXTRACTED_V2);

  let messages = await loadOtaMessages(GUID, 'fi', OWN_FI, { ...options, original: EXTRACTED_V1 });

  assert.deepEqual(messages, { hello: 'Moi (own)', bye: 'Näkemiin' });

  // Version 2 gets them all, and without an original, nothing is compared
  resetOta();
  assert.deepEqual(await loadOtaMessages(GUID, 'fi', OWN_FI, { ...options, original: EXTRACTED_V2 }), { hello: 'Moi siellä', bye: 'Näkemiin' });
  assert.deepEqual(await loadOtaMessages(GUID, 'fi', OWN_FI, options), { hello: 'Moi siellä', bye: 'Näkemiin' });
});
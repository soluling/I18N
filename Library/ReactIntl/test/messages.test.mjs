import { test, beforeEach } from 'node:test';
import assert from 'node:assert/strict';
import { GUID, publish, item, options, resetBrowser } from './setup.mjs';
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

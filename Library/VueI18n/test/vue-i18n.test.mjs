// installOta and loadOtaMessages with vue-i18n
import { test, beforeEach } from 'node:test';
import assert from 'node:assert/strict';
import { createI18n } from 'vue-i18n';
import { GUID, publish, item, options, resetBrowser, settle } from './setup.mjs';
import { resetOta } from '@soluling/ota';
import { installOta, loadOtaMessages } from '../dist/index.js';

beforeEach(() =>
{
  resetBrowser();
  resetOta();
});

// The application's own messages
function create(locale = 'fi')
{
  return createI18n({
    legacy: false,
    locale,
    fallbackLocale: 'en',
    messages: {
      en: { hello: 'Hello', bye: 'Bye', duration: { hours: '{n} hour | {n} hours' } },
      fi: { hello: 'Moi (own)', bye: 'Hei hei', duration: { hours: '{n} tunti | {n} tuntia' } },
    },
  });
}

test('the published messages over the own ones', async () =>
{
  publish([{ item: item('src/locales/fi.json', 'fi', 'h1'), data: '{"hello":"Moi (OTA)","duration":{"hours":"{n} tunti (OTA) | {n} tuntia (OTA)"}}' }]);

  let i18n = create();
  await installOta(i18n, GUID, options).ready;
  let t = i18n.global.t;

  assert.equal(t('hello'), 'Moi (OTA)');
  assert.equal(t('duration.hours', 3), '3 tuntia (OTA)');

  // Not in the published file: the application's own message
  assert.equal(t('bye'), 'Hei hei');
});

test('the own messages when nothing is published, or without a GUID', async () =>
{
  let i18n = create();
  await installOta(i18n, GUID, options).ready;
  assert.equal(i18n.global.t('hello'), 'Moi (own)');

  publish([{ item: item('fi.json', 'fi', 'h1'), data: '{"hello":"Moi (OTA)"}' }]);
  resetOta();

  let other = create();
  await installOta(other, '', options).ready;
  assert.equal(other.global.t('hello'), 'Moi (own)');
});

test('a language added only in Soluling Cloud: load, then switch', async () =>
{
  publish([{ item: item('sv.json', 'sv', 'h1'), data: '{"hello":"Hej"}' }]);

  let i18n = create('en');
  let ota = installOta(i18n, GUID, options);
  await ota.ready;

  await ota.load('sv');
  i18n.global.locale.value = 'sv';

  assert.equal(i18n.global.t('hello'), 'Hej');

  // Not in the file: the fallback language
  assert.equal(i18n.global.t('bye'), 'Bye');
});

test('a locale changed by the application\'s own code loads its messages', async () =>
{
  publish([{ item: item('sv.json', 'sv', 'h1'), data: '{"hello":"Hej"}' }]);

  let i18n = create('en');
  await installOta(i18n, GUID, options).ready;

  i18n.global.locale.value = 'sv';
  await settle();

  assert.equal(i18n.global.t('hello'), 'Hej');
});

test('update uses a newer published file at once', async () =>
{
  publish([{ item: item('fi.json', 'fi', 'h1'), data: '{"hello":"Moi (OTA)"}' }]);

  let i18n = create();
  let ota = installOta(i18n, GUID, options);
  await ota.ready;
  assert.equal(i18n.global.t('hello'), 'Moi (OTA)');

  publish([{ item: item('fi.json', 'fi', 'h2'), data: '{"hello":"Moi (fixed)"}' }]);
  await ota.update();

  assert.equal(i18n.global.t('hello'), 'Moi (fixed)');
});

test('loadOtaMessages: a region uses its language, and an invalid file is null', async () =>
{
  publish([{ item: item('fi.json', 'fi', 'h1'), data: '{"hello":"Moi"}' }]);
  assert.deepEqual(await loadOtaMessages(GUID, 'fi-FI', options), { hello: 'Moi' });

  resetBrowser();
  resetOta();
  publish([{ item: item('fi.json', 'fi', 'h2'), data: '[1, 2]' }]);
  assert.equal(await loadOtaMessages(GUID, 'fi', options), null);
});

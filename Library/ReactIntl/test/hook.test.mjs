// useOtaMessages with React, React Intl, and a browser simulated by happy-dom
import { GlobalRegistrator } from '@happy-dom/global-registrator';

GlobalRegistrator.register();
globalThis.IS_REACT_ACT_ENVIRONMENT = true;

const { test, beforeEach, after } = await import('node:test');
const assert = (await import('node:assert/strict')).default;
const { GUID, publish, item, options, resetBrowser } = await import('./setup.mjs');
const { resetOta } = await import('@soluling/ota');
const { act, createElement: h } = await import('react');
const { createRoot } = await import('react-dom/client');
const { IntlProvider, FormattedMessage } = await import('react-intl');
const { useOtaMessages } = await import('../dist/index.js');

const OWN = { fi: { hello: 'Moi (own)' } };

after(() => GlobalRegistrator.unregister());

beforeEach(() =>
{
  resetBrowser();
  resetOta();
});

// The application: IntlProvider with the messages of the hook, rendered when they are ready
function App({ language, onUpdate })
{
  let { messages, ready, update } = useOtaMessages(GUID, language, OWN[language], options);

  onUpdate(update);

  if (!ready)
    return h('p', null, 'loading');

  return h(IntlProvider, { locale: language, defaultLocale: 'en', messages },
    h('p', null, h(FormattedMessage, { id: 'hello', defaultMessage: 'Hello' })));
}

async function render(language)
{
  let container = document.createElement('div');
  let root = createRoot(container);
  let update = null;

  await act(async () =>
  {
    root.render(h(App, { language, onUpdate: value => update = value }));
  });

  // Let the load finish
  await act(() => new Promise(resolve => setTimeout(resolve, 30)));

  return { container, root, getUpdate: () => update };
}

test('IntlProvider gets the published messages', async () =>
{
  publish([{ item: item('fi.json', 'fi', 'h1'), data: '{"hello":"Moi (OTA)"}' }]);

  let { container, root } = await render('fi');

  assert.equal(container.textContent, 'Moi (OTA)');
  await act(async () => root.unmount());
});

test('the own messages when nothing is published, and the original language', async () =>
{
  let fi = await render('fi');
  assert.equal(fi.container.textContent, 'Moi (own)');
  await act(async () => fi.root.unmount());

  let en = await render('en');
  assert.equal(en.container.textContent, 'Hello');
  await act(async () => en.root.unmount());
});

test('update uses a newer published file at once', async () =>
{
  publish([{ item: item('fi.json', 'fi', 'h1'), data: '{"hello":"Moi (OTA)"}' }]);

  let { container, root, getUpdate } = await render('fi');
  assert.equal(container.textContent, 'Moi (OTA)');

  publish([{ item: item('fi.json', 'fi', 'h2'), data: '{"hello":"Moi (fixed)"}' }]);

  await act(async () => getUpdate()());

  assert.equal(container.textContent, 'Moi (fixed)');
  await act(async () => root.unmount());
});

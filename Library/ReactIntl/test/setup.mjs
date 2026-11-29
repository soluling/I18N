// A stand-in for the browser and Soluling's servers: localStorage, navigator.languages, and fetch
// answered from a table of URLs, which records the requests.

export const GUID = '11111111-2222-3333-4444-555555555555';
export const CDN = 'https://cdn.test/artifacts';
export const API = 'https://api.test/api';

class MemoryStorage
{
  constructor() { this.items = new Map(); }
  getItem(key) { return this.items.has(key) ? this.items.get(key) : null; }
  setItem(key, value) { this.items.set(key, String(value)); }
  removeItem(key) { this.items.delete(key); }
  clear() { this.items.clear(); }
}

export const server = {
  routes: new Map(),
  requests: [],

  reset()
  {
    this.routes.clear();
    this.requests = [];
  },

  put(url, body, status = 200)
  {
    this.routes.set(url, { status, body: (typeof body === 'string') ? body : JSON.stringify(body) });
  },

  count(url)
  {
    return this.requests.filter(r => r === url).length;
  },
};

export function setLanguages(languages)
{
  Object.defineProperty(globalThis, 'navigator', { value: { languages, language: languages[0] }, configurable: true, writable: true });
}

// Defined, not assigned: a simulated browser (happy-dom) has these as read-only properties
function setGlobal(name, value)
{
  Object.defineProperty(globalThis, name, { value, configurable: true, writable: true });
}

export function resetBrowser()
{
  setGlobal('localStorage', new MemoryStorage());
  setLanguages(['fi-FI', 'fi', 'en']);
  server.reset();
}

setGlobal('fetch', async (url) =>
{
  url = String(url);
  server.requests.push(url);

  let route = server.routes.get(url);

  if (!route)
    return { ok: false, status: 404, text: async () => '', json: async () => null };

  return {
    ok: (route.status >= 200) && (route.status < 300),
    status: route.status,
    text: async () => route.body,
    json: async () => JSON.parse(route.body),
  };
});

export function item(fileName, language, hash)
{
  return { fileName, language, hash, size: 10, url: `${CDN}/12/${hash}/${fileName}` };
}

// Publishes files: the manifest on the CDN, and each file at its URL
export function publish(files)
{
  server.put(`${CDN}/${GUID}/manifest.json`, files.map(f => f.item));

  for (let f of files)
    server.put(f.item.url, f.data);
}

// Lets the background checks finish
export function settle()
{
  return new Promise(resolve => setTimeout(resolve, 20));
}

export const options = { cdnUrl: CDN, apiUrl: API };

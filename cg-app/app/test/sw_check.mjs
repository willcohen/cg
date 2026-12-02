// Copyright (c) 2026 Will Cohen
//
// Part of cg, under the Apache License v2.0 with LLVM Exceptions.
// See LICENSE for license information.
// SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

// Loads public/sw.js with a fake worker scope. The cache and the network both
// have a response for one URL, and the worker must answer with the network
// one, because sw.js does not change when a deploy changes the app.
import { readFileSync } from 'node:fs';

const src = readFileSync(new URL('../public/sw.js', import.meta.url), 'utf8');
const url = 'https://app.test/dist/cg-app.mjs';
const store = new Map([[url, 'old']]);
const handlers = {};
const self = {
  location: { origin: 'https://app.test' },
  addEventListener: (type, f) => { handlers[type] = f; },
  skipWaiting() {},
  clients: { claim() {} },
};
const response = (body) => ({ ok: true, body, clone() { return this; } });
const caches = {
  match: async (r) => {
    const k = typeof r === 'string' ? r : r.url;
    return store.has(k) ? response(store.get(k)) : undefined;
  },
  open: async () => ({ put: async (r, res) => store.set(r.url, res.body), addAll: async () => {} }),
  keys: async () => [],
  delete: async () => true,
};
const fetch = async () => response('new');
new Function('self', 'caches', 'fetch', 'Response', src)(self, caches, fetch, { error: () => null });

let answer;
handlers.fetch({ request: { method: 'GET', url, mode: 'cors' }, respondWith: (p) => { answer = p; } });
const res = await answer;
if (res.body !== 'new') {
  console.log(`FAIL: sw.js served "${res.body}" from the cache`);
  process.exit(1);
}
// runEach reads this line.
console.log('Ran 1 tests containing 1 assertions.');

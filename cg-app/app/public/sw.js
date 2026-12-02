// Copyright (c) 2026 Will Cohen
//
// Part of cg, under the Apache License v2.0 with LLVM Exceptions.
// See LICENSE for license information.
// SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception

// Offline service worker for the web PWA. index.html registers it only in a
// secure http(s) context. Same-origin GETs go to the network first, because
// this file does not change when a deploy changes the app. The cache answers
// only when the network fails, which lets an offline reload start.
// Cross-origin requests (the JVM backend, map tiles) go to the network.
const CACHE = 'cg-static-v1';
const CORE = ['./', './index.html', './manifest.webmanifest', './icon.svg',
              './dist/cg-app.mjs', './cg-bundled-browser.mjs', './css/styles.css'];

self.addEventListener('install', (e) => {
  e.waitUntil(caches.open(CACHE).then((c) => c.addAll(CORE)).then(() => self.skipWaiting()));
});

self.addEventListener('activate', (e) => {
  e.waitUntil(
    caches.keys()
      .then((ks) => Promise.all(ks.filter((k) => k !== CACHE).map((k) => caches.delete(k))))
      .then(() => self.clients.claim()),
  );
});

self.addEventListener('fetch', (e) => {
  const req = e.request;
  if (req.method !== 'GET') return;
  if (new URL(req.url).origin !== self.location.origin) return;
  e.respondWith(
    fetch(req).then((res) => {
      if (res.ok) { const copy = res.clone(); caches.open(CACHE).then((c) => c.put(req, copy)); }
      return res;
    }).catch(() => caches.match(req).then((hit) => hit
      || (req.mode === 'navigate' ? caches.match('./index.html') : Response.error()))),
  );
});

module Cloudflare.Site.InteractionCrypto where

interactionCryptoJs :: String
interactionCryptoJs =
  unlines
    [ "(function () {"
    , "  'use strict';"
    , "  const schema = 'LLAMBDA_ENCRYPTED_RESULT_V1';"
    , "  const encoder = new TextEncoder();"
    , "  const decoder = new TextDecoder();"
    , "  function encode(bytes) { let s = ''; bytes.forEach(function (b) { s += String.fromCharCode(b); }); return btoa(s).replace(/\\+/g, '-').replace(/\\//g, '_').replace(/=+$/, ''); }"
    , "  function decode(value) { const padded = value.replace(/-/g, '+').replace(/_/g, '/') + '==='.slice((value.length + 3) % 4); const s = atob(padded); return Uint8Array.from(s, function (c) { return c.charCodeAt(0); }); }"
    , "  async function createKey() { return crypto.subtle.generateKey({ name: 'AES-GCM', length: 256 }, true, ['encrypt', 'decrypt']); }"
    , "  async function exportKey(key) { return encode(new Uint8Array(await crypto.subtle.exportKey('raw', key))); }"
    , "  async function importKey(value) { if (!/^[A-Za-z0-9_-]{43}$/.test(value)) { throw new Error('Invalid interaction decryption key.'); } return crypto.subtle.importKey('raw', decode(value), 'AES-GCM', true, ['encrypt', 'decrypt']); }"
    , "  async function keyForInteraction(id) { const name = 'llambda-interaction-key:' + id; const saved = localStorage.getItem(name); if (saved) { return importKey(saved); } const key = await createKey(); localStorage.setItem(name, await exportKey(key)); return key; }"
    , "  async function encryptResult(key, resultId, result) { const iv = crypto.getRandomValues(new Uint8Array(12)); const aad = encoder.encode(schema + ':' + resultId); const plain = encoder.encode(JSON.stringify(result)); const cipher = await crypto.subtle.encrypt({ name: 'AES-GCM', iv: iv, additionalData: aad, tagLength: 128 }, key, plain); return { schema: schema, alg: 'A256GCM', iv: encode(iv), ciphertext: encode(new Uint8Array(cipher)) }; }"
    , "  async function decryptResult(key, resultId, envelope) { if (!envelope || envelope.schema !== schema || envelope.alg !== 'A256GCM') { throw new Error('Compilation report is not encrypted.'); } const aad = encoder.encode(schema + ':' + resultId); const plain = await crypto.subtle.decrypt({ name: 'AES-GCM', iv: decode(envelope.iv), additionalData: aad, tagLength: 128 }, key, decode(envelope.ciphertext)); return JSON.parse(decoder.decode(plain)); }"
    , "  function shareUrl(apiUrl, keyText) { const source = new URL(apiUrl, window.location.origin); const token = source.searchParams.get('share'); if (!token) { throw new Error('The site did not return a share authorization.'); } const url = new URL('/interaction-report.html', source.origin); url.searchParams.set('share', token); url.hash = keyText; return url.toString(); }"
    , "  window.LLambdaInteractionCrypto = { schema: schema, exportKey: exportKey, importKey: importKey, keyForInteraction: keyForInteraction, encryptResult: encryptResult, decryptResult: decryptResult, shareUrl: shareUrl };"
    , "}());"
    ]

interactionReportHtml :: String
interactionReportHtml =
  unlines
    [ "<!doctype html>"
    , "<html><head><meta charset=\"utf-8\"><meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">"
    , "<meta name=\"robots\" content=\"noindex,nofollow,noarchive\"><meta name=\"referrer\" content=\"no-referrer\">"
    , "<title>Encrypted llambda interaction</title><link rel=\"stylesheet\" href=\"/static/site.css\"></head>"
    , "<body><main><h1>Encrypted llambda interaction</h1><p id=\"report-state\">Decrypting compilation reports...</p><section id=\"report-inbox\"></section></main>"
    , "<script src=\"/static/interaction-crypto.js\"></script><script src=\"/static/interaction-report.js\"></script></body></html>"
    ]

interactionReportJs :: String
interactionReportJs =
  unlines
    [ "(async function () {"
    , "  'use strict';"
    , "  const state = document.getElementById('report-state');"
    , "  const inbox = document.getElementById('report-inbox');"
    , "  try {"
    , "    const token = new URL(window.location.href).searchParams.get('share') || '';"
    , "    const keyText = window.location.hash.slice(1);"
    , "    if (!token || !keyText) { throw new Error('This encrypted interaction URL is incomplete.'); }"
    , "    history.replaceState(null, '', window.location.pathname + window.location.search);"
    , "    const key = await window.LLambdaInteractionCrypto.importKey(keyText);"
    , "    const response = await fetch('/api/interactions?share=' + encodeURIComponent(token), { cache: 'no-store', referrerPolicy: 'no-referrer' });"
    , "    const payload = await response.json().catch(function () { return {}; });"
    , "    if (!response.ok || !payload.ok) { throw new Error(payload.error || 'Interaction is unavailable or revoked.'); }"
    , "    const results = Array.isArray(payload.interaction.results) ? payload.interaction.results : [];"
    , "    if (!results.length) { state.textContent = 'No encrypted compilation reports are available.'; return; }"
    , "    for (const entry of results.slice().reverse()) {"
    , "      const report = await window.LLambdaInteractionCrypto.decryptResult(key, entry.result_id, entry.result);"
    , "      const article = document.createElement('article'); const heading = document.createElement('h2');"
    , "      heading.textContent = (report.ok === false ? 'Failed' : 'Completed') + ' - ' + (report.summary || report.state || entry.result_id); article.appendChild(heading);"
    , "      (Array.isArray(report.diagnostics) ? report.diagnostics : []).forEach(function (diagnostic) { const line = document.createElement('pre'); line.textContent = typeof diagnostic === 'string' ? diagnostic : JSON.stringify(diagnostic, null, 2); article.appendChild(line); });"
    , "      inbox.appendChild(article);"
    , "    }"
    , "    state.textContent = 'Decrypted locally. The key was not sent to llambda.';"
    , "  } catch (error) { state.textContent = String(error && error.message ? error.message : error); inbox.replaceChildren(); }"
    , "}());"
    ]

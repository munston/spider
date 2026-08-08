(async function () {
  'use strict';
  const state = document.getElementById('report-state');
  const inbox = document.getElementById('report-inbox');
  try {
    const token = new URL(window.location.href).searchParams.get('share') || '';
    const keyText = window.location.hash.slice(1);
    if (!token || !keyText) { throw new Error('This encrypted interaction URL is incomplete.'); }
    history.replaceState(null, '', window.location.pathname + window.location.search);
    const key = await window.LLambdaInteractionCrypto.importKey(keyText);
    const response = await fetch('/api/interactions?share=' + encodeURIComponent(token), { cache: 'no-store', referrerPolicy: 'no-referrer' });
    const payload = await response.json().catch(function () { return {}; });
    if (!response.ok || !payload.ok) { throw new Error(payload.error || 'Interaction is unavailable or revoked.'); }
    const results = Array.isArray(payload.interaction.results) ? payload.interaction.results : [];
    if (!results.length) { state.textContent = 'No encrypted compilation reports are available.'; return; }
    for (const entry of results.slice().reverse()) {
      const report = await window.LLambdaInteractionCrypto.decryptResult(key, entry.result_id, entry.result);
      const article = document.createElement('article'); const heading = document.createElement('h2');
      heading.textContent = (report.ok === false ? 'Failed' : 'Completed') + ' ú ' + (report.summary || report.state || entry.result_id); article.appendChild(heading);
      (Array.isArray(report.diagnostics) ? report.diagnostics : []).forEach(function (diagnostic) { const line = document.createElement('pre'); line.textContent = typeof diagnostic === 'string' ? diagnostic : JSON.stringify(diagnostic, null, 2); article.appendChild(line); });
      inbox.appendChild(article);
    }
    state.textContent = 'Decrypted locally. The key was not sent to llambda.';
  } catch (error) { state.textContent = String(error && error.message ? error.message : error); inbox.replaceChildren(); }
}());

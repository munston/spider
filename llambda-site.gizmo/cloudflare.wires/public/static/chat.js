(function () {
  'use strict';
  const pane = document.querySelector('.chat-pane');
  const connectorState = document.getElementById('connector-state');
  const interactionState = document.getElementById('interaction-state');
  const shareButton = document.getElementById('interaction-share');
  const shareUrl = document.getElementById('interaction-share-url');
  const resultInbox = document.getElementById('result-inbox');
  const form = document.getElementById('chat-form');
  const input = document.getElementById('chat-input');
  const log = document.getElementById('chat-log');
  const status = document.getElementById('chat-status');
  const submit = document.getElementById('chat-submit');
  if (!pane || !connectorState || !interactionState || !shareButton || !shareUrl || !resultInbox || !form || !input || !log || !status || !submit) { return; }
  const installerUrl = pane.dataset.installer || '/install/llambda-local-connector-setup.cmd';
  const localOrigins = (pane.dataset.localOrigins || 'http://127.0.0.1:48731 http://localhost:48731').split(/\s+/).filter(Boolean);
  let currentUser = null;
  let connector = null;
  let connectorReady = false;
  let providerConfigured = false;
  let transcript = [];
  let interaction = null;
  let interactionKey = null;
  let relayBusy = false;

  function escapeHtml(value) {
    return String(value).replace(/[&<>"]/g, function (ch) {
      return ({ '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;' })[ch];
    });
  }

  function addMessage(role, text) {
    const article = document.createElement('article');
    article.className = 'chat-message ' + role;
    const body = document.createElement('p');
    body.textContent = text;
    article.appendChild(body);
    log.appendChild(article);
    log.scrollTop = log.scrollHeight;
  }

  async function interactionRequest(action, extra) {
    if (!currentUser) { throw new Error('Sign in first.'); }
    const token = await currentUser.getIdToken();
    const response = await fetch('/api/interactions', {
      method: 'POST',
      headers: { 'Content-Type': 'application/json', 'Authorization': 'Bearer ' + token },
      body: JSON.stringify(Object.assign({ action: action }, extra || {}))
    });
    const payload = await response.json().catch(function () { return { ok: false, error: 'invalid-site-response' }; });
    if (!response.ok || !payload.ok) { throw new Error(payload.error || 'Interaction request failed.'); }
    return payload;
  }

  async function renderInteraction(value) {
    interaction = value || interaction;
    if (!interaction) { return; }
    interactionState.textContent = interaction.id + ' - revision ' + interaction.revision;
    shareButton.disabled = false;
    const messages = Array.isArray(interaction.messages) ? interaction.messages.slice(-10).reverse() : [];
    const encryptedResults = Array.isArray(interaction.results) ? interaction.results.slice(-10).reverse() : [];
    const results = [];
    for (const entry of encryptedResults) {
      try {
        const report = await window.LLambdaInteractionCrypto.decryptResult(interactionKey, entry.result_id, entry.result);
        if (report && report.interaction_id === interaction.id) { results.push({ entry: entry, report: report }); }
      } catch (_error) {}
    }
    resultInbox.replaceChildren();
    if (!messages.length && !results.length) {
      const awaiting = document.createElement('article');
      const heading = document.createElement('strong');
      heading.textContent = 'Waiting for a patch';
      awaiting.appendChild(heading);
      const introduction = document.createElement('p');
      introduction.textContent = 'The connector is ready. Give the interaction link to your GPT so it can guide you through preparing and landing a patch.';
      awaiting.appendChild(introduction);
      const steps = document.createElement('ol');
      for (const instruction of [
        'Start the Windows local connector and keep this page open.',
        'Select Enable ChatGPT access (this mints a share token and registers it on the connector).',
        'Copy the interaction link into your GPT. Patches must use that link\'s share token as authorization.',
        'Tell the GPT what you want changed and ask it to prepare and land a patch.',
        'Keep this page and the connector open. Landing and compilation results will appear here.'
      ]) { const item = document.createElement('li'); item.textContent = instruction; steps.appendChild(item); }
      awaiting.appendChild(steps);
      resultInbox.appendChild(awaiting);
      return;
    }
    for (const message of messages) {
      let report = null;
      try { report = message.kind === 'landing-result' ? JSON.parse(message.text) : null; } catch (_error) {}
      const article = document.createElement('article');
      const heading = document.createElement('strong');
      heading.textContent = report ? ((report.ok === false ? 'Failed' : 'Completed') + ' - ' + (report.summary || message.kind)) : ('Verified connector message - ' + message.kind);
      article.appendChild(heading);
      const diagnostics = report && Array.isArray(report.diagnostics) ? report.diagnostics : [];
      diagnostics.forEach(function (diagnostic) { const line = document.createElement('pre'); line.textContent = typeof diagnostic === 'string' ? diagnostic : JSON.stringify(diagnostic, null, 2); article.appendChild(line); });
      if (!report) { const line = document.createElement('pre'); line.textContent = message.text; article.appendChild(line); }
      resultInbox.appendChild(article);
    }
    for (const item of results) {
      const entry = item.entry;
      const report = item.report;
      const article = document.createElement('article');
      const heading = document.createElement('strong');
      heading.textContent = (report.ok === false ? 'Failed' : 'Completed') + ' - ' + (report.summary || report.state || entry.result_id);
      article.appendChild(heading);
      const diagnostics = Array.isArray(report.diagnostics) ? report.diagnostics : [];
      diagnostics.forEach(function (diagnostic) { const line = document.createElement('pre'); line.textContent = typeof diagnostic === 'string' ? diagnostic : JSON.stringify(diagnostic, null, 2); article.appendChild(line); });
      resultInbox.appendChild(article);
    }
  }

  async function ensureInteraction() {
    if (!currentUser) { return; }
    try {
      const payload = await interactionRequest('ensure');
      interactionKey = await window.LLambdaInteractionCrypto.keyForInteraction(payload.interaction.id);
      await renderInteraction(payload.interaction);
      await registerConnectorIdentity();
      await relayResults();
    } catch (err) {
      interactionState.textContent = String(err && err.message ? err.message : err);
    }
  }

  async function refreshInteraction() {
    if (!currentUser) { return; }
    const token = await currentUser.getIdToken();
    const response = await fetch('/api/interactions', { headers: { 'Authorization': 'Bearer ' + token }, cache: 'no-store' });
    const payload = await response.json();
    if (response.ok && payload.ok) { await renderInteraction(payload.interaction); }
  }

  async function relayResults() {
    if (relayBusy || !currentUser || !connectorReady || !connector || !interaction) { return; }
    relayBusy = true;
    try {
      await registerConnectorIdentity();
      const messageResponse = await fetch(connector.origin + '/messages?interaction_id=' + encodeURIComponent(interaction.id), { cache: 'no-store', mode: 'cors' });
      const messagePayload = messageResponse.ok ? await messageResponse.json() : { messages: [] };
      const messages = Array.isArray(messagePayload.messages) ? messagePayload.messages : [];
      for (const message of messages) {
        await interactionRequest('upload-message', { message: message });
        const ack = await fetch(connector.origin + '/messages/' + encodeURIComponent(message.id) + '/ack', { method: 'POST', mode: 'cors' });
        if (!ack.ok) { throw new Error('The connector did not acknowledge signed message ' + message.id); }
      }
      const response = await fetch(connector.origin + '/results', { cache: 'no-store', mode: 'cors' });
      if (!response.ok) { return; }
      const payload = await response.json();
      const results = Array.isArray(payload.results)
        ? payload.results.filter(function (result) { return result && result.interaction_id === interaction.id; })
        : [];
      for (const result of results) {
        const resultId = 'local-' + String(result.id) + '-' + String(result.at || result.completed_at || 'undated');
        const encrypted = await window.LLambdaInteractionCrypto.encryptResult(interactionKey, resultId, result);
        await interactionRequest('upload-result', { result_id: resultId, result: encrypted });
        const resultAck = await fetch(connector.origin + '/results/' + encodeURIComponent(result.id) + '/ack', { method: 'POST', mode: 'cors' });
        if (!resultAck.ok) { throw new Error('The connector did not acknowledge result ' + result.id); }
      }
      if (messages.length || results.length) { await refreshInteraction(); }
    } catch (err) {
      console.error('llambda relay failed', err);
      if (interactionState) { interactionState.textContent = 'Relay failed: ' + String(err && err.message ? err.message : err); }
    } finally {
      relayBusy = false;
    }
  }

  async function registerConnectorIdentity() {
    if (!connectorReady || !connector || !interaction) { return; }
    const response = await fetch(connector.origin + '/interaction-key?interaction_id=' + encodeURIComponent(interaction.id), { cache: 'no-store', mode: 'cors' });
    if (response.status === 404) { return; }
    if (!response.ok) { throw new Error('The connector identity could not be read.'); }
    const payload = await response.json();
    if (!payload.public_key) { throw new Error('The connector identity has no public key.'); }
    await interactionRequest('register-connector-key', { public_key: payload.public_key });
  }

  async function registerInteractionAuthorization(urlOrToken) {
    if (!connectorReady || !connector) {
      throw new Error('Windows local connector is not running. Start it, click Check again, then Enable ChatGPT access.');
    }
    if (!interaction) {
      throw new Error('No interaction is open yet.');
    }
    if (!urlOrToken) {
      throw new Error('No share token to register.');
    }
    let authorization = urlOrToken;
    try {
      const parsed = new URL(urlOrToken, window.location.origin);
      const fromQuery = parsed.searchParams.get('share');
      if (fromQuery) { authorization = fromQuery; }
    } catch (_err) {
    }
    if (!authorization || authorization.length < 32) {
      throw new Error('Share URL is missing a valid share token.');
    }
    const response = await fetch(connector.origin + '/interaction-authorizations', {
      method: 'POST',
      mode: 'cors',
      headers: { 'Content-Type': 'application/json' },
      body: JSON.stringify({ interaction_id: interaction.id, authorization: authorization })
    });
    const payload = await response.json().catch(function () { return {}; });
    if (!response.ok || payload.ok === false) {
      throw new Error(payload.error || 'The local connector refused the interaction authorization.');
    }
    return { authorization: authorization, connector: payload };
  }

  shareButton.addEventListener('click', async function () {
    shareButton.disabled = true;
    shareUrl.value = '';
    try {
      if (!connectorReady || !connector) {
        throw new Error('Windows local connector is not running. Start it, click Check again, then Enable ChatGPT access.');
      }
      if (!interaction || !interactionKey) {
        throw new Error('No interaction is open yet. Sign in and wait for the interaction to load.');
      }
      interactionState.textContent = '1/3 Minting share token...';
      const payload = await interactionRequest('enable-share');
      if (!payload.share_url && !payload.share) {
        throw new Error('Site did not return a share token.');
      }
      interactionState.textContent = '2/3 Registering share token with the local connector...';
      const registered = await registerInteractionAuthorization(payload.share || payload.share_url);
      interactionState.textContent = '3/3 Building ChatGPT interaction URL...';
      const keyText = await window.LLambdaInteractionCrypto.exportKey(interactionKey);
      const apiShareUrl = payload.share_url || (window.location.origin + '/api/interactions?share=' + encodeURIComponent(registered.authorization));
      shareUrl.value = window.LLambdaInteractionCrypto.shareUrl(apiShareUrl, keyText);
      shareUrl.focus();
      shareUrl.select();
      const reprocessed = registered.connector && typeof registered.connector.downloads_reprocessed === 'number'
        ? registered.connector.downloads_reprocessed
        : null;
      interactionState.textContent =
        'ChatGPT access enabled. Share token registered on this machine'
        + (reprocessed !== null ? ' (connector re-scanned ' + reprocessed + ' download(s)).' : '.')
        + ' Copy the URL into your GPT — patches must use this share token as authorization.';
    } catch (err) {
      shareUrl.value = '';
      interactionState.textContent = String(err && err.message ? err.message : err);
    } finally {
      shareButton.disabled = !currentUser;
    }
  });

  function setConnectorState(kind, title, body) {
    connectorState.className = 'connector-state ' + kind;
    connectorState.innerHTML = '<strong>' + escapeHtml(title) + '</strong><span>' + escapeHtml(body) + '</span>';
    if (kind !== 'ready') {
      connectorState.innerHTML += '<div class="connector-actions"><a class="primary-link" href="' + installerUrl + '">Download Windows installer</a><button id="connector-retry" type="button">Check again</button></div>';
      const retry = document.getElementById('connector-retry');
      if (retry) { retry.addEventListener('click', probeConnector); }
    }
  }

  function updateSubmitState() {
    submit.disabled = !currentUser || !connectorReady || !providerConfigured;
    if (!currentUser) {
      status.innerHTML = 'Sign in first: <a href="/login.html">login</a>';
    } else if (!connectorReady) {
      status.textContent = 'Install the Windows connector';
    } else if (!providerConfigured) {
      status.textContent = 'Configure your provider key locally';
    } else {
      status.textContent = 'Ready on ' + connector.origin;
    }
  }

  async function probeConnector() {
    connector = null;
    connectorReady = false;
    providerConfigured = false;
    setConnectorState('checking', 'Checking Windows local connector', 'Looking for llambda-agent on this machine.');
    updateSubmitState();
    for (const origin of localOrigins) {
      try {
        const response = await fetch(origin + '/health', { method: 'GET', cache: 'no-store', mode: 'cors' });
        if (!response.ok) { continue; }
        const payload = await response.json().catch(function () { return {}; });
        connector = { origin: origin, health: payload };
        connectorReady = payload.ok !== false;
        providerConfigured = payload.providerConfigured !== false;
        if (connectorReady && providerConfigured) {
          setConnectorState('ready', 'Windows connector ready', 'Messages will run through the local llambda-agent connector on this machine.');
        } else if (connectorReady) {
          setConnectorState('missing', 'Provider key not configured', 'Open the Windows connector and add your provider API key. The hosted site does not receive the key.');
        }
        updateSubmitState();
        registerConnectorIdentity().catch(function () {});
        if (shareUrl.value) {
          registerInteractionAuthorization(shareUrl.value).then(function () {
            interactionState.textContent = 'Share token re-registered with the local connector.';
          }).catch(function (err) {
            interactionState.textContent = String(err && err.message ? err.message : err);
          });
        }
        relayResults();
        return;
      } catch (_err) {
      }
    }
    setConnectorState('missing', 'Windows local connector not found', 'Install the connector, then return to this page. Once it is running, your browser will send messages to local Atlas resources.');
    updateSubmitState();
  }

  firebase.auth().onAuthStateChanged(function (user) {
    currentUser = user;
    interaction = null;
    shareButton.disabled = !user;
    if (user) { ensureInteraction(); } else { interactionState.textContent = 'Sign in to open your interaction.'; }
    updateSubmitState();
  });

  form.addEventListener('submit', async function (event) {
    event.preventDefault();
    const message = input.value.trim();
    if (!message) { return; }
    if (!currentUser) {
      addMessage('system', 'Sign in before sending a llambda-agent message.');
      return;
    }
    if (!connectorReady || !connector) {
      addMessage('system', 'Windows local connector not found. Use the download link above, then click Check again.');
      await probeConnector();
      return;
    }
    if (!providerConfigured) {
      addMessage('system', 'Configure your provider API key in the Windows connector before sending messages.');
      return;
    }
    input.value = '';
    transcript.push({ role: 'user', content: message });
    addMessage('user', message);
    submit.disabled = true;
    status.textContent = 'Sending...';
    try {
      const token = await currentUser.getIdToken();
      const response = await fetch(connector.origin + '/chat', {
        method: 'POST',
        headers: {
          'Content-Type': 'application/json',
          'Authorization': 'Bearer ' + token
        },
        body: JSON.stringify({
          message,
          transcript,
          agent: pane.dataset.agent || 'llambda-agent',
          adapter: pane.dataset.adapter || 'batman-repl',
          browserOrigin: window.location.origin,
          firebaseIdToken: token
        })
      });
      const payload = await response.json().catch(function () { return { ok: false, reply: 'The local connector returned a non-JSON response.' }; });
      const reply = payload.reply || JSON.stringify(payload, null, 2);
      transcript.push({ role: 'assistant', content: reply });
      addMessage(payload.ok ? 'agent' : 'system', reply);
      status.textContent = payload.status || (payload.ok ? 'Ready' : 'Request failed');
    } catch (err) {
      const text = String(err && err.message ? err.message : err);
      addMessage('system', text);
      status.textContent = 'Request failed';
    } finally {
      updateSubmitState();
      input.focus();
    }
  });

  probeConnector();
  window.setInterval(relayResults, 4000);
}());

import * as bridge from '/api/interaction-bridge';

const state = document.getElementById('interaction-state');
const detail = document.getElementById('interaction-detail');
const boardUrlOut = document.getElementById('board-url');
const boardAccess = document.getElementById('board-access');
const connectorState = document.getElementById('connector-state');
const eventsList = document.getElementById('interaction-events');
const syncButton = document.getElementById('sync-button');
const chatgptButton = document.getElementById('chatgpt-button');
const boardDetail = document.getElementById('board-detail');
const boardLink = document.getElementById('board-link');

let idToken = null;

function renderEvents(events) {
  eventsList.textContent = '';
  if (!events.length) {
    const empty = document.createElement('li');
    empty.textContent = 'Nothing uploaded yet.';
    eventsList.appendChild(empty);
    return;
  }
  for (const event of events.slice().reverse()) {
    const item = document.createElement('li');
    const head = document.createElement('div');
    const verdict = event.ok === true ? 'OK' : event.ok === false ? 'FAILED' : '';
    head.textContent = event.at + '  ' + (event.target || '') + '  ' + verdict + '  ' + (event.summary || event.text || '');
    item.appendChild(head);
    for (const line of event.diagnostics || []) {
      const pre = document.createElement('pre');
      pre.textContent = line;
      item.appendChild(pre);
    }
    eventsList.appendChild(item);
  }
}

function renderInteraction(payload) {
  const enabled = payload.interaction.chatgptEnabled;
  boardUrlOut.textContent = payload.interaction.boardUrl;
  boardAccess.textContent = enabled
    ? 'Agent access: enabled. The board URL returns your recent messages.'
    : 'Agent access: off. The board URL returns 404 until you enable it.';
  boardLink.textContent = payload.interaction.boardUrl;
  boardLink.href = payload.interaction.boardUrl;
  boardDetail.hidden = !enabled;
  chatgptButton.textContent = enabled ? 'Disable agent access' : 'Enable agent access';
  renderEvents(payload.events || []);
}

async function refresh() {
  const payload = await bridge.interactionStatus(idToken);
  renderInteraction(payload);
  const health = await bridge.connectorHealth();
  connectorState.textContent = health.running
    ? 'Local connector: running'
    : 'Local connector: not detected. Start it to upload results.';
}

syncButton.addEventListener('click', async () => {
  syncButton.disabled = true;
  try {
    const outcome = await bridge.syncResults(idToken);
    connectorState.textContent = 'Uploaded ' + outcome.uploaded + ' result(s).';
    await refresh();
  } catch (err) {
    connectorState.textContent = 'Upload failed: ' + err.message;
  } finally {
    syncButton.disabled = false;
  }
});

chatgptButton.addEventListener('click', async () => {
  chatgptButton.disabled = true;
  try {
    const payload = await bridge.interactionStatus(idToken);
    if (payload.interaction.chatgptEnabled) {
      await bridge.disableChatgpt(idToken);
    } else {
      await bridge.enableChatgpt(idToken);
    }
    await refresh();
  } finally {
    chatgptButton.disabled = false;
  }
});

firebase.auth().onAuthStateChanged(async (user) => {
  if (!user) {
    state.textContent = 'Sign in to see your interaction.';
    detail.hidden = true;
    return;
  }
  idToken = await user.getIdToken();
  state.textContent = 'Signed in as ' + (user.email || user.uid);
  detail.hidden = false;
  await refresh();
});

(function () {
  'use strict';
  const form = document.getElementById('car-test-form');
  if (!form) { return; }
  const result = document.getElementById('result');
  const status = document.getElementById('auth-status');
  const submit = document.getElementById('submit-car-test');
  let currentUser = null;

  function setResult(value) { result.textContent = value; }
  function value(id) { return document.getElementById(id).value; }

  firebase.auth().onAuthStateChanged(function (user) {
    currentUser = user;
    submit.disabled = !user;
    status.innerHTML = user ? ('Signed in as ' + (user.email || user.uid)) : 'Sign in first: <a href="/login.html">login</a>';
  });

  form.addEventListener('submit', async function (event) {
    event.preventDefault();
    if (!currentUser) {
      setResult('Sign in before submitting a car implementation.');
      return;
    }
    const payload = {
      name: value('car-name'),
      mode: value('test-mode'),
      matrixSize: value('matrix-size'),
      datatype: value('datatype-block'),
      stateful: value('stateful-block'),
      parametric: value('parametric-block'),
      parameters: value('parameters-block')
    };
    setResult('Submitting car implementation...');
    submit.disabled = true;
    try {
      const token = await currentUser.getIdToken();
      const response = await fetch('/api/car-test', {
        method: 'POST',
        headers: {
          'Content-Type': 'application/json',
          'Authorization': 'Bearer ' + token
        },
        body: JSON.stringify(payload)
      });
      const text = await response.text();
      try {
        setResult(JSON.stringify(JSON.parse(text), null, 2));
      } catch (_) {
        setResult(text);
      }
    } catch (err) {
      setResult(String(err && err.message ? err.message : err));
    } finally {
      submit.disabled = !currentUser;
    }
  });
}());

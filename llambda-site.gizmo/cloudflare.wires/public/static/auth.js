(function () {
  "use strict";

const firebaseConfig = {
  apiKey: "AIzaSyCFTvloNhankB205Wm1RSONV-A0CwkVP44",
  authDomain: "llambda-70ed3.firebaseapp.com",
  projectId: "llambda-70ed3",
  storageBucket: "llambda-70ed3.firebasestorage.app",
  messagingSenderId: "447855018487",
  appId: "1:447855018487:web:db4343c0dae861efe56ef2",
  measurementId: "G-KKV8N19C9M"
};

const firebaseConfigured =
  firebaseConfig.apiKey.indexOf('REPLACE_WITH_') !== 0 &&
  firebaseConfig.authDomain.indexOf('REPLACE_WITH_') !== 0 &&
  firebaseConfig.projectId.indexOf('REPLACE_WITH_') !== 0 &&
  firebaseConfig.appId.indexOf('REPLACE_WITH_') !== 0;

const loginForm = document.getElementById('login-form');
const loginEmail = document.getElementById('login-email');
const loginPassword = document.getElementById('login-password');
const loginStatus = document.getElementById('login-status');
const loginSubmit = document.getElementById('login-submit');
const googleLogin = document.getElementById('google-login');
const createAccount = document.getElementById('create-account');
const resetPassword = document.getElementById('reset-password');
const accountState = document.getElementById('account-state');
const logoutButton = document.getElementById('logout-button');

if (!firebaseConfigured) {
  if (loginStatus) {
    loginStatus.textContent = 'Sign-in is not configured yet.';
  }
  setLoginDisabled(true);
  if (accountState) {
    accountState.textContent = 'Sign-in is not configured yet.';
  }
  if (logoutButton) {
    logoutButton.disabled = true;
  }
  return;
}

if (!firebase.apps.length) {
  firebase.initializeApp(firebaseConfig);
}

const auth = firebase.auth();

async function ensureInteractionFor(user) {
  const token = await user.getIdToken();
  const response = await fetch('/api/interactions', {
    method: 'POST',
    headers: { 'Content-Type': 'application/json', 'Authorization': 'Bearer ' + token },
    body: JSON.stringify({ action: 'ensure' })
  });
  const payload = await response.json().catch(function () { return {}; });
  if (!response.ok || !payload.ok) { throw new Error(payload.error || 'Could not create the llambda interaction.'); }
  return payload.interaction;
}

if (loginForm) {
  loginForm.addEventListener('submit', function (event) {
    event.preventDefault();
    const email = loginEmail.value.trim();
    const password = loginPassword.value;
    if (!email || !password) {
      setLoginStatus('Enter your email and password to sign in.');
      return;
    }
    setLoginDisabled(true);
    setLoginStatus('Signing in...');
    auth.signInWithEmailAndPassword(email, password)
      .then(function (credential) { return ensureInteractionFor(credential.user); })
      .then(function () { window.location.href = '/account.html'; })
      .catch(function (error) { setLoginStatus(authErrorMessage(error)); })
      .then(function () { setLoginDisabled(false); });
  });
}

if (createAccount) {
  createAccount.addEventListener('click', function () {
    const email = loginEmail.value.trim();
    const password = loginPassword.value;
    if (!email) {
      setLoginStatus('Enter an email before creating an account.');
      return;
    }
    if (!password) {
      setLoginStatus('Enter a password before creating an account.');
      return;
    }
    setLoginDisabled(true);
    setLoginStatus('Creating account...');
    auth.createUserWithEmailAndPassword(email, password)
      .then(function (credential) { return ensureInteractionFor(credential.user); })
      .then(function () { window.location.href = '/account.html'; })
      .catch(function (error) { setLoginStatus(authErrorMessage(error)); })
      .then(function () { setLoginDisabled(false); });
  });
}

if (resetPassword) {
  resetPassword.addEventListener('click', function () {
    const email = loginEmail.value.trim();
    if (!email) {
      setLoginStatus('Enter your email before requesting a password reset.');
      return;
    }
    setLoginDisabled(true);
    setLoginStatus('Sending password reset email...');
    auth.sendPasswordResetEmail(email)
      .then(function () { setLoginStatus('Password reset email sent.'); })
      .catch(function (error) { setLoginStatus(authErrorMessage(error)); })
      .then(function () { setLoginDisabled(false); });
  });
}

if (googleLogin) {
  googleLogin.addEventListener('click', function () {
    const provider = new firebase.auth.GoogleAuthProvider();
    setLoginDisabled(true);
    setLoginStatus('Opening Google sign-in...');
    auth.signInWithPopup(provider)
      .then(function (credential) { return ensureInteractionFor(credential.user); })
      .then(function () { window.location.href = '/account.html'; })
      .catch(function (error) { setLoginStatus(authErrorMessage(error)); })
      .then(function () { setLoginDisabled(false); });
  });
}

auth.onAuthStateChanged(function (user) {
  if (user && loginForm) {
    window.location.href = '/account.html';
    return;
  }
  if (!accountState) {
    return;
  }

  if (user) {
    accountState.textContent = 'Signed in as ' + (user.email || user.uid);
  } else {
    accountState.innerHTML = 'Not signed in. <a href="/login.html">Sign in</a>.';
  }
});

if (logoutButton) {
  logoutButton.addEventListener('click', function () {
    auth.signOut().then(function () {
      window.location.href = '/login.html';
    });
  });
}

function setLoginStatus(message) {
  if (loginStatus) {
    loginStatus.textContent = message;
  }
}

function setLoginDisabled(disabled) {
  [loginSubmit, googleLogin, createAccount, resetPassword].forEach(function (button) {
    if (button) { button.disabled = disabled; }
  });
}

function authErrorMessage(error) {
  const code = error && error.code ? error.code : '';
  switch (code) {
    case 'auth/user-not-found':
    case 'auth/wrong-password':
    case 'auth/invalid-credential':
      return 'Email or password was not recognised.';
    case 'auth/email-already-in-use':
      return 'An account already exists for this email. Use Sign in instead.';
    case 'auth/weak-password':
      return 'Choose a stronger password.';
    case 'auth/popup-closed-by-user':
      return 'Google sign-in was closed before completion.';
    default:
      return error && error.message ? error.message : 'Sign-in failed.';
  }
}
})();

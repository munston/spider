const firebaseConfig = {
  apiKey: "YOUR_FIREBASE_WEB_API_KEY",
  authDomain: "YOUR_PROJECT.firebaseapp.com",
  projectId: "YOUR_PROJECT_ID",
  appId: "YOUR_APP_ID"
};

firebase.initializeApp(firebaseConfig);

if (document.getElementById("firebaseui-auth-container")) {
  const ui = new firebaseui.auth.AuthUI(firebase.auth());

  ui.start("#firebaseui-auth-container", {
    signInOptions: [
      firebase.auth.GoogleAuthProvider.PROVIDER_ID,
      firebase.auth.EmailAuthProvider.PROVIDER_ID
    ],
    signInSuccessUrl: "/account.html"
  });
}

firebase.auth().onAuthStateChanged(async function (user) {
  const el = document.getElementById("account-state");

  if (!user) {
    if (el) el.innerText = "Not signed in.";
    return;
  }

  if (el) {
    el.innerText = "Signed in as " + user.email;
  }
});

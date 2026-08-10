(function () {
  'use strict';
  document.addEventListener('click', async function (event) {
    const button = event.target.closest('[data-copy-target]');
    if (!button) { return; }
    const target = document.getElementById(button.getAttribute('data-copy-target'));
    if (!target) { return; }
    target.focus();
    target.select();
    try {
      await navigator.clipboard.writeText(target.value);
      button.textContent = 'Copied';
      setTimeout(function () { button.textContent = 'Copy'; }, 1200);
    } catch (_) {
      document.execCommand('copy');
    }
  });
}());

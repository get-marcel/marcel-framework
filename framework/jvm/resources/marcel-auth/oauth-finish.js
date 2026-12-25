(() => {
  const msg = document.getElementById('msg');
  const errBox = document.getElementById('err');

  const appRoot = location.origin + location.pathname.replace(/\/auth\/oauth\/finish\/?$/, '/');
  const next = new URLSearchParams(location.search).get('next');

  const fail = (text) => {
    msg.style.display = 'none';
    // Build the node with the DOM API, never innerHTML: `text` derives from the URL fragment
    // (e.g. the marcel_oauth_error code), so interpolating it into HTML would be an XSS sink on the
    // app origin. The link points at the real sign-in route (../../auth/login from this page).
    errBox.textContent = `${text} `;
    const link = document.createElement('a');
    const signIn = new URL(`${appRoot}auth/login`);
    if (next) signIn.searchParams.set('next', next);
    link.href = signIn.href;
    link.textContent = '{{copy:framework.backToSignIn}}';
    errBox.appendChild(link);
    errBox.style.display = 'block';
  };

  // The broker redirected here with the result in the URL fragment (kept out of the Referer header
  // and server logs). Parse it, then exchange the assertion for an app session cookie.
  const params = new URLSearchParams(location.hash.replace(/^#/, ''));
  const assertion = params.get('marcel_assertion');
  const oauthError = params.get('marcel_oauth_error');

  // Browser-binding nonce echoed back in the query; consume it (single-use).
  const returnedNonce = new URLSearchParams(location.search).get('n');
  let expectedNonce = null;
  try {
    expectedNonce = sessionStorage.getItem('marcel_oauth_nonce');
    sessionStorage.removeItem('marcel_oauth_nonce');
  } catch (_) {
    // ignore — a missing store fails the check below, which is safe.
  }

  // Drop the fragment + query immediately so the assertion/nonce aren't left in the bar / history.
  history.replaceState(null, '', location.pathname);

  if (oauthError) {
    fail(`{{copy:framework.signInFailed}} (${oauthError}).`);
    return;
  }
  if (!assertion) {
    fail('{{copy:framework.missingSignInToken}}');
    return;
  }
  // This browser must be the one that STARTED the flow (it holds the matching nonce). A finish link
  // an attacker sends carries their nonce, which this browser never stored → refuse.
  if (!returnedNonce || !expectedNonce || returnedNonce !== expectedNonce) {
    fail('{{copy:framework.signInNotStartedHere}}');
    return;
  }

  (async () => {
    try {
      const response = await fetch(`${appRoot}__marcel/auth/oauth/complete`, {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({ assertion }),
      });
      const body = await response.json().catch(() => ({}));
      if (response.ok && body && body.token) {
        // The session JWT is now set as an httpOnly cookie. Persist only the non-secret user id as
        // a hint (same as the password login page), then enter the app.
        if (body.user && body.user.id) localStorage.setItem('marcel-uid', body.user.id);
        const { landingUrl } = await import('../landing.js');
        window.location.href = await landingUrl(next);
      } else {
        const code = (body && body.error) || `HTTP ${response.status}`;
        fail(`{{copy:framework.signInFailed}} (${code}).`);
      }
    } catch (e) {
      fail(`{{copy:framework.networkError}}: ${e.message}`);
    }
  })();
})();

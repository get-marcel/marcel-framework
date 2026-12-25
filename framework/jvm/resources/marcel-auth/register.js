(() => {
  const form = document.getElementById('f');
  const btn = document.getElementById('go');
  const errBox = document.getElementById('err');

  const showError = (msg) => {
    errBox.textContent = msg;
    errBox.style.display = 'block';
  };

  const next = new URLSearchParams(location.search).get('next');
  const signInLink = document.querySelector('a[href="login"]');
  if (signInLink && next) {
    const target = new URL(signInLink.href);
    target.searchParams.set('next', next);
    signInLink.href = target.href;
  }

  // If registration is closed, swap the form for an explanatory message up front
  // rather than letting the user fill it in and hit a REGISTRATION_CLOSED 403.
  (async () => {
    try {
      const response = await fetch('../__marcel/auth/config');
      if (!response.ok) return;
      const cfg = await response.json();
      if (cfg && cfg.allowPublicRegistration === false) {
        form.style.display = 'none';
        const closed = document.getElementById('closed');
        if (closed) closed.style.display = 'block';
      }
    } catch (_) {
      // ignore — leave the form visible on failure
    }
  })();

  const errorMessages = {
    REGISTRATION_CLOSED: '{{copy:framework.registrationDisabled}}',
    UNIQUENESS_VIOLATION: '{{copy:framework.emailAlreadyRegistered}}',
    PASSWORD_TOO_SHORT: '{{copy:framework.passwordAtLeastEight}}'
  };

  form.addEventListener('submit', async (ev) => {
    ev.preventDefault();
    errBox.style.display = 'none';
    btn.disabled = true;
    const email = document.getElementById('email').value.trim();
    const password = document.getElementById('password').value;
    try {
      const response = await fetch('../__marcel/auth/register', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({ email, password })
      });
      const body = await response.json();
      if (response.ok && body && body.token) {
        // The JWT is set by the server as an httpOnly cookie (unreadable by JS). Persist only the
        // non-secret user id as a session hint for the app shell; the token never reaches JS.
        if (body.user && body.user.id) localStorage.setItem('marcel-uid', body.user.id);
        const { landingUrl } = await import('./landing.js');
        window.location.href = await landingUrl(next);
        return;
      }
      const code = (body && body.error)
        || (body && body.errors && body.errors[0] && body.errors[0].code)
        || `HTTP ${response.status}`;
      showError(errorMessages[code] || code);
    } catch (e) {
      showError(`{{copy:framework.networkError}}: ${e.message}`);
    } finally {
      btn.disabled = false;
    }
  });
})();

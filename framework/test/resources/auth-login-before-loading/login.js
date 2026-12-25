(() => {
  const form = document.getElementById('f');
  const btn = document.getElementById('go');
  const errBox = document.getElementById('err');

  const showError = (msg) => {
    errBox.textContent = msg;
    errBox.style.display = 'block';
  };

  const appRoot = location.origin + location.pathname.replace(/\/auth\/login\/?$/, '/');
  const oauthNonce =
    (window.crypto && window.crypto.randomUUID && window.crypto.randomUUID()) ||
    String(Date.now()) + Math.random().toString(36).slice(2);
  try {
    sessionStorage.setItem('marcel_oauth_nonce', oauthNonce);
  } catch (_) {
  }
  const finishUrl = appRoot + 'auth/oauth/finish?n=' + encodeURIComponent(oauthNonce);

  const PROVIDER_LABELS = {
    google: '{{copy:framework.continueWithGoogle}}',
    github: '{{copy:framework.continueWithGitHub}}'
  };
  const OTHER_PROVIDER_LABEL = '{{copy:framework.continueWithProvider}}';

  const renderSocial = (cfg, { withSeparator } = { withSeparator: true }) => {
    if (!cfg.oauthStartUrl || !Array.isArray(cfg.loginMethods)) return;
    const providers = cfg.loginMethods.filter((m) => m === 'google' || m === 'github');
    if (providers.length === 0) return;
    const container = document.getElementById('social');
    if (!container) return;
    const ret = encodeURIComponent(finishUrl);
    const appParam = cfg.oauthAppId ? `&app=${encodeURIComponent(cfg.oauthAppId)}` : '';
    if (withSeparator) {
      const sep = document.createElement('div');
      sep.className = 'sep';
      sep.textContent = '{{copy:framework.or}}';
      container.appendChild(sep);
    }
    for (const provider of providers) {
      const a = document.createElement('a');
      a.className = 'social-btn';
      a.href = `${cfg.oauthStartUrl}/${provider}/start?return=${ret}${appParam}`;
      a.target = '_top';
      a.textContent =
        PROVIDER_LABELS[provider] || OTHER_PROVIDER_LABEL.replace('{provider}', provider);
      container.appendChild(a);
    }
    container.style.display = 'block';
  };

  (async () => {
    try {
      const response = await fetch('../__marcel/auth/config');
      if (!response.ok) return;
      const cfg = await response.json();
      const emailEnabled =
        !cfg || !Array.isArray(cfg.loginMethods) || cfg.loginMethods.includes('email');
      if (!emailEnabled) form.style.display = 'none';
      if (cfg && cfg.canResetPassword === true && emailEnabled) {
        const forgotPasswordLink = document.getElementById('forgot-password-link');
        if (forgotPasswordLink) forgotPasswordLink.style.display = '';
      }
      if (cfg && cfg.allowPublicRegistration && emailEnabled) {
        const alt = document.getElementById('alt');
        if (alt) alt.style.display = '';
      }
      if (cfg) renderSocial(cfg, { withSeparator: emailEnabled });
    } catch (_) {
    }
  })();

  form.addEventListener('submit', async (ev) => {
    ev.preventDefault();
    errBox.style.display = 'none';
    btn.disabled = true;
    const email = document.getElementById('email').value.trim();
    const password = document.getElementById('password').value;
    try {
      const response = await fetch('../__marcel/auth/login', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({ email, password })
      });
      const body = await response.json();
      if (response.ok && body && body.token) {
        if (body.user && body.user.id) localStorage.setItem('marcel-uid', body.user.id);
        const { landingUrl } = await import('./landing.js');
        window.location.href = await landingUrl();
      } else {
        const code = (body && body.error) || `HTTP ${response.status}`;
        showError(code === 'INVALID_CREDENTIALS' ? '{{copy:framework.wrongEmailOrPassword}}' : code);
      }
    } catch (e) {
      showError(`{{copy:framework.networkError}}: ${e.message}`);
    } finally {
      btn.disabled = false;
    }
  });
})();

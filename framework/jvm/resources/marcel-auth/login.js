(() => {
  const form = document.getElementById('f');
  const btn = document.getElementById('go');
  const errBox = document.getElementById('err');

  const showError = (msg) => {
    errBox.textContent = msg;
    errBox.style.display = 'block';
  };

  const next = new URLSearchParams(location.search).get('next');
  for (const id of ['forgot-password-link', 'alt']) {
    const container = document.getElementById(id);
    const link = container && container.querySelector('a');
    if (link && next) {
      const target = new URL(link.href);
      target.searchParams.set('next', next);
      link.href = target.href;
    }
  }
  // The finish page requires the nonce held by the browser that started login.
  const oauthNonce =
    (window.crypto && window.crypto.randomUUID && window.crypto.randomUUID()) ||
    String(Date.now()) + Math.random().toString(36).slice(2);
  try {
    sessionStorage.setItem('marcel_oauth_nonce', oauthNonce);
  } catch (_) {
    // Without the stored nonce, the finish page refuses the login.
  }
  const finishUrl = new URL('oauth/finish', location.href);
  finishUrl.searchParams.set('n', oauthNonce);
  if (next) finishUrl.searchParams.set('next', next);

  const PROVIDER_LABELS = {
    google: '{{copy:framework.continueWithGoogle}}',
    github: '{{copy:framework.continueWithGitHub}}'
  };
  const socialProviders = Object.keys(PROVIDER_LABELS);
  const isSocialProvider = (method) =>
    socialProviders.includes(method);

  const renderSocial = (cfg, { withSeparator } = { withSeparator: true }) => {
    const providers = cfg.loginMethods.filter(isSocialProvider);
    if (providers.length === 0) return;
    const container = document.getElementById('social');
    if (!container) return;
    const ret = encodeURIComponent(finishUrl.href);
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
      // Providers refuse iframe navigation; start OAuth in the top-level page.
      a.target = '_top';
      if (provider === 'google') {
        const icon = document.createElementNS('http://www.w3.org/2000/svg', 'svg');
        icon.setAttribute('viewBox', '0 0 48 48');
        icon.setAttribute('width', '20');
        icon.setAttribute('height', '20');
        icon.setAttribute('aria-hidden', 'true');
        icon.setAttribute('focusable', 'false');
        const paths = [
          ['#4285F4', 'M43.61 24.46c0-1.36-.12-2.66-.35-3.92H24v7.42h11a9.4 9.4 0 0 1-4.08 6.18v5.14h6.61c3.87-3.56 6.08-8.8 6.08-14.82z'],
          ['#34A853', 'M24 44c5.5 0 10.11-1.82 13.48-4.93l-6.61-5.14c-1.83 1.23-4.17 1.98-6.87 1.98-5.31 0-9.82-3.58-11.43-8.4H5.75v5.29A20 20 0 0 0 24 44z'],
          ['#FBBC05', 'M12.57 27.51A12 12 0 0 1 11.93 24c0-1.22.21-2.4.62-3.51V15.2h-6.8A20 20 0 0 0 4 24c0 3.23.77 6.29 2.14 9l6.43-5.49z'],
          ['#EA4335', 'M24 12.09c3 0 5.68 1.03 7.8 3.05l5.85-5.85A19.6 19.6 0 0 0 24 4 20 20 0 0 0 5.75 15.2l6.82 5.29c1.61-4.82 6.12-8.4 11.43-8.4z']
        ];
        for (const [fill, outline] of paths) {
          const path = document.createElementNS('http://www.w3.org/2000/svg', 'path');
          path.setAttribute('fill', fill);
          path.setAttribute('d', outline);
          icon.appendChild(path);
        }
        a.appendChild(icon);
      }
      const label = document.createElement('span');
      label.textContent = PROVIDER_LABELS[provider];
      a.appendChild(label);
      container.appendChild(a);
    }
    container.style.display = 'block';
    if (!withSeparator) container.querySelector('a').focus();
  };

  // HTML overrides may predate the bundled script's state controls.
  let loading = document.getElementById('config-loading');
  if (!loading) {
    loading = document.createElement('div');
    loading.id = 'config-loading';
    loading.setAttribute('role', 'status');
    const progress = document.createElement('progress');
    progress.setAttribute('aria-hidden', 'true');
    const label = document.createElement('span');
    label.textContent = '{{copy:framework.loading}}';
    loading.appendChild(progress);
    loading.appendChild(label);
    form.before(loading);
  }
  let configError = document.getElementById('config-error');
  if (!configError) {
    configError = document.createElement('div');
    configError.id = 'config-error';
    configError.hidden = true;
    const message = document.createElement('p');
    message.setAttribute('role', 'alert');
    message.textContent = '{{copy:framework.loginMethodsLoadFailed}}';
    configError.appendChild(message);
    form.before(configError);
  }
  let retry = document.getElementById('retry-config');
  if (!retry) {
    retry = document.createElement('button');
    retry.id = 'retry-config';
    retry.type = 'button';
    retry.textContent = '{{copy:framework.tryAgain}}';
    configError.appendChild(retry);
  }

  const isNonEmptyString = (value) => {
    const boxedValue = Object(value);
    return boxedValue !== value && boxedValue instanceof String && value.length > 0;
  };
  const isBoolean = (value) => value === true || value === false;

  const loadConfig = async () => {
    form.hidden = true;
    form.style.display = 'none';
    loading.hidden = false;
    configError.hidden = true;
    retry.disabled = true;
    const controller = new AbortController();
    const timeout = setTimeout(() => controller.abort(), 15000);
    try {
      const response = await fetch('../__marcel/auth/config', { signal: controller.signal });
      if (!response.ok) throw new Error('Login configuration unavailable');
      const cfg = await response.json();
      if (
        !cfg || !Array.isArray(cfg.loginMethods) || cfg.loginMethods.length === 0 ||
        !cfg.loginMethods.every((method) => method === 'email' || isSocialProvider(method)) ||
        !isBoolean(cfg.canResetPassword) ||
        !isBoolean(cfg.allowPublicRegistration) ||
        (cfg.loginMethods.some((method) => method !== 'email') &&
          !isNonEmptyString(cfg.oauthStartUrl))
      ) throw new Error('Invalid login configuration');
      const emailEnabled = cfg.loginMethods.includes('email');
      renderSocial(cfg, { withSeparator: emailEnabled });
      form.hidden = !emailEnabled;
      form.style.display = emailEnabled ? '' : 'none';
      const forgotPasswordLink = document.getElementById('forgot-password-link');
      if (forgotPasswordLink) {
        forgotPasswordLink.style.display = cfg.canResetPassword && emailEnabled ? '' : 'none';
      }
      const registrationLink = document.getElementById('alt');
      if (registrationLink) {
        registrationLink.style.display = cfg.allowPublicRegistration && emailEnabled ? '' : 'none';
      }
      if (emailEnabled) document.getElementById('email').focus();
    } catch (_) {
      configError.hidden = false;
    } finally {
      clearTimeout(timeout);
      loading.hidden = true;
      retry.disabled = false;
      if (!configError.hidden) retry.focus();
    }
  };
  retry.addEventListener('click', loadConfig);
  loadConfig();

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
        // JS reads the user hint; the token stays in an httpOnly cookie.
        if (body.user && body.user.id) localStorage.setItem('marcel-uid', body.user.id);
        const { landingUrl } = await import('./landing.js');
        window.location.href = await landingUrl(next);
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

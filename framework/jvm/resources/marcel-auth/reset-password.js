(() => {
  const resetPasswordForm = document.getElementById('reset-password-form');
  const submitButton = document.getElementById('submit-button');
  const errorMessage = document.getElementById('error-message');
  const unusableLinkPanel = document.getElementById('unusable-link-panel');
  const newLinkButton = document.getElementById('new-link-button');
  const unusableLinkMessage = document.getElementById('unusable-link-message');

  const showError = (message) => {
    errorMessage.textContent = message;
    errorMessage.style.display = 'block';
  };

  const showUnusableLink = async (message) => {
    resetPasswordForm.style.display = 'none';
    unusableLinkMessage.textContent = message;
    unusableLinkPanel.style.display = 'block';
    const canRequestLink = await fetch('../__marcel/auth/config')
      .then((response) => response.json())
      .then((config) => config.canResetPassword)
      .catch(() => true);
    if (canRequestLink) newLinkButton.style.display = '';
  };

  const showFailureByErrorCode = {
    RESET_LINK_INVALID: () => showUnusableLink('{{copy:framework.resetLinkInvalid}}'),
    RESET_LINK_EXPIRED: () => showUnusableLink('{{copy:framework.resetLinkExpired}}'),
    RESET_LINK_USED: () => showUnusableLink('{{copy:framework.resetLinkUsed}}'),
    PASSWORD_TOO_SHORT: () => showError('{{copy:framework.passwordAtLeastEight}}')
  };
  const showServerError = () => showError('{{copy:framework.serverError}}');

  // The fragment keeps the token out of server logs; read it, then drop it.
  const token = new URLSearchParams(location.hash.replace(/^#/, '')).get('token');
  history.replaceState(null, '', location.pathname + location.search);
  if (!token) showFailureByErrorCode.RESET_LINK_INVALID();

  resetPasswordForm.addEventListener('submit', async (submitEvent) => {
    submitEvent.preventDefault();
    errorMessage.style.display = 'none';
    const newPassword = document.getElementById('new-password').value;
    const passwordConfirmation = document.getElementById('password-confirmation').value;
    if (newPassword.length < 8) {
      showError('{{copy:framework.passwordAtLeastEight}}');
      return;
    }
    if (newPassword !== passwordConfirmation) {
      showError('{{copy:framework.passwordsDoNotMatch}}');
      return;
    }
    submitButton.disabled = true;
    try {
      const response = await fetch('../__marcel/auth/reset-password', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({ token, newPassword })
      });
      const body = await response.json().catch(() => ({}));
      if (response.ok && body && body.token) {
        // Like login: the cookie is httpOnly; keep only the user id as a hint.
        if (body.user && body.user.id) localStorage.setItem('marcel-uid', body.user.id);
        const { landingUrl } = await import('./landing.js');
        window.location.href = await landingUrl();
        return;
      }
      (showFailureByErrorCode[body && body.error] || showServerError)();
    } catch (_) {
      showError('{{copy:framework.networkError}}');
    } finally {
      submitButton.disabled = false;
    }
  });
})();

(() => {
  const forgotPasswordForm = document.getElementById('forgot-password-form');
  const submitButton = document.getElementById('submit-button');
  const errorMessage = document.getElementById('error-message');
  const resetLinkSentNotice = document.getElementById('reset-link-sent-notice');

  const next = new URLSearchParams(location.search).get('next');
  const signInLink = document.querySelector('a[href="login"]');
  if (signInLink && next) {
    const target = new URL(signInLink.href);
    target.searchParams.set('next', next);
    signInLink.href = target.href;
  }

  const showError = (message) => {
    errorMessage.textContent = message;
    errorMessage.style.display = 'block';
  };

  const errorMessagesByStatus = {
    403: '{{copy:framework.passwordResetNotAvailable}}',
    429: '{{copy:framework.tooManyAttempts}}'
  };

  forgotPasswordForm.addEventListener('submit', async (submitEvent) => {
    submitEvent.preventDefault();
    errorMessage.style.display = 'none';
    submitButton.disabled = true;
    const email = document.getElementById('email').value.trim();
    try {
      const response = await fetch('../__marcel/auth/forgot-password', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({ email })
      });
      if (response.status === 202) {
        forgotPasswordForm.style.display = 'none';
        resetLinkSentNotice.style.display = 'block';
        return;
      }
      showError(errorMessagesByStatus[response.status] || '{{copy:framework.serverError}}');
    } catch (_) {
      showError('{{copy:framework.networkError}}');
    } finally {
      submitButton.disabled = false;
    }
  });
})();

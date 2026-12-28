(() => {
  const acceptInvitationForm = document.getElementById('accept-invitation-form');
  const passwordFields = document.getElementById('password-fields');
  const submitButton = document.getElementById('submit-button');
  const errorMessage = document.getElementById('error-message');
  const acceptedPanel = document.getElementById('accepted-panel');
  const unusableLinkPanel = document.getElementById('unusable-link-panel');
  const unusableLinkMessage = document.getElementById('unusable-link-message');

  const showError = (message) => {
    errorMessage.textContent = message;
    errorMessage.style.display = 'block';
  };

  const showUnusableLink = (message) => {
    acceptInvitationForm.style.display = 'none';
    unusableLinkMessage.textContent = message;
    unusableLinkPanel.style.display = 'block';
  };

  const firstErrorCode = (body) =>
    body && Array.isArray(body.errors) && body.errors[0] ? body.errors[0].code : undefined;

  const showFailureByErrorCode = {
    INVITATION_LINK_INVALID: () => showUnusableLink('{{copy:framework.invitationLinkInvalid}}'),
    INVITATION_LINK_STALE: () => showUnusableLink('{{copy:framework.invitationLinkReplaced}}'),
    INVITATION_LINK_EXPIRED: () => showUnusableLink('{{copy:framework.invitationLinkExpired}}'),
    ACCOUNT_DISABLED: () => showUnusableLink('{{copy:framework.accountDisabled}}'),
    PASSWORD_TOO_SHORT: () => showError('{{copy:framework.passwordAtLeastEight}}')
  };
  const showServerError = () => showError('{{copy:framework.serverError}}');

  // The fragment keeps the token out of server logs; read it, then drop it.
  const token = new URLSearchParams(location.hash.replace(/^#/, '')).get('token');
  history.replaceState(null, '', location.pathname + location.search);
  if (!token) showFailureByErrorCode.INVITATION_LINK_INVALID();

  const isPasswordEnabled = fetch('../__marcel/auth/config')
    .then((response) => (response.ok ? response.json() : Promise.reject(new Error('config'))))
    .then((cfg) => cfg.loginMethods.includes('email'));
  isPasswordEnabled.then(
    (isEnabled) => {
      if (!isEnabled) return;
      passwordFields.style.display = 'block';
      submitButton.textContent = '{{copy:framework.setPasswordAndJoin}}';
    },
    () => {
      submitButton.disabled = true;
      showServerError();
    }
  );

  acceptInvitationForm.addEventListener('submit', async (submitEvent) => {
    submitEvent.preventDefault();
    errorMessage.style.display = 'none';
    const isPasswordRequired = await isPasswordEnabled.catch(() => null);
    if (isPasswordRequired === null) {
      showServerError();
      return;
    }
    const newPassword = document.getElementById('new-password').value;
    const passwordConfirmation = document.getElementById('password-confirmation').value;
    if (isPasswordRequired && newPassword.length < 8) {
      showError('{{copy:framework.passwordAtLeastEight}}');
      return;
    }
    if (isPasswordRequired && newPassword !== passwordConfirmation) {
      showError('{{copy:framework.passwordsDoNotMatch}}');
      return;
    }
    submitButton.disabled = true;
    try {
      const response = await fetch('../__marcel/auth/accept-invitation', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify(isPasswordRequired ? { token, newPassword } : { token })
      });
      const body = await response.json().catch(() => ({}));
      if (response.ok && body && body.token) {
        // Like login: the cookie is httpOnly; keep only the user id as a hint.
        if (body.user && body.user.id) localStorage.setItem('marcel-uid', body.user.id);
        window.location.href = '../{{signedInPath}}';
        return;
      }
      if (response.ok) {
        acceptInvitationForm.style.display = 'none';
        acceptedPanel.style.display = 'block';
        return;
      }
      const showFailure =
        showFailureByErrorCode[firstErrorCode(body)] ||
        showFailureByErrorCode[body && body.error] ||
        showServerError;
      showFailure();
    } catch (_) {
      showError('{{copy:framework.networkError}}');
    } finally {
      submitButton.disabled = false;
    }
  });
})();

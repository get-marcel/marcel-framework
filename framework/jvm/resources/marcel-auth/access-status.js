(async () => {
  const { appRoot, destinationUrl, withNext } = await import('./landing.js');
  const next = new URLSearchParams(location.search).get('next');
  const statusTitle = document.getElementById('status-title');
  const statusBody = document.getElementById('status-body');
  const requestButton = document.getElementById('request-button');
  const signOutButton = document.getElementById('sign-out-button');
  const errorMessage = document.getElementById('error-message');

  const pollIntervalMillis = 5000;

  const noAccessView = {
    title: '{{copy:framework.accessNoneTitle}}',
    body: '{{copy:framework.accessNoneBody}}'
  };
  const viewByStanding = {
    AwaitingApproval: {
      title: '{{copy:framework.accessWaitingTitle}}',
      body: '{{copy:framework.accessWaitingBody}}'
    },
    Invited: {
      title: '{{copy:framework.accessInvitedTitle}}',
      body: '{{copy:framework.accessInvitedBody}}'
    },
    Declined: {
      title: '{{copy:framework.accessDeclinedTitle}}',
      body: '{{copy:framework.accessDeclinedBody}}',
      requestLabel: '{{copy:framework.requestAccessAgain}}'
    },
    NeverAdmitted: {
      title: '{{copy:framework.requestAccess}}',
      body: '{{copy:framework.accessRequestBody}}',
      requestLabel: '{{copy:framework.requestAccess}}'
    },
    Removed: noAccessView,
    Blocked: noAccessView
  };

  const showError = (message) => {
    errorMessage.textContent = message;
    errorMessage.style.display = 'block';
  };

  let isSigningOut = false;
  const leaveFor = (url) => {
    if (!isSigningOut) window.location.href = url;
  };

  const render = (status) => {
    if (status.standing === 'Active') {
      leaveFor(destinationUrl(next));
      return;
    }
    const view = viewByStanding[status.standing] || noAccessView;
    statusTitle.textContent = view.title;
    document.title = view.title;
    statusBody.textContent = view.body;
    requestButton.style.display = view.requestLabel && status.canRequestAccess ? 'block' : 'none';
    if (view.requestLabel) requestButton.textContent = view.requestLabel;
  };

  const goToSignIn = () => {
    leaveFor(withNext(appRoot + 'auth/login', next));
  };

  const refresh = async () => {
    try {
      const response = await fetch('../__marcel/auth/membership');
      if (response.status === 401) {
        goToSignIn();
        return;
      }
      if (response.ok) render(await response.json());
    } catch (_) {
      // The next poll tries again.
    }
  };

  requestButton.addEventListener('click', async () => {
    errorMessage.style.display = 'none';
    requestButton.disabled = true;
    try {
      const response = await fetch('../__marcel/auth/request-access', { method: 'POST' });
      if (response.ok) {
        render(await response.json());
      } else if (response.status === 401) {
        goToSignIn();
      } else {
        const body = await response.json().catch(() => ({}));
        const refusal = body && Array.isArray(body.errors) ? body.errors[0] : undefined;
        showError(refusal && refusal.message ? refusal.message : '{{copy:framework.serverError}}');
        await refresh();
      }
    } catch (_) {
      showError('{{copy:framework.networkError}}');
    } finally {
      requestButton.disabled = false;
    }
  });

  signOutButton.addEventListener('click', async () => {
    isSigningOut = true;
    clearInterval(poll);
    try {
      await fetch('../__marcel/auth/logout', { method: 'POST' });
      localStorage.removeItem('marcel-uid');
    } finally {
      window.location.href = appRoot + 'auth/login';
    }
  });

  refresh();
  const poll = setInterval(refresh, pollIntervalMillis);
})();

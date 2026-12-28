(() => {
  const errorMessage = document.getElementById('error-message');
  const noticeMessage = document.getElementById('notice-message');
  const inviteSection = document.getElementById('invite-section');
  const inviteForm = document.getElementById('invite-form');
  const inviteEmail = document.getElementById('invite-email');
  const inviteRoles = document.getElementById('invite-roles');
  const inviteButton = document.getElementById('invite-button');
  const emptyMessage = document.getElementById('empty-message');
  const peopleList = document.getElementById('people');
  const confirmDialog = document.getElementById('confirm-dialog');
  const confirmTitle = document.getElementById('confirm-title');
  const confirmBody = document.getElementById('confirm-body');
  const confirmRoles = document.getElementById('confirm-roles');
  const confirmButton = document.getElementById('confirm-button');
  const cancelButton = document.getElementById('cancel-button');

  const appRoot = location.origin + location.pathname.replace(/\/auth\/.*$/, '/');
  const peopleApi = appRoot + '__marcel/auth/api/people';

  const standingLabels = {
    Active: '{{copy:framework.peopleStandingActive}}',
    Invited: '{{copy:framework.peopleStandingInvited}}',
    AwaitingApproval: '{{copy:framework.accessWaitingTitle}}',
    Removed: '{{copy:framework.peopleStandingRemoved}}',
    Declined: '{{copy:framework.peopleStandingDeclined}}',
    Blocked: '{{copy:framework.peopleStandingBlocked}}',
    NeverAdmitted: '{{copy:framework.accessNoneTitle}}'
  };
  const deliveryLabels = {
    Pending: '{{copy:framework.peopleDeliveryPending}}',
    Sent: '{{copy:framework.peopleDeliveryDelivered}}',
    Failed: '{{copy:framework.peopleDeliveryFailed}}'
  };
  const actionLabels = {
    ResendInvitation: '{{copy:framework.peopleActionResend}}',
    Approve: '{{copy:framework.peopleActionApprove}}',
    Decline: '{{copy:framework.peopleActionDecline}}',
    Block: '{{copy:framework.peopleActionBlock}}',
    Unblock: '{{copy:framework.peopleActionUnblock}}',
    ChangeRoles: '{{copy:framework.peopleActionChangeRoles}}',
    Remove: '{{copy:framework.peopleActionRemove}}',
    Restore: '{{copy:framework.peopleActionRestore}}'
  };
  const historyLabels = {
    Approved: '{{copy:framework.peopleHistoryApproved}}',
    Declined: '{{copy:framework.peopleStandingDeclined}}',
    Blocked: '{{copy:framework.peopleStandingBlocked}}',
    BlockLifted: '{{copy:framework.peopleHistoryUnblocked}}'
  };
  const errorLabels = {
    CANNOT_VIEW_PEOPLE: '{{copy:framework.cannotViewPeople}}',
    CANNOT_INVITE: '{{copy:framework.cannotInvitePeople}}',
    CANNOT_DECIDE_APPLICATIONS: '{{copy:framework.cannotDecideRequests}}',
    CANNOT_MANAGE_PEOPLE: '{{copy:framework.cannotManagePeople}}',
    PERSON_OUTSIDE_AUTHORITY: '{{copy:framework.peopleTargetOutsideAuthority}}',
    ROLES_OUTSIDE_AUTHORITY: '{{copy:framework.peopleRolesOutsideAuthority}}',
    PERSON_ACTIVE: '{{copy:framework.personAlreadyActive}}',
    PERSON_INVITED: '{{copy:framework.personAlreadyInvited}}',
    PERSON_AWAITING_APPROVAL: '{{copy:framework.personAwaitingApproval}}',
    PERSON_REMOVED: '{{copy:framework.personRemoved}}',
    PERSON_DECLINED: '{{copy:framework.personDeclined}}',
    PERSON_BLOCKED: '{{copy:framework.personBlocked}}',
    PERSON_NEVER_ADMITTED: '{{copy:framework.personWithoutAccess}}',
    INVITATION_LIMIT_REACHED: '{{copy:framework.invitationLimitReached}}',
    INVITATIONS_UNAVAILABLE: '{{copy:framework.invitationsUnavailable}}',
    WOULD_LEAVE_NO_MANAGER: '{{copy:framework.wouldLeaveNoManager}}'
  };
  const pollIntervalMs = 3000;
  const maxPolls = 10;

  const labelOf = (labels, key) => {
    if (!Object.prototype.hasOwnProperty.call(labels, key)) {
      throw new Error('No label for ' + key);
    }
    return labels[key];
  };
  const decidedByTemplate = '{{copy:framework.peopleDecidedBy}}';
  const decidedByModeChange = '{{copy:framework.peopleDecidedByModeChange}}';

  const element = (tag, text, className) => {
    const node = document.createElement(tag);
    if (text !== undefined) node.textContent = text;
    if (className) node.className = className;
    return node;
  };

  const button = (label, onClick, className) => {
    const node = element('button', label, className);
    node.type = 'button';
    node.addEventListener('click', onClick);
    return node;
  };

  const showError = (message) => {
    noticeMessage.style.display = 'none';
    errorMessage.textContent = message;
    errorMessage.style.display = 'block';
  };

  const showNotice = (message) => {
    errorMessage.style.display = 'none';
    noticeMessage.textContent = message;
    noticeMessage.style.display = 'block';
  };

  const clearMessages = () => {
    errorMessage.style.display = 'none';
    noticeMessage.style.display = 'none';
  };

  const firstErrorCode = (body) =>
    body && Array.isArray(body.errors) && body.errors[0] ? body.errors[0].code : undefined;

  const goToSignIn = () => {
    window.location.href = appRoot + 'auth/login';
  };

  // Resolves to the parsed body on success, or null after showing why not.
  const send = async (method, path, payload) => {
    try {
      const response = await fetch(path, {
        method,
        headers: payload === undefined ? {} : { 'Content-Type': 'application/json' },
        body: payload === undefined ? undefined : JSON.stringify(payload)
      });
      if (response.status === 401) {
        goToSignIn();
        return null;
      }
      if (response.ok) return response.status === 204 ? {} : await response.json();
      const body = await response.json().catch(() => ({}));
      const fallback =
        response.status === 400
          ? '{{copy:framework.peopleInvalidInput}}'
          : '{{copy:framework.serverError}}';
      showError(errorLabels[firstErrorCode(body)] || fallback);
      return null;
    } catch (_) {
      showError('{{copy:framework.networkError}}');
      return null;
    }
  };

  const personPath = (email, resource) =>
    peopleApi + '/' + encodeURIComponent(email) + (resource ? '/' + resource : '');

  const scopesOf = (roles) => roles.map((role) => role.scope);

  // A role the actor cannot give is shown but never changed.
  const roleChoices = (container, roles, checkedRoles, grantableRoles) => {
    const checkedScopes = scopesOf(checkedRoles);
    const grantableScopes = scopesOf(grantableRoles);
    container.replaceChildren();
    if (roles.length === 0) {
      container.style.display = 'none';
      return;
    }
    container.style.display = 'block';
    container.appendChild(element('legend', '{{copy:framework.peopleRolesLabel}}'));
    roles.forEach((role) => {
      const label = element('label', undefined, 'choice');
      const box = document.createElement('input');
      box.type = 'checkbox';
      box.value = role.scope;
      box.checked = checkedScopes.includes(role.scope);
      box.disabled = !grantableScopes.includes(role.scope);
      label.append(box, element('span', role.label));
      container.appendChild(label);
    });
  };

  const chosenRoles = (container) =>
    Array.from(container.querySelectorAll('input:checked:not(:disabled)')).map((box) => box.value);

  let directory = { people: [], canInvite: false, assignableRoles: [] };
  let pollTimer;
  let pollsLeft = maxPolls;
  let isBusy = false;

  const hasPendingDelivery = () => directory.people.some((entry) => entry.delivery === 'Pending');

  const refresh = async () => {
    clearTimeout(pollTimer);
    const loaded = await send('GET', peopleApi);
    if (!loaded) {
      inviteSection.style.display = 'none';
      return;
    }
    directory = loaded;
    try {
      render();
    } catch (_) {
      showError('{{copy:framework.serverError}}');
      return;
    }
    if (hasPendingDelivery() && pollsLeft > 0) {
      pollsLeft -= 1;
      pollTimer = setTimeout(refresh, pollIntervalMs);
    }
  };

  const setBusy = (value) => {
    isBusy = value;
    peopleList.querySelectorAll('button').forEach((node) => {
      node.disabled = value;
    });
  };

  const act = async (method, path, payload, notice) => {
    if (isBusy) return;
    setBusy(true);
    clearMessages();
    try {
      if ((await send(method, path, payload)) && notice) showNotice(notice);
    } finally {
      setBusy(false);
      pollsLeft = maxPolls;
      await refresh();
    }
  };

  const ask = (title, body, roles, checkedRoles, confirmLabel, onConfirm) => {
    confirmTitle.textContent = title;
    confirmBody.textContent = body;
    confirmBody.style.display = body ? 'block' : 'none';
    roleChoices(confirmRoles, roles, checkedRoles, directory.assignableRoles);
    confirmButton.textContent = confirmLabel;
    confirmButton.onclick = async () => {
      const roles = chosenRoles(confirmRoles);
      confirmDialog.close();
      await onConfirm(roles);
    };
    confirmDialog.showModal();
  };

  cancelButton.addEventListener('click', () => confirmDialog.close());

  const actionButton = (entry, action) => {
    const email = entry.email;
    const label = labelOf(actionLabels, action);
    const decide = (decision) => () =>
      act('POST', personPath(email, 'application-decision'), { decision });
    switch (action) {
      case 'ResendInvitation':
        return button(label, () => act('POST', personPath(email, 'invitation')), 'secondary');
      case 'Approve':
        return button(label, decide('Approve'));
      case 'Decline':
        return button(label, decide('Decline'), 'secondary');
      case 'Block':
        return button(label, decide('Block'), 'secondary');
      case 'Unblock':
        return button(label, () => act('DELETE', personPath(email, 'block')), 'secondary');
      case 'ChangeRoles': {
        const assignableScopes = scopesOf(directory.assignableRoles);
        const choices = directory.assignableRoles.concat(
          entry.roles.filter((role) => !assignableScopes.includes(role.scope))
        );
        return button(
          label,
          () =>
            ask(label, '', choices, entry.roles, '{{copy:framework.peopleSave}}', (roles) =>
              act('PUT', personPath(email, 'roles'), { roles })
            ),
          'secondary'
        );
      }
      case 'Remove':
        return button(
          label,
          () =>
            ask(
              '{{copy:framework.peopleRemoveTitle}}',
              '{{copy:framework.peopleRemoveBody}}',
              [],
              [],
              label,
              () => act('DELETE', personPath(email))
            ),
          'secondary'
        );
      case 'Restore': {
        const assignableScopes = scopesOf(directory.assignableRoles);
        const grantable = entry.roles.filter((role) => assignableScopes.includes(role.scope));
        const body =
          grantable.length > 0
            ? '{{copy:framework.peopleRestoreBody}}'
            : '{{copy:framework.peopleRestoreBodyNoRoles}}';
        return button(label, () =>
          ask(
            '{{copy:framework.peopleRestoreTitle}}',
            body,
            entry.roles,
            grantable,
            '{{copy:framework.peopleRestoreConfirm}}',
            (confirmedRoles) => act('POST', personPath(email, 'restoration'), { confirmedRoles })
          )
        );
      }
      default:
        throw new Error('No button for ' + action);
    }
  };

  const historyLine = (record) => {
    const decidedBy = record.decidedBy
      ? decidedByTemplate.replace('{person}', () => record.decidedBy)
      : decidedByModeChange;
    const decidedAt = new Date(record.decidedAt).toLocaleString(
      document.documentElement.lang || undefined
    );
    return labelOf(historyLabels, record.result) + ' ' + decidedBy + ' - ' + decidedAt;
  };

  const personItem = (entry) => {
    const item = element('li');
    const head = element('div', undefined, 'row');
    head.appendChild(element('span', entry.email, 'grow'));
    head.appendChild(element('span', labelOf(standingLabels, entry.standing), 'badge'));
    if (entry.delivery) {
      const failed = entry.delivery === 'Failed';
      head.appendChild(
        element('span', labelOf(deliveryLabels, entry.delivery), failed ? 'badge warn' : 'badge')
      );
    }
    item.appendChild(head);
    if (entry.roles.length > 0) {
      item.appendChild(element('div', entry.roles.map((role) => role.label).join(', '), 'meta'));
    }
    if (entry.actions.length > 0) {
      const actions = element('div', undefined, 'row actions');
      entry.actions.forEach((action) => actions.appendChild(actionButton(entry, action)));
      item.appendChild(actions);
    }
    if (entry.applications.length > 0) {
      const details = element('details', undefined, 'meta');
      details.appendChild(element('summary', '{{copy:framework.peopleHistoryTitle}}'));
      entry.applications.forEach((record) => details.appendChild(element('div', historyLine(record))));
      item.appendChild(details);
    }
    return item;
  };

  const render = () => {
    inviteSection.style.display = directory.canInvite ? 'block' : 'none';
    roleChoices(inviteRoles, directory.assignableRoles, [], directory.assignableRoles);
    peopleList.replaceChildren(...directory.people.map(personItem));
    emptyMessage.style.display = directory.people.length === 0 ? 'block' : 'none';
  };

  inviteForm.addEventListener('submit', async (submitEvent) => {
    submitEvent.preventDefault();
    clearMessages();
    inviteButton.disabled = true;
    const sent = await send('POST', peopleApi, {
      email: inviteEmail.value.trim(),
      roles: chosenRoles(inviteRoles)
    });
    inviteButton.disabled = false;
    if (sent) {
      inviteEmail.value = '';
      showNotice('{{copy:framework.peopleInvitationSent}}');
      pollsLeft = maxPolls;
      await refresh();
    }
  });

  document.getElementById('back-link').href = appRoot + '{{signedInPath}}';
  refresh();
})();

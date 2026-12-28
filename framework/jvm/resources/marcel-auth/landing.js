// Where a person who just signed in belongs: the app, or their access status.
export const appRoot = new URL('../../', import.meta.url).href;

/** Where the app opens; its root may be a static page. */
const appHome = appRoot + '{{signedInPath}}';

// Must list every marcel.ReservedNamespace; LandingScriptSpec checks it.
const reservedNamespaces = new Set(['__marcel', 'auth', 'webhooks', 'assets']);

// Not the app origin, so a `next` naming a real host cannot resolve under it.
const relativeBase = 'http://next.invalid/app/';

/** Needs an absolute `url`; leaves its query untouched when `next` is empty. */
export const withNext = (url, next) => {
  const target = new URL(url);
  if (next) target.searchParams.set('next', next);
  return target.href;
};

/**
 * The app page `next` names, resolved against a placeholder for the app root:
 * a page path with an optional query and no fragment, outside every framework
 * namespace. A `next` that resolves anywhere else, or no `next`, lands on
 * `appHome`.
 */
export const destinationUrl = (next) => {
  if (!next) return appHome;
  try {
    const target = new URL(next, relativeBase);
    if (!target.href.startsWith(relativeBase) || target.href.includes('#')) return appHome;
    const page = target.href.slice(relativeBase.length);
    const [firstSegment = ''] = target.pathname
      .slice(new URL(relativeBase).pathname.length)
      .split('/')
      .filter((segment) => segment !== '');
    return reservedNamespaces.has(decodeURIComponent(firstSegment)) ? appHome : appRoot + page;
  } catch (_) {
    return appHome;
  }
};

/** Where to go once authenticated: `next`, or the access status keeping it. */
export const landingUrl = async (next) => {
  try {
    const response = await fetch(appRoot + '__marcel/auth/membership');
    const status = response.ok ? await response.json() : null;
    return status && status.standing !== 'Active'
      ? withNext(appRoot + 'auth/access-status', next)
      : destinationUrl(next);
  } catch (_) {
    return destinationUrl(next);
  }
};

/* src/server/static/js/navigation.js */

function generateBackArrow(defaultUrl) {
  const urlParams = new URLSearchParams(window.location.search);
  const from = urlParams.get('from');
  const contextId = urlParams.get('context_id');
  const contextName = urlParams.get('context_name');

  let backUrl = defaultUrl;
  let backText = 'Back';

  /* Generate backlinks for specific instances */
  if (from && contextId) {
    if (from === 'project') {
      backUrl = `/projects/${contextId}`;
      backText = contextName ? `Back to ${contextName}` : 'Back to Project';
    } else if (from === 'sample') {
      backUrl = `/samples/${contextId}`;
      backText = contextName ? `Back to ${contextName}` : 'Back to Sample';
    } else if (from === 'strain') {
      backUrl = `/strains/${contextId}`;
      backText = contextName ? `Back to ${contextName}` : 'Back to Strain';
    } else if (from === 'community') {
      backUrl = `/communities/${contextId}`;
      backText = contextName ? `Back to ${contextName}` : 'Back to Community';
    } else if (from === 'plate') {
      backUrl = `/plates/${contextId}`;
      backText = contextName ? `Back to ${contextName}` : 'Back to Plate';
    } else if (from === 'storage-unit') {
      backUrl = `/storage/${encodeURIComponent(contextId)}`;
      backText = contextName ? `Back to ${contextName}` : 'Back to Storage Unit';
    }
  } else if (from === 'samples-list') {
    backUrl = '/samples';
    backText = 'Back to Samples';
  } else if (from === 'plates') {
    backUrl = '/plates';
    backText = 'Back to Plates';
  } else if (from === 'storage') {
    backUrl = '/storage';
    backText = 'Back to Storage';
  } else if (from === 'analytics') {
    backUrl = '/analytics';
    backText = 'Back to Analytics';
  } else if (from === 'home') {
    backUrl = '/home';
    backText = 'Back to Home';
  } else {
    // Fall back to the actual previous in-app page if navigated without ?from=
    const currentFull = window.location.pathname + window.location.search;
    if (window._exlabPrevUrl && window._exlabPrevUrl !== currentFull && !window._exlabPrevUrl.startsWith('/login')) {
      backUrl = window._exlabPrevUrl;
    } else if (document.referrer) {
      try {
        const refUrl = new URL(document.referrer);
        const refFull = refUrl.pathname + refUrl.search;
        if (refUrl.origin === window.location.origin && refUrl.pathname !== window.location.pathname && !refUrl.pathname.startsWith('/login')) {
          backUrl = refFull;
        }
      } catch (_e) {
        // Ignore malformed referrer
      }
    }
  }

  const safeText = window.UIUtils ? UIUtils.escapeHTML(backText) : backText;
  return `<a href="${backUrl}" class="back-arrow">← ${safeText}</a>`;
}

/* Theme toggle */
(function () {
  const STORAGE_KEY = 'exlab-theme';
  const LIGHT_THEME = 'light';
  const DARK_THEME = 'dark';

  function setTheme(theme) {
    if (theme === LIGHT_THEME) {
      document.documentElement.setAttribute('data-theme', 'light');
    } else {
      document.documentElement.removeAttribute('data-theme');
    }
    localStorage.setItem(STORAGE_KEY, theme);
    const btn = document.getElementById('theme-toggle');
    if (btn) {
      btn.textContent = theme === LIGHT_THEME ? '☾' : '☀';
    }
  }

  function toggleTheme() {
    const current = document.documentElement.getAttribute('data-theme') === 'light'
      ? LIGHT_THEME
      : DARK_THEME;
    setTheme(current === LIGHT_THEME ? DARK_THEME : LIGHT_THEME);
  }

  const saved = localStorage.getItem(STORAGE_KEY);
  if (saved) {
    setTheme(saved);
  }

  const btn = document.getElementById('theme-toggle');
  if (btn) {
    btn.addEventListener('click', toggleTheme);
  }
})();

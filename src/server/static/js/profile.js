/* src/server/static/js/profile.js */

async function loadProfilePage(mainElement) {
  mainElement.innerHTML = `
    <div class="page-header">
      <div style="flex-grow: 1;">
        <h2>My Profile</h2>
      </div>
    </div>

    <div class="container" style="max-width: 780px; margin: 2rem auto;">
      <div class="card" style="padding: 2rem; margin-bottom: 1.5rem;">
        <h3 style="margin-top: 0;">Account Details</h3>
        <div id="profile-info" style="margin-bottom: 2rem; padding-bottom: 2rem; border-bottom: 1px solid var(--border-color);">
          <p><strong>Email:</strong> <span id="profile-email">Loading...</span></p>
          <p><strong>Role:</strong> <span id="profile-role" class="badge">...</span></p>
          <p><strong>Joined:</strong> <span id="profile-joined">...</span></p>
        </div>

        <h3 style="margin-top: 0;">Change Password</h3>
        <form id="change-password-form">
          <div class="form-group">
            <label for="current-password">Current Password</label>
            <input type="password" id="current-password" name="current-password" required>
          </div>
          <div class="form-group">
            <label for="new-password">New Password</label>
            <input type="password" id="new-password" name="new-password" required minlength="8">
            <small style="color: var(--text-secondary);">Must be at least 8 characters.</small>
          </div>
          <div class="form-group">
            <label for="confirm-password">Confirm New Password</label>
            <input type="password" id="confirm-password" name="confirm-password" required minlength="8">
          </div>

          <button type="submit" class="button" id="change-pwd-btn">Update Password</button>
        </form>
      </div>

      <div class="card" style="padding: 2rem;">
        <h3 style="margin-top: 0;">API / MCP Tokens</h3>
        <p style="color: var(--text-secondary); margin-top: 0;">
          Create personal access tokens (<code>exlab_pat_...</code>) for external MCP clients and scripts.
          Tokens inherit your exact role and project access. Use <strong>Read-only</strong> for AI agents.
        </p>

        <form id="create-token-form" style="display: grid; grid-template-columns: 2fr 1.2fr 1fr auto; gap: 0.75rem; align-items: end; margin-bottom: 1.25rem;">
          <div class="form-group" style="margin-bottom: 0;">
            <label for="token-name">Token Name</label>
            <input type="text" id="token-name" placeholder="e.g. Claude MCP Laptop" required maxlength="120" style="width: 100%; box-sizing: border-box;">
          </div>
          <div class="form-group" style="margin-bottom: 0;">
            <label for="token-scope">Scope</label>
            <select id="token-scope" style="width: 100%;">
              <option value="read" selected>Read-only (MCP)</option>
              <option value="read_write">Read &amp; Write</option>
            </select>
          </div>
          <div class="form-group" style="margin-bottom: 0;">
            <label for="token-expiry">Expires</label>
            <select id="token-expiry" style="width: 100%;">
              <option value="30">30 days</option>
              <option value="90" selected>90 days</option>
              <option value="180">180 days</option>
              <option value="365">365 days</option>
            </select>
          </div>
          <button type="submit" class="button" id="create-token-btn" style="white-space: nowrap;">Create Token</button>
        </form>

        <div id="new-token-banner" style="display: none; padding: 1rem; margin-bottom: 1.25rem; border: 1px solid #28a745; border-radius: 6px; background: rgba(40, 167, 69, 0.1);">
          <div style="font-weight: 600; margin-bottom: 0.5rem;">
            Copy your new token now — it will not be shown again:
          </div>
          <div style="display: flex; gap: 0.5rem; align-items: center;">
            <code id="new-token-value" style="flex: 1; padding: 0.5rem; background: var(--bg-dark-1); border: 1px solid var(--border-color); border-radius: 4px; word-break: break-all;"></code>
            <button type="button" class="button secondary-button" id="copy-token-btn" style="white-space: nowrap;">Copy</button>
          </div>
        </div>

        <div style="overflow-x: auto;">
          <table id="tokens-table" class="display" style="width: 100%; border-collapse: collapse;">
            <thead>
              <tr>
                <th style="text-align: left; padding: 8px; border-bottom: 1px solid var(--border-color);">Name</th>
                <th style="text-align: left; padding: 8px; border-bottom: 1px solid var(--border-color);">Prefix</th>
                <th style="text-align: left; padding: 8px; border-bottom: 1px solid var(--border-color);">Scopes</th>
                <th style="text-align: left; padding: 8px; border-bottom: 1px solid var(--border-color);">Status</th>
                <th style="text-align: left; padding: 8px; border-bottom: 1px solid var(--border-color);">Last Used</th>
                <th style="text-align: left; padding: 8px; border-bottom: 1px solid var(--border-color);">Expires</th>
                <th style="text-align: left; padding: 8px; border-bottom: 1px solid var(--border-color);">Actions</th>
              </tr>
            </thead>
            <tbody id="tokens-table-body">
              <tr><td colspan="7" style="padding: 12px; color: var(--text-secondary);">Loading tokens...</td></tr>
            </tbody>
          </table>
        </div>
      </div>
    </div>
  `;

  // Fetch current user details
  try {
    const res = await ApiUtils.request('/api/v1/me');
    document.getElementById('profile-email').textContent = res.email;
    document.getElementById('profile-role').textContent = res.role;

    if (res.created_at) {
      document.getElementById('profile-joined').textContent = new Date(res.created_at * 1000).toLocaleDateString();
    } else {
      document.getElementById('profile-joined').textContent = 'N/A';
    }
  } catch (error) {
    UIUtils.handleError(error, "Failed to load profile data");
  }

  // Handle password change form submission
  const form = document.getElementById('change-password-form');
  form.addEventListener('submit', async (e) => {
    e.preventDefault();

    const currentPassword = document.getElementById('current-password').value;
    const newPassword = document.getElementById('new-password').value;
    const confirmPassword = document.getElementById('confirm-password').value;
    const btn = document.getElementById('change-pwd-btn');

    if (newPassword !== confirmPassword) {
      UIUtils.showToast("New passwords do not match", "error");
      return;
    }

    if (newPassword.length < 8) {
      UIUtils.showToast("New password must be at least 8 characters", "error");
      return;
    }

    try {
      btn.disabled = true;
      btn.textContent = "Updating...";

      await ApiUtils.request('/api/v1/me/password', {
        method: 'PUT',
        headers: {
          'Content-Type': 'application/json',
        },
        body: JSON.stringify({
          current_password: currentPassword,
          new_password: newPassword
        })
      });

      UIUtils.showToast("Password updated successfully", "success");
      form.reset();
    } catch (error) {
      UIUtils.handleError(error, "Failed to update password");
    } finally {
      btn.disabled = false;
      btn.textContent = "Update Password";
    }
  });

  // --- API / MCP Tokens ---
  const tokensTableBody = document.getElementById('tokens-table-body');
  const createTokenForm = document.getElementById('create-token-form');
  const createTokenBtn = document.getElementById('create-token-btn');
  const newTokenBanner = document.getElementById('new-token-banner');
  const newTokenValue = document.getElementById('new-token-value');
  const copyTokenBtn = document.getElementById('copy-token-btn');

  function formatDateOrDash(epochSec) {
    if (!epochSec) return '—';
    return new Date(epochSec * 1000).toLocaleDateString();
  }

  function tokenStatusBadge(tok) {
    const now = Date.now() / 1000;
    if (tok.revoked_at) {
      return '<span class="status-pill status-archived">Revoked</span>';
    }
    if (tok.expires_at && tok.expires_at <= now) {
      return '<span class="status-pill status-pending">Expired</span>';
    }
    return '<span class="status-pill status-active">Active</span>';
  }

  async function loadTokens() {
    try {
      const res = await ApiUtils.request('/api/v1/tokens');
      const tokens = res.data || [];
      if (tokens.length === 0) {
        tokensTableBody.innerHTML = '<tr><td colspan="7" style="padding: 12px; color: var(--text-secondary);">No API tokens created yet.</td></tr>';
        return;
      }

      tokensTableBody.innerHTML = tokens.map(tok => {
        const scopes = (tok.scopes || []).map(s => `<span class="badge">${UIUtils.escapeHTML(s)}</span>`).join(' ');
        const actionHtml = tok.revoked_at
          ? '<span style="color: var(--text-secondary); font-size: 0.85rem;">Revoked</span>'
          : `<button type="button" class="button secondary-button revoke-token-btn" data-uid="${UIUtils.escapeHTML(tok.uid)}" data-name="${UIUtils.escapeHTML(tok.name)}" style="padding: 2px 8px; font-size: 12px;">Revoke</button>`;
        return `
          <tr>
            <td style="padding: 8px; border-bottom: 1px solid var(--border-color);">${UIUtils.escapeHTML(tok.name)}</td>
            <td style="padding: 8px; border-bottom: 1px solid var(--border-color);"><code>${UIUtils.escapeHTML(tok.token_prefix)}...</code></td>
            <td style="padding: 8px; border-bottom: 1px solid var(--border-color);">${scopes}</td>
            <td style="padding: 8px; border-bottom: 1px solid var(--border-color);">${tokenStatusBadge(tok)}</td>
            <td style="padding: 8px; border-bottom: 1px solid var(--border-color);">${formatDateOrDash(tok.last_used_at)}</td>
            <td style="padding: 8px; border-bottom: 1px solid var(--border-color);">${formatDateOrDash(tok.expires_at)}</td>
            <td style="padding: 8px; border-bottom: 1px solid var(--border-color);">${actionHtml}</td>
          </tr>
        `;
      }).join('');

      tokensTableBody.querySelectorAll('.revoke-token-btn').forEach(btn => {
        btn.addEventListener('click', async () => {
          const uid = btn.dataset.uid;
          const name = btn.dataset.name;
          if (!confirm(`Revoke API token "${name}"? Any MCP client using it will immediately lose access.`)) return;
          try {
            btn.disabled = true;
            await ApiUtils.request(`/api/v1/tokens/${encodeURIComponent(uid)}`, { method: 'DELETE' });
            UIUtils.showToast(`Revoked token "${name}"`, "info");
            await loadTokens();
          } catch (error) {
            btn.disabled = false;
            UIUtils.handleError(error, "Failed to revoke token");
          }
        });
      });
    } catch (error) {
      tokensTableBody.innerHTML = '<tr><td colspan="7" style="padding: 12px; color: #dc3545;">Failed to load tokens.</td></tr>';
      UIUtils.handleError(error, "Failed to load API tokens");
    }
  }

  copyTokenBtn.addEventListener('click', async () => {
    const token = newTokenValue.textContent;
    if (!token) return;
    try {
      await navigator.clipboard.writeText(token);
      copyTokenBtn.textContent = 'Copied!';
      setTimeout(() => { copyTokenBtn.textContent = 'Copy'; }, 1500);
    } catch (_err) {
      UIUtils.showToast("Select and copy the token manually", "info");
    }
  });

  createTokenForm.addEventListener('submit', async (e) => {
    e.preventDefault();
    const name = document.getElementById('token-name').value.trim();
    const scope = document.getElementById('token-scope').value;
    const expiresInDays = parseInt(document.getElementById('token-expiry').value, 10);

    if (!name) {
      UIUtils.showToast("Token name is required", "warning");
      return;
    }

    try {
      createTokenBtn.disabled = true;
      createTokenBtn.textContent = 'Creating...';
      const created = await ApiUtils.request('/api/v1/tokens', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({
          name,
          scopes: [scope],
          expires_in_days: expiresInDays
        })
      });

      newTokenValue.textContent = created.plaintext_token;
      newTokenBanner.style.display = 'block';
      document.getElementById('token-name').value = '';
      UIUtils.showToast("API token created", "success");
      await loadTokens();
    } catch (error) {
      UIUtils.handleError(error, "Failed to create API token");
    } finally {
      createTokenBtn.disabled = false;
      createTokenBtn.textContent = 'Create Token';
    }
  });

  await loadTokens();
}

/* src/server/static/js/admin.js */

async function loadAdminPage(mainElement) {
  mainElement.innerHTML = `
    <div class="container">
      <h1>Admin Panel</h1>
      <p>Welcome to the admin panel. Here you can manage users and other system settings.</p>
      
      <div class="admin-sections">
        <div id="admin-content" class="admin-section">
          <h2>Create User</h2>
          <form id="create-user-form">
            <div class="form-group">
              <label for="username">Username</label>
              <input type="text" id="username" name="username" required>
            </div>
            <div class="form-group">
              <label for="password">Password</label>
              <input type="password" id="password" name="password" required>
            </div>
            <div class="form-group">
              <label for="role">Role</label>
              <select id="role" name="role">
                <option value="admin">Admin</option>
                <option value="lab_manager">Lab Manager</option>
                <option value="project_manager">Project Manager</option>
                <option value="project_user">Project User</option>
              </select>
            </div>
            <button type="submit" class="button">Create User</button>
          </form>
        </div>

        <div id="admin-settings" class="admin-section" style="margin-top: 2rem; padding-top: 2rem; border-top: 1px solid var(--border-color);">
          <h2>System Settings</h2>
          
          <div class="setting-block">
            <h3>Project Metadata Template</h3>
            <p style="font-size: 0.9em; color: var(--text-secondary); margin-bottom: 1rem;">
              Define the standard metadata keys that should be requested when users create a new project. 
              These act as default fields in the project creation form.
            </p>
            
            <div id="metadata-template-list" style="margin-bottom: 1rem;">
              <!-- Template items will be injected here -->
            </div>
            
            <div style="background: var(--bg-dark-1); border: 1px solid var(--border-color); border-radius: 4px; padding: 15px; max-width: 400px; margin-bottom: 1rem;">
              <h4 style="margin-top: 0; margin-bottom: 15px; color: var(--text-secondary);">Add New Field</h4>
              
              <div class="form-group" style="margin-bottom: 10px;">
                <label for="new-template-key" style="font-size: 0.85em; color: var(--text-secondary); margin-bottom: 4px; display: block;">Field Name</label>
                <input type="text" id="new-template-key" placeholder="e.g., Client Name" style="width: 100%;">
              </div>

              <div class="form-group" style="margin-bottom: 10px;">
                <label for="new-template-type" style="font-size: 0.85em; color: var(--text-secondary); margin-bottom: 4px; display: block;">Input Type</label>
                <select id="new-template-type" style="width: 100%;">
                  <option value="String">Text Input</option>
                  <option value="Enum">Dropdown Menu</option>
                </select>
              </div>

              <div class="form-group" id="options-container" style="display: none; margin-bottom: 10px;">
                <label for="new-template-options" style="font-size: 0.85em; color: var(--text-secondary); margin-bottom: 4px; display: block;">Dropdown Options (Comma Separated)</label>
                <input type="text" id="new-template-options" placeholder="e.g. Option A, Option B" style="width: 100%;">
              </div>

              <button id="add-template-key-btn" class="button secondary-button" style="width: 100%; margin-top: 10px;">+ Add to Template</button>
            </div>
            
            <button id="save-template-btn" class="button">Save Template</button>
          </div>

          <div class="setting-block" style="margin-top: 2rem;">
            <h3>Community Metadata Template</h3>
            <p style="font-size: 0.9em; color: var(--text-secondary); margin-bottom: 1rem;">
              Define the standard metadata keys that should be requested when users create a new community.
              These act as default fields in the community creation form.
            </p>

            <div id="community-metadata-template-list" style="margin-bottom: 1rem;">
            </div>

            <div style="background: var(--bg-dark-1); border: 1px solid var(--border-color); border-radius: 4px; padding: 15px; max-width: 400px; margin-bottom: 1rem;">
              <h4 style="margin-top: 0; margin-bottom: 15px; color: var(--text-secondary);">Add New Field</h4>

              <div class="form-group" style="margin-bottom: 10px;">
                <label for="community-new-template-key" style="font-size: 0.85em; color: var(--text-secondary); margin-bottom: 4px; display: block;">Field Name</label>
                <input type="text" id="community-new-template-key" placeholder="e.g., Environment" style="width: 100%;">
              </div>

              <div class="form-group" style="margin-bottom: 10px;">
                <label for="community-new-template-type" style="font-size: 0.85em; color: var(--text-secondary); margin-bottom: 4px; display: block;">Input Type</label>
                <select id="community-new-template-type" style="width: 100%;">
                  <option value="String">Text Input</option>
                  <option value="Enum">Dropdown Menu</option>
                </select>
              </div>

              <div class="form-group" id="community-options-container" style="display: none; margin-bottom: 10px;">
                <label for="community-new-template-options" style="font-size: 0.85em; color: var(--text-secondary); margin-bottom: 4px; display: block;">Dropdown Options (Comma Separated)</label>
                <input type="text" id="community-new-template-options" placeholder="e.g. Soil, Water, Gut" style="width: 100%;">
              </div>

              <button id="community-add-template-key-btn" class="button secondary-button" style="width: 100%; margin-top: 10px;">+ Add to Template</button>
            </div>

            <button id="community-save-template-btn" class="button">Save Template</button>
          </div>

          <div class="setting-block" style="margin-top: 2rem; padding-top: 2rem; border-top: 1px solid var(--border-color);">
            <h3>Strain Domains</h3>
            <p style="font-size: 0.9em; color: var(--text-secondary); margin-bottom: 1rem;">
              Manage the dropdown options available for <code>domain</code> on strains (e.g., Fungi, Bacteria, Archaea, Algae, Mammalian, Virus). <code>Unassigned</code> is always available as the default.
            </p>

            <div id="strain-domains-list" style="margin-bottom: 1rem;"></div>

            <div style="display: flex; gap: 8px; max-width: 400px; margin-bottom: 1rem;">
              <input type="text" id="new-strain-domain-input" placeholder="e.g. Mammalian" style="flex: 1;">
              <button type="button" id="add-strain-domain-btn" class="button secondary-button">+ Add</button>
            </div>

            <button type="button" id="save-strain-domains-btn" class="button">Save Domains</button>
          </div>

          <div class="setting-block" style="margin-top: 2rem; padding-top: 2rem; border-top: 1px solid var(--border-color);">
            <h3>Strain Taxonomic Groups</h3>
            <p style="font-size: 0.9em; color: var(--text-secondary); margin-bottom: 1rem;">
              Manage the dropdown options available for <code>taxonomic_group</code> on strains (e.g., Yeast, Filamentous Fungi, Macrofungi).
            </p>

            <div id="strain-taxonomic-groups-list" style="margin-bottom: 1rem;"></div>

            <div style="display: flex; gap: 8px; max-width: 400px; margin-bottom: 1rem;">
              <input type="text" id="new-taxonomic-group-input" placeholder="e.g. Basidiomycete Yeast" style="flex: 1;">
              <button type="button" id="add-taxonomic-group-btn" class="button secondary-button">+ Add</button>
            </div>

            <button type="button" id="save-taxonomic-groups-btn" class="button">Save Taxonomic Groups</button>
          </div>

          <div class="setting-block" style="margin-top: 2rem; padding-top: 2rem; border-top: 1px solid var(--border-color);">
            <h3>Physical Storage Unit Templates</h3>
            <p style="font-size: 0.9em; color: var(--text-secondary); margin-bottom: 1rem;">
              Manage reusable dimension templates available when creating cryoboxes, plate racks, and shelves in <code>/storage</code>.
            </p>

            <div id="storage-unit-templates-list" style="margin-bottom: 1rem;"></div>

            <div style="display: flex; gap: 8px; flex-wrap: wrap; max-width: 680px; margin-bottom: 1rem; align-items: flex-end;">
              <input type="text" id="new-sut-name" placeholder="Template name (e.g. 5x5 Cryobox)" style="flex: 2; min-width: 180px;">
              <div class="select-wrapper" style="min-width: 110px;">
                <select id="new-sut-type">
                  <option value="Box">Box</option>
                  <option value="Rack">Rack</option>
                  <option value="Shelf">Shelf</option>
                </select>
              </div>
              <div class="select-wrapper" style="min-width: 120px;">
                <select id="new-sut-layout">
                  <option value="Grid">Grid (2D)</option>
                  <option value="Stack">Stack (1D)</option>
                  <option value="Unslotted">Unslotted</option>
                </select>
              </div>
              <input type="number" id="new-sut-rows" min="1" max="200" value="9" placeholder="Rows" style="width: 72px;">
              <input type="number" id="new-sut-cols" min="1" max="99" value="9" placeholder="Cols" style="width: 72px;">
              <button type="button" id="add-sut-btn" class="button secondary-button">+ Add</button>
            </div>

            <button type="button" id="save-sut-btn" class="button">Save Storage Templates</button>
          </div>

          <div class="setting-block storage-conn-section" style="margin-top: 2rem; padding-top: 2rem; border-top: 1px solid var(--border-color);">
            <div class="storage-conn-header">
              <h3>External Object Storage Connections</h3>
              <button type="button" id="btn-toggle-storage-form" class="button secondary-button artifact-btn-sm">+ Add Connection</button>
            </div>
            <p style="font-size: 0.9em; color: var(--text-secondary); margin: 0 0 1rem 0;">
              Read-only signing keys used to generate download URLs for Analysis Run artifacts and Plate Media. Public <code>https://</code> links work automatically without a connection.
            </p>

            <div id="storage-connections-list" class="storage-conn-list">
              <div class="storage-conn-empty">Loading connections...</div>
            </div>

            <div id="storage-conn-form-panel" class="storage-conn-form-panel" style="display: none;">
              <div class="form-group">
                <label for="storage-provider-select">Storage Provider</label>
                <select id="storage-provider-select">
                  <option value="gcs">Google Cloud Storage (gs://)</option>
                  <option value="s3">S3 / MinIO Compatible (s3://)</option>
                </select>
              </div>

              <div id="storage-form-gcs">
                <div class="form-group" style="margin-bottom: 0;">
                  <div style="display: flex; justify-content: space-between; align-items: baseline; margin-bottom: 0.5rem;">
                    <label for="gcs-sa-json-input" style="margin-bottom: 0;">Service Account JSON Key (Read-Only)</label>
                    <label style="font-size: 0.82rem; color: var(--color-accent); cursor: pointer; margin-bottom: 0;">
                      Load from .json file
                      <input type="file" id="gcs-sa-file-input" accept=".json,application/json" style="display: none;">
                    </label>
                  </div>
                  <textarea id="gcs-sa-json-input" rows="5" placeholder='Paste service account JSON key or click "Load from .json file"...'></textarea>
                </div>
              </div>

              <div id="storage-form-s3" style="display: none;">
                <div class="storage-conn-form-grid">
                  <div class="form-group">
                    <label for="s3-endpoint-input">Endpoint URL</label>
                    <input type="text" id="s3-endpoint-input" placeholder="https://s3.amazonaws.com or https://minio.university.edu">
                  </div>
                  <div class="form-group">
                    <label for="s3-region-input">Region</label>
                    <input type="text" id="s3-region-input" placeholder="us-east-1">
                  </div>
                </div>
                <div class="storage-conn-form-grid">
                  <div class="form-group" style="margin-bottom: 0;">
                    <label for="s3-access-key-input">Access Key ID</label>
                    <input type="text" id="s3-access-key-input" placeholder="AKIA...">
                  </div>
                  <div class="form-group" style="margin-bottom: 0;">
                    <label for="s3-secret-key-input">Secret Access Key</label>
                    <input type="password" id="s3-secret-key-input" placeholder="Write-only secret key">
                  </div>
                </div>
              </div>

              <div class="storage-conn-form-actions">
                <button type="button" id="cancel-storage-conn-btn" class="secondary-button artifact-btn-sm">Cancel</button>
                <button type="button" id="save-storage-conn-btn" class="button artifact-btn-sm">Save Connection</button>
              </div>
            </div>
          </div>
        </div>
      </div>
    </div>
  `;

  // --- Create User Logic ---
  const createUserForm = document.getElementById('create-user-form');
  if (createUserForm) {
    createUserForm.addEventListener('submit', async (event) => {
      event.preventDefault();

      const username = document.getElementById('username').value;
      const password = document.getElementById('password').value;
      const role = document.getElementById('role').value;

      try {
        const response = await fetch('/api/v1/users', {
          method: 'POST',
          headers: {
            'Content-Type': 'application/json',
          },
          body: JSON.stringify({ email: username, password: password, role }),
        });

        if (response.ok) {
          UIUtils.showToast('User created successfully!', "success");
          document.getElementById('username').value = '';
          document.getElementById('password').value = '';
        } else {
          const error = await response.json();
          UIUtils.showToast(`Error creating user: ${error.error || 'Unknown error'}`, "error");
        }
      } catch (error) {
        console.error('Error creating user:', error);
        UIUtils.showToast('An error occurred while creating the user.', "error");
      }
    });
  }

  // --- Settings Logic ---
  function attachDirtyIndicator(saveBtn) {
    const badge = document.createElement('span');
    badge.style.marginLeft = '10px';
    badge.style.fontSize = '0.85em';
    badge.style.color = '#d29922';
    badge.style.display = 'none';
    badge.textContent = 'Unsaved changes';
    saveBtn.insertAdjacentElement('afterend', badge);
    return {
      markDirty: () => { badge.style.display = 'inline'; },
      markClean: () => { badge.style.display = 'none'; }
    };
  }

  function parseEnumOptions(rawText) {
    const seen = new Set();
    const out = [];
    rawText.split(',').forEach(part => {
      const clean = part.trim();
      if (clean && !seen.has(clean.toLowerCase())) {
        seen.add(clean.toLowerCase());
        out.push(clean);
      }
    });
    return out;
  }

  function getFieldKindAndOptions(fieldType) {
    if (Array.isArray(fieldType) && fieldType[0] === 'Enum') {
      return { kind: 'Enum', options: Array.isArray(fieldType[1]) ? fieldType[1] : [] };
    }
    return { kind: 'String', options: [] };
  }

  async function wireMetadataTemplateSetting({
    settingKey,
    scope,
    entityPlural,
    listEl,
    keyInput,
    typeSelect,
    optionsContainer,
    optionsInput,
    addBtn,
    saveBtn,
    successMessage
  }) {
    let templateKeys = [];
    let usageByKey = new Map();
    let editingIndex = null;
    let droppingKey = null;
    const dirty = attachDirtyIndicator(saveBtn);

    typeSelect.addEventListener('change', (e) => {
      if (e.target.value === 'Enum') {
        optionsContainer.style.display = 'block';
      } else {
        optionsContainer.style.display = 'none';
        optionsInput.value = '';
      }
    });

    async function loadTemplateAndUsage() {
      const [tmplRes, usageRes] = await Promise.all([
        ApiUtils.request(`/api/v1/settings/${settingKey}`).catch(() => []),
        ApiUtils.request(`/api/v1/admin/metadata-keys/usage?scope=${encodeURIComponent(scope)}`).catch(() => ({ keys: [] }))
      ]);
      if (Array.isArray(tmplRes)) {
        templateKeys = tmplRes;
      }
      usageByKey = new Map();
      ((usageRes && usageRes.keys) || []).forEach(entry => {
        usageByKey.set(entry.key, entry.affected_count);
      });
    }

    await loadTemplateAndUsage();

    function renderDropConfirmPanel(keyName) {
      const count = usageByKey.get(keyName) || 0;
      const inTemplate = templateKeys.some(d => d.key === keyName);
      const targetText = `${count} ${entityPlural}${inTemplate ? ' and from this template' : ''}`;
      return `
        <div class="meta-drop-card" data-drop-key="${UIUtils.escapeHTML(keyName)}" style="background: rgba(220, 53, 69, 0.08); padding: 12px; margin-bottom: 8px; border-radius: 4px; border: 1px solid rgba(220, 53, 69, 0.55); max-width: 460px;">
          <div style="font-weight: 700; color: #ff6b6b; margin-bottom: 6px;">
            Permanently drop metadata key "${UIUtils.escapeHTML(keyName)}"?
          </div>
          <p style="margin: 0 0 10px 0; font-size: 0.85em; color: var(--text-secondary);">
            This will permanently delete <code>${UIUtils.escapeHTML(keyName)}</code> from <strong>${UIUtils.escapeHTML(targetText)}</strong>. This cannot be undone.
          </p>
          <label style="display: flex; align-items: flex-start; gap: 8px; font-size: 0.85em; margin-bottom: 8px; cursor: pointer;">
            <input type="checkbox" class="meta-drop-ack" style="margin-top: 2px;">
            <span>I understand this permanently removes <code>${UIUtils.escapeHTML(keyName)}</code> from ${count} existing ${entityPlural}.</span>
          </label>
          <div class="form-group" style="margin-bottom: 10px;">
            <label style="font-size: 0.8em; color: var(--text-secondary); display: block; margin-bottom: 3px;">
              Type <code>${UIUtils.escapeHTML(keyName)}</code> to confirm
            </label>
            <input type="text" class="meta-drop-confirm-input" placeholder="${UIUtils.escapeHTML(keyName)}" autocomplete="off" style="width: 100%; box-sizing: border-box;">
          </div>
          <div style="display: flex; gap: 8px; justify-content: flex-end;">
            <button type="button" class="secondary-button artifact-btn-sm meta-drop-cancel">Cancel</button>
            <button type="button" class="button artifact-btn-sm meta-drop-submit" disabled style="background-color: #dc3545; border-color: #dc3545; color: white; opacity: 0.5;">Permanently Drop Key</button>
          </div>
        </div>
      `;
    }

    function render() {
      const templateKeySet = new Set(templateKeys.map(d => d.key));
      const retiredEntries = [];
      usageByKey.forEach((cnt, k) => {
        if (cnt > 0 && !templateKeySet.has(k)) {
          retiredEntries.push({ key: k, count: cnt });
        }
      });

      const templateHtml = templateKeys.length === 0
        ? `<span style="color: var(--text-secondary); font-style: italic;">No template keys defined.</span>`
        : templateKeys.map((def, index) => {
            const info = getFieldKindAndOptions(def.field_type);
            if (editingIndex === index) {
              return `
                <div class="meta-edit-card" data-edit-idx="${index}" style="background: var(--bg-dark-1); padding: 12px; margin-bottom: 8px; border-radius: 4px; border: 1px solid var(--color-accent, #58a6ff); max-width: 460px;">
                  <div class="form-group" style="margin-bottom: 8px;">
                    <label style="font-size: 0.8em; color: var(--text-secondary); display: block; margin-bottom: 3px;">Field Name</label>
                    <input type="text" class="meta-edit-key" value="${UIUtils.escapeHTML(def.key)}" style="width: 100%; box-sizing: border-box;">
                  </div>
                  <div class="form-group" style="margin-bottom: 8px;">
                    <label style="font-size: 0.8em; color: var(--text-secondary); display: block; margin-bottom: 3px;">Input Type</label>
                    <select class="meta-edit-type" style="width: 100%;">
                      <option value="String" ${info.kind === 'String' ? 'selected' : ''}>Text Input</option>
                      <option value="Enum" ${info.kind === 'Enum' ? 'selected' : ''}>Dropdown Menu</option>
                    </select>
                  </div>
                  <div class="form-group meta-edit-opts-wrap" style="margin-bottom: 10px; display: ${info.kind === 'Enum' ? 'block' : 'none'};">
                    <label style="font-size: 0.8em; color: var(--text-secondary); display: block; margin-bottom: 3px;">Dropdown Options (Comma Separated)</label>
                    <input type="text" class="meta-edit-options" value="${UIUtils.escapeHTML(info.options.join(', '))}" placeholder="e.g. Option A, Option B" style="width: 100%; box-sizing: border-box;">
                  </div>
                  <div style="display: flex; gap: 8px; justify-content: flex-end;">
                    <button type="button" class="secondary-button artifact-btn-sm meta-edit-cancel">Cancel</button>
                    <button type="button" class="button artifact-btn-sm meta-edit-apply">Update Field</button>
                  </div>
                </div>
              `;
            }

            const count = usageByKey.get(def.key) || 0;
            const usageSuffix = count > 0 ? ` · ${count} ${entityPlural}` : '';
            const typeLabel = (info.kind === 'Enum'
              ? `Dropdown · ${info.options.map(o => UIUtils.escapeHTML(o)).join(', ')}`
              : 'Text') + UIUtils.escapeHTML(usageSuffix);

            return `
              <div style="display: flex; align-items: center; justify-content: space-between; gap: 10px; background: var(--bg-dark-2); padding: 8px 12px; margin-bottom: 5px; border-radius: 4px; border: 1px solid var(--border-color); max-width: 460px;">
                <div style="display: flex; flex-direction: column; min-width: 0; flex: 1;">
                  <span style="font-weight: bold;">${UIUtils.escapeHTML(def.key)}</span>
                  <span style="font-size: 0.82em; color: var(--text-secondary); word-break: break-word;">${typeLabel}</span>
                </div>
                <div style="display: flex; align-items: center; gap: 6px; flex-shrink: 0;">
                  <button type="button" class="artifact-ghost-btn meta-btn-edit" data-idx="${index}">Edit</button>
                  ${count > 0 ? `<button type="button" class="artifact-ghost-btn artifact-ghost-btn-danger meta-btn-drop" data-key="${UIUtils.escapeHTML(def.key)}" title="Permanently remove this key from all ${entityPlural}">Bulk Drop</button>` : ''}
                  <button type="button" class="meta-btn-remove" data-idx="${index}" title="Remove from template only (keeps existing data)" style="background: none; border: none; color: #ff4444; cursor: pointer; font-weight: bold;" aria-label="Remove from template">✕</button>
                </div>
              </div>
              ${droppingKey === def.key ? renderDropConfirmPanel(def.key) : ''}
            `;
          }).join('');

      const retiredHtml = retiredEntries.length === 0 ? '' : `
        <div style="margin-top: 0.85rem; max-width: 460px;">
          <div style="font-size: 0.78rem; font-weight: 700; text-transform: uppercase; letter-spacing: 0.03em; color: var(--text-secondary); margin-bottom: 0.4rem;">
            Retired Keys Still Stored on ${UIUtils.escapeHTML(entityPlural.charAt(0).toUpperCase() + entityPlural.slice(1))}
          </div>
          ${retiredEntries.map(r => `
            <div style="display: flex; align-items: center; justify-content: space-between; gap: 10px; background: var(--bg-dark-1); padding: 7px 12px; margin-bottom: 5px; border-radius: 4px; border: 1px dashed var(--border-color);">
              <div style="display: flex; flex-direction: column; min-width: 0; flex: 1;">
                <span style="font-weight: 600;">${UIUtils.escapeHTML(r.key)}</span>
                <span style="font-size: 0.8em; color: var(--text-secondary);">Not in template · stored on ${r.count} ${entityPlural}</span>
              </div>
              <button type="button" class="artifact-ghost-btn artifact-ghost-btn-danger meta-btn-drop" data-key="${UIUtils.escapeHTML(r.key)}">Bulk Drop</button>
            </div>
            ${droppingKey === r.key ? renderDropConfirmPanel(r.key) : ''}
          `).join('')}
        </div>
      `;

      listEl.innerHTML = templateHtml + retiredHtml;

      listEl.querySelectorAll('.meta-btn-edit').forEach(btn => {
        btn.addEventListener('click', () => {
          droppingKey = null;
          editingIndex = parseInt(btn.dataset.idx, 10);
          render();
        });
      });

      listEl.querySelectorAll('.meta-btn-drop').forEach(btn => {
        btn.addEventListener('click', () => {
          editingIndex = null;
          const k = btn.dataset.key;
          droppingKey = droppingKey === k ? null : k;
          render();
        });
      });

      listEl.querySelectorAll('.meta-btn-remove').forEach(btn => {
        btn.addEventListener('click', () => {
          const idx = parseInt(btn.dataset.idx, 10);
          templateKeys.splice(idx, 1);
          if (editingIndex === idx) editingIndex = null;
          else if (editingIndex !== null && editingIndex > idx) editingIndex--;
          dirty.markDirty();
          render();
        });
      });

      const dropCard = listEl.querySelector('.meta-drop-card');
      if (dropCard) {
        const keyToDrop = dropCard.dataset.dropKey;
        const ackCb = dropCard.querySelector('.meta-drop-ack');
        const confirmInput = dropCard.querySelector('.meta-drop-confirm-input');
        const submitBtn = dropCard.querySelector('.meta-drop-submit');

        const syncDropBtn = () => {
          const ready = ackCb.checked && confirmInput.value.trim() === keyToDrop;
          submitBtn.disabled = !ready;
          submitBtn.style.opacity = ready ? '1' : '0.5';
        };
        ackCb.addEventListener('change', syncDropBtn);
        confirmInput.addEventListener('input', syncDropBtn);

        dropCard.querySelector('.meta-drop-cancel').addEventListener('click', () => {
          droppingKey = null;
          render();
        });

        submitBtn.addEventListener('click', async () => {
          if (!ackCb.checked || confirmInput.value.trim() !== keyToDrop) return;
          try {
            submitBtn.disabled = true;
            submitBtn.textContent = 'Dropping...';
            const res = await ApiUtils.request('/api/v1/admin/metadata-keys/drop', {
              method: 'POST',
              headers: { 'Content-Type': 'application/json' },
              body: JSON.stringify({
                scope,
                key: keyToDrop,
                confirm_key: confirmInput.value.trim()
              })
            });
            droppingKey = null;
            await loadTemplateAndUsage();
            dirty.markClean();
            render();
            UIUtils.showToast(`Removed "${keyToDrop}" from ${res.updated_count} ${entityPlural}.`, 'success');
          } catch (err) {
            UIUtils.handleError(err, 'Failed to drop metadata key.');
            syncDropBtn();
            submitBtn.textContent = 'Permanently Drop Key';
          }
        });
      }

      const editCard = listEl.querySelector('.meta-edit-card');
      if (editCard) {
        const idx = parseInt(editCard.dataset.editIdx, 10);
        const editKeyEl = editCard.querySelector('.meta-edit-key');
        const editTypeEl = editCard.querySelector('.meta-edit-type');
        const editOptsWrap = editCard.querySelector('.meta-edit-opts-wrap');
        const editOptsEl = editCard.querySelector('.meta-edit-options');

        editTypeEl.addEventListener('change', () => {
          editOptsWrap.style.display = editTypeEl.value === 'Enum' ? 'block' : 'none';
        });

        editCard.querySelector('.meta-edit-cancel').addEventListener('click', () => {
          editingIndex = null;
          render();
        });

        editCard.querySelector('.meta-edit-apply').addEventListener('click', () => {
          const updatedKey = editKeyEl.value.trim();
          if (!updatedKey) {
            UIUtils.showToast('Field name cannot be empty.', 'warning');
            return;
          }
          if (templateKeys.some((d, i) => i !== idx && d.key.toLowerCase() === updatedKey.toLowerCase())) {
            UIUtils.showToast('Another field with that name already exists.', 'warning');
            return;
          }
          const updatedDef = { key: updatedKey };
          if (editTypeEl.value === 'Enum') {
            const opts = parseEnumOptions(editOptsEl.value);
            if (opts.length === 0) {
              UIUtils.showToast('Dropdowns require at least one option.', 'warning');
              return;
            }
            updatedDef.field_type = ['Enum', opts];
          } else {
            updatedDef.field_type = ['String'];
          }
          templateKeys[idx] = updatedDef;
          editingIndex = null;
          dirty.markDirty();
          render();
        });
      }
    }

    addBtn.addEventListener('click', () => {
      const key = keyInput.value.trim();
      if (!key) return;
      if (templateKeys.some(def => def.key.toLowerCase() === key.toLowerCase())) {
        UIUtils.showToast('Key already exists in template.', 'warning');
        return;
      }
      const fieldDef = { key };
      if (typeSelect.value === 'Enum') {
        const opts = parseEnumOptions(optionsInput.value);
        if (opts.length === 0) {
          UIUtils.showToast('Dropdowns require at least one option.', 'warning');
          return;
        }
        fieldDef.field_type = ['Enum', opts];
      } else {
        fieldDef.field_type = ['String'];
      }
      templateKeys.push(fieldDef);
      keyInput.value = '';
      optionsInput.value = '';
      dirty.markDirty();
      render();
    });

    saveBtn.addEventListener('click', async () => {
      try {
        saveBtn.disabled = true;
        saveBtn.textContent = 'Saving...';
        await ApiUtils.request(`/api/v1/settings/${settingKey}`, {
          method: 'PUT',
          headers: { 'Content-Type': 'application/json' },
          body: JSON.stringify({ value: templateKeys })
        });
        dirty.markClean();
        render();
        UIUtils.showToast(successMessage, 'success');
      } catch (e) {
        UIUtils.handleError(e, 'Failed to save template.');
      } finally {
        saveBtn.disabled = false;
        saveBtn.textContent = 'Save Template';
      }
    });

    render();
  }

  await wireMetadataTemplateSetting({
    settingKey: 'project_metadata_template',
    scope: 'project',
    entityPlural: 'project(s)',
    listEl: document.getElementById('metadata-template-list'),
    keyInput: document.getElementById('new-template-key'),
    typeSelect: document.getElementById('new-template-type'),
    optionsContainer: document.getElementById('options-container'),
    optionsInput: document.getElementById('new-template-options'),
    addBtn: document.getElementById('add-template-key-btn'),
    saveBtn: document.getElementById('save-template-btn'),
    successMessage: 'Project metadata template saved.'
  });

  await wireMetadataTemplateSetting({
    settingKey: 'community_metadata_template',
    scope: 'community',
    entityPlural: 'communit(ies)',
    listEl: document.getElementById('community-metadata-template-list'),
    keyInput: document.getElementById('community-new-template-key'),
    typeSelect: document.getElementById('community-new-template-type'),
    optionsContainer: document.getElementById('community-options-container'),
    optionsInput: document.getElementById('community-new-template-options'),
    addBtn: document.getElementById('community-add-template-key-btn'),
    saveBtn: document.getElementById('community-save-template-btn'),
    successMessage: 'Community metadata template saved.'
  });

  // --- Strain Domains & Taxonomic Groups ---
  function wireStringListSetting({
    settingKey,
    initialItems,
    listEl,
    inputEl,
    addBtn,
    saveBtn,
    label,
    saveLabel,
    disallowValues = []
  }) {
    const items = [...initialItems];
    const disallowed = new Set(disallowValues.map(v => v.toLowerCase()));
    const dirty = attachDirtyIndicator(saveBtn);

    function render() {
      if (items.length === 0) {
        listEl.innerHTML = `<span style="color: var(--text-secondary); font-style: italic;">No ${label.toLowerCase()} defined.</span>`;
        return;
      }
      listEl.innerHTML = items.map((val, index) => `
        <div style="display: flex; align-items: center; justify-content: space-between; background: var(--bg-dark-2); padding: 8px 12px; margin-bottom: 5px; border-radius: 4px; border: 1px solid var(--border-color); max-width: 400px;">
          <span style="font-weight: bold;">${UIUtils.escapeHTML(val)}</span>
          <button type="button" data-remove-idx="${index}" style="background: none; border: none; color: #ff4444; cursor: pointer; font-weight: bold;">✕</button>
        </div>
      `).join('');
      listEl.querySelectorAll('button[data-remove-idx]').forEach(btn => {
        btn.addEventListener('click', () => {
          items.splice(parseInt(btn.dataset.removeIdx, 10), 1);
          dirty.markDirty();
          render();
        });
      });
    }

    addBtn.addEventListener('click', () => {
      const val = inputEl.value.trim();
      if (!val) return;
      if (disallowed.has(val.toLowerCase())) {
        UIUtils.showToast(`"${val}" is already built in as the default.`, "warning");
        return;
      }
      if (items.some(g => g.toLowerCase() === val.toLowerCase())) {
        UIUtils.showToast(`${label} already exists.`, "warning");
        return;
      }
      items.push(val);
      inputEl.value = '';
      dirty.markDirty();
      render();
    });

    saveBtn.addEventListener('click', async () => {
      try {
        saveBtn.disabled = true;
        saveBtn.textContent = 'Saving...';
        await ApiUtils.request(`/api/v1/settings/${settingKey}`, {
          method: 'PUT',
          headers: { 'Content-Type': 'application/json' },
          body: JSON.stringify({ value: items })
        });
        dirty.markClean();
        UIUtils.showToast(`${label} saved.`, "success");
      } catch (e) {
        UIUtils.handleError(e, `Failed to save ${label.toLowerCase()}.`);
      } finally {
        saveBtn.disabled = false;
        saveBtn.textContent = saveLabel;
      }
    });

    render();
  }

  const [strainDomains, strainTaxonomicGroups] = await Promise.all([
    UIUtils.fetchStrainDomains(),
    UIUtils.fetchStrainTaxonomicGroups()
  ]);

  wireStringListSetting({
    settingKey: 'strain_domains',
    initialItems: strainDomains,
    listEl: document.getElementById('strain-domains-list'),
    inputEl: document.getElementById('new-strain-domain-input'),
    addBtn: document.getElementById('add-strain-domain-btn'),
    saveBtn: document.getElementById('save-strain-domains-btn'),
    label: 'Strain domains',
    saveLabel: 'Save Domains',
    disallowValues: ['Unassigned']
  });

  wireStringListSetting({
    settingKey: 'strain_taxonomic_groups',
    initialItems: strainTaxonomicGroups,
    listEl: document.getElementById('strain-taxonomic-groups-list'),
    inputEl: document.getElementById('new-taxonomic-group-input'),
    addBtn: document.getElementById('add-taxonomic-group-btn'),
    saveBtn: document.getElementById('save-taxonomic-groups-btn'),
    label: 'Strain taxonomic groups',
    saveLabel: 'Save Taxonomic Groups'
  });

  // --- Physical Storage Unit Templates ---
  const sutListEl = document.getElementById('storage-unit-templates-list');
  const sutNameEl = document.getElementById('new-sut-name');
  const sutTypeEl = document.getElementById('new-sut-type');
  const sutLayoutEl = document.getElementById('new-sut-layout');
  const sutRowsEl = document.getElementById('new-sut-rows');
  const sutColsEl = document.getElementById('new-sut-cols');
  const sutAddBtn = document.getElementById('add-sut-btn');
  const sutSaveBtn = document.getElementById('save-sut-btn');

  let storageTemplates = window.StorageUI ? await StorageUI.fetchTemplates() : [];
  const sutDirty = attachDirtyIndicator(sutSaveBtn);

  function syncSutDimInputs() {
    const kind = sutLayoutEl.value;
    sutRowsEl.style.display = kind === 'Unslotted' ? 'none' : '';
    sutColsEl.style.display = kind === 'Grid' ? '' : 'none';
  }
  sutLayoutEl.addEventListener('change', syncSutDimInputs);
  syncSutDimInputs();

  function renderStorageTemplatesList() {
    if (storageTemplates.length === 0) {
      sutListEl.innerHTML = `<span style="color: var(--text-secondary); font-style: italic;">No storage templates defined.</span>`;
      return;
    }
    sutListEl.innerHTML = storageTemplates.map((t, idx) => `
      <div style="display: flex; align-items: center; justify-content: space-between; background: var(--bg-dark-2); padding: 8px 12px; margin-bottom: 5px; border-radius: 4px; border: 1px solid var(--border-color); max-width: 520px;">
        <div>
          <span style="font-weight: bold;">${UIUtils.escapeHTML(t.name)}</span>
          <span style="font-size: 0.85em; color: var(--text-secondary); margin-left: 8px;">${UIUtils.escapeHTML(t.unit_type)} · ${UIUtils.escapeHTML(StorageUI.formatLayoutLabel(t))}</span>
        </div>
        <button type="button" data-sut-remove="${idx}" style="background: none; border: none; color: #ff4444; cursor: pointer; font-weight: bold;">✕</button>
      </div>
    `).join('');
    sutListEl.querySelectorAll('button[data-sut-remove]').forEach(btn => {
      btn.addEventListener('click', () => {
        storageTemplates.splice(parseInt(btn.dataset.sutRemove, 10), 1);
        sutDirty.markDirty();
        renderStorageTemplatesList();
      });
    });
  }

  sutAddBtn.addEventListener('click', () => {
    const name = sutNameEl.value.trim();
    if (!name) return UIUtils.showToast('Template name is required.', 'warning');
    const unit_type = sutTypeEl.value;
    const layout_kind = sutLayoutEl.value;
    const entry = { name, unit_type, layout_kind };
    if (layout_kind === 'Grid') {
      const r = parseInt(sutRowsEl.value, 10);
      const c = parseInt(sutColsEl.value, 10);
      if (isNaN(r) || r < 1 || r > 26 || isNaN(c) || c < 1 || c > 99) {
        return UIUtils.showToast('Grid dimensions must be rows 1–26 and cols 1–99.', 'warning');
      }
      entry.layout_rows = r;
      entry.layout_cols = c;
    } else if (layout_kind === 'Stack') {
      const r = parseInt(sutRowsEl.value, 10);
      if (isNaN(r) || r < 1 || r > 200) {
        return UIUtils.showToast('Stack slots must be between 1 and 200.', 'warning');
      }
      entry.layout_rows = r;
    }
    storageTemplates.push(entry);
    sutNameEl.value = '';
    sutDirty.markDirty();
    renderStorageTemplatesList();
  });

  sutSaveBtn.addEventListener('click', async () => {
    try {
      sutSaveBtn.disabled = true;
      sutSaveBtn.textContent = 'Saving...';
      await ApiUtils.request('/api/v1/settings/storage_unit_templates', {
        method: 'PUT',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({ value: storageTemplates })
      });
      sutDirty.markClean();
      UIUtils.showToast('Storage unit templates saved.', 'success');
    } catch (e) {
      UIUtils.handleError(e, 'Failed to save storage templates.');
    } finally {
      sutSaveBtn.disabled = false;
      sutSaveBtn.textContent = 'Save Storage Templates';
    }
  });

  renderStorageTemplatesList();

  // --- External Object Storage Connections ---
  const storageListEl = document.getElementById('storage-connections-list');
  const toggleStorageFormBtn = document.getElementById('btn-toggle-storage-form');
  const storageFormPanel = document.getElementById('storage-conn-form-panel');
  const cancelStorageBtn = document.getElementById('cancel-storage-conn-btn');
  const providerSelect = document.getElementById('storage-provider-select');
  const gcsFormEl = document.getElementById('storage-form-gcs');
  const s3FormEl = document.getElementById('storage-form-s3');

  const gcsInput = document.getElementById('gcs-sa-json-input');
  const gcsFileInput = document.getElementById('gcs-sa-file-input');
  const s3EndpointInput = document.getElementById('s3-endpoint-input');
  const s3RegionInput = document.getElementById('s3-region-input');
  const s3AccessKeyInput = document.getElementById('s3-access-key-input');
  const s3SecretKeyInput = document.getElementById('s3-secret-key-input');
  const saveStorageBtn = document.getElementById('save-storage-conn-btn');

  if (toggleStorageFormBtn && storageFormPanel) {
    toggleStorageFormBtn.onclick = () => {
      const isHidden = storageFormPanel.style.display === 'none';
      storageFormPanel.style.display = isHidden ? 'block' : 'none';
    };
  }

  if (cancelStorageBtn && storageFormPanel) {
    cancelStorageBtn.onclick = () => {
      storageFormPanel.style.display = 'none';
    };
  }

  if (gcsFileInput && gcsInput) {
    gcsFileInput.onchange = async (e) => {
      const file = e.target.files && e.target.files[0];
      if (!file) return;
      const text = await file.text();
      gcsInput.value = text;
      gcsFileInput.value = '';
    };
  }

  if (providerSelect) {
    providerSelect.addEventListener('change', (e) => {
      const isS3 = e.target.value === 's3';
      gcsFormEl.style.display = isS3 ? 'none' : 'block';
      s3FormEl.style.display = isS3 ? 'block' : 'none';
    });
  }

  function renderStorageConnectionsList(summary) {
    if (!storageListEl || !summary) return;
    const gcs = summary.gcs || {};
    const s3 = summary.s3 || {};

    const activeRows = [];
    if (gcs.configured) {
      const sourceNote = gcs.source === 'environment' ? 'server environment' : 'encrypted in database';
      activeRows.push({
        provider: 'gcs',
        title: 'Google Cloud Storage (gs://)',
        subtitle: `${gcs.client_email || 'Service Account'} · ${sourceNote}`
      });
    }
    if (s3.configured) {
      const sourceNote = s3.source === 'environment' ? 'server environment' : 'encrypted in database';
      activeRows.push({
        provider: 's3',
        title: 'S3 / MinIO Compatible (s3://)',
        subtitle: `${s3.endpoint_url || ''} · ${s3.region || 'us-east-1'} · ${s3.access_key_id || ''} · ${sourceNote}`
      });
    }

    if (activeRows.length === 0) {
      storageListEl.innerHTML = `<div class="storage-conn-empty">No active storage connections.</div>`;
      return;
    }

    storageListEl.innerHTML = activeRows.map(item => `
      <div class="storage-conn-row">
        <div class="storage-conn-info">
          <span class="storage-conn-title">${UIUtils.escapeHTML(item.title)}</span>
          <span class="storage-conn-detail">${UIUtils.escapeHTML(item.subtitle)}</span>
        </div>
        <button type="button" class="secondary-button artifact-btn-sm btn-revoke-storage" data-provider="${item.provider}" style="border-color: #dc3545; color: #dc3545; flex-shrink: 0;">Revoke</button>
      </div>
    `).join('');

    storageListEl.querySelectorAll('.btn-revoke-storage').forEach(btn => {
      btn.onclick = async () => {
        const provider = btn.getAttribute('data-provider');
        const label = provider === 'gcs' ? 'Google Cloud Storage (gs://)' : 'S3 / MinIO (s3://)';
        if (!confirm(`Revoke ${label} signing key?`)) return;
        try {
          btn.disabled = true;
          const payload = provider === 'gcs' ? { clear_gcs: true } : { clear_s3: true };
          const res = await ApiUtils.request('/api/v1/admin/storage-connections', {
            method: 'PUT',
            headers: { 'Content-Type': 'application/json' },
            body: JSON.stringify(payload)
          });
          renderStorageConnectionsList(res);
          UIUtils.showToast(`${label} key revoked.`, 'success');
        } catch (e) {
          UIUtils.handleError(e, 'Failed to revoke storage key');
        }
      };
    });
  }

  async function loadStorageConnectionsStatus() {
    try {
      const res = await ApiUtils.request('/api/v1/admin/storage-connections');
      renderStorageConnectionsList(res);
    } catch (_e) {
      if (storageListEl) {
        storageListEl.innerHTML = `<div class="storage-conn-empty">Could not load storage connections.</div>`;
      }
    }
  }

  if (saveStorageBtn) {
    saveStorageBtn.onclick = async () => {
      const provider = providerSelect.value;
      let payload = null;

      if (provider === 'gcs') {
        const raw = gcsInput.value.trim();
        if (!raw) return UIUtils.showToast('Paste or load a Service Account JSON key first.', 'warning');
        payload = { gcs_service_account_json: raw };
      } else {
        const accessKey = s3AccessKeyInput.value.trim();
        const secretKey = s3SecretKeyInput.value.trim();
        if (!accessKey || !secretKey) {
          return UIUtils.showToast('Access Key ID and Secret Access Key are required.', 'warning');
        }
        payload = {
          s3: {
            endpoint_url: s3EndpointInput.value.trim() || 'https://s3.amazonaws.com',
            region: s3RegionInput.value.trim() || 'us-east-1',
            access_key_id: accessKey,
            secret_access_key: secretKey
          }
        };
      }

      try {
        saveStorageBtn.disabled = true;
        saveStorageBtn.textContent = 'Saving...';
        const res = await ApiUtils.request('/api/v1/admin/storage-connections', {
          method: 'PUT',
          headers: { 'Content-Type': 'application/json' },
          body: JSON.stringify(payload)
        });
        gcsInput.value = '';
        s3SecretKeyInput.value = '';
        if (storageFormPanel) storageFormPanel.style.display = 'none';
        renderStorageConnectionsList(res);
        UIUtils.showToast('Storage connection saved (encrypted).', 'success');
      } catch (e) {
        UIUtils.handleError(e, 'Failed to save storage connection');
      } finally {
        saveStorageBtn.disabled = false;
        saveStorageBtn.textContent = 'Save Connection';
      }
    };
  }

  loadStorageConnectionsStatus();
}

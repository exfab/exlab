/* src/server/static/js/storage.js */

async function renderStorageUnitDrawer(drawerEl, { mode, unit, presetParent, presetSlot, allUnits, currentUser, onSaved, onCancel }) {
  if (!drawerEl) return;
  const isEdit = mode === 'edit' && unit;
  const isManagerOrAdmin = currentUser && (currentUser.role === 'admin' || currentUser.role === 'lab_manager');
  const templates = await StorageUI.fetchTemplates();

  const unitTypes = isManagerOrAdmin
    ? ['Lab', 'Freezer', 'Shelf', 'Rack', 'Box']
    : ['Freezer', 'Shelf', 'Rack', 'Box'];

  const placeholders = {
    Lab: 'e.g. ExFAB Lab',
    Freezer: 'e.g. -80C Freezer 1',
    Shelf: 'e.g. Shelf 2',
    Rack: 'e.g. Rack A',
    Box: 'e.g. Cryobox 1'
  };

  let defaultType = isManagerOrAdmin ? 'Lab' : 'Freezer';
  if (isEdit) {
    defaultType = unit.unit_type;
  } else if (presetParent) {
    const nextByParent = { Lab: 'Freezer', Freezer: 'Shelf', Shelf: 'Rack', Rack: 'Box' };
    defaultType = nextByParent[presetParent.unit_type] || 'Box';
  } else if ((allUnits || []).some(e => e.unit.unit_type === 'Lab')) {
    defaultType = 'Freezer';
  }

  drawerEl.style.display = 'block';
  drawerEl.innerHTML = `
    <form class="storage-conn-form-panel storage-unit-drawer-form" style="margin-top: 0; margin-bottom: 1rem;">
      <div style="display: flex; justify-content: space-between; align-items: center; margin-bottom: 0.85rem;">
        <h4 style="margin: 0;">${isEdit ? `Edit ${UIUtils.escapeHTML(unit.name)} (${UIUtils.escapeHTML(unit.short_id)})` : 'New Storage Unit'}</h4>
        <button type="button" class="artifact-ghost-btn su-cancel-btn">Close ✕</button>
      </div>

      <div style="display: flex; gap: 12px; flex-wrap: wrap;">
        <div class="form-group" style="flex: 1; min-width: 140px; margin-bottom: 0.75rem;">
          <label for="su-type">Unit Type</label>
          <select id="su-type" style="width: 100%;">
            ${unitTypes.map(t => `<option value="${t}" ${t === defaultType ? 'selected' : ''}>${t}</option>`).join('')}
          </select>
        </div>
        <div class="form-group" style="flex: 2; min-width: 220px; margin-bottom: 0.75rem;">
          <label for="su-name">Name <span style="color: #dc3545;">*</span></label>
          <input type="text" id="su-name" placeholder="${placeholders[defaultType] || 'Name'}" value="${isEdit ? UIUtils.escapeHTML(unit.name) : ''}" autocomplete="off">
        </div>
      </div>

      <div id="su-parent-row" style="display: flex; gap: 12px; flex-wrap: wrap;">
        <div class="form-group" style="flex: 2; min-width: 220px; margin-bottom: 0.75rem;">
          <label for="su-parent">Parent Location</label>
          <select id="su-parent" style="width: 100%;"></select>
        </div>
        <div class="form-group" id="su-parent-slot-group" style="flex: 1; min-width: 130px; margin-bottom: 0.75rem; display: none;">
          <label for="su-parent-slot">Slot in Parent</label>
          <input type="text" id="su-parent-slot" placeholder="e.g. 2 or A1" value="${isEdit && unit.parent_slot ? UIUtils.escapeHTML(unit.parent_slot) : (presetSlot ? UIUtils.escapeHTML(presetSlot) : '')}">
        </div>
      </div>

      <div id="su-layout-section" style="display: none;">
        ${!isEdit ? `
        <div class="form-group" id="su-template-group" style="margin-bottom: 0.75rem; display: none;">
          <label for="su-template-select">Preset Template <span class="text-secondary" style="font-weight: normal;">(optional)</span></label>
          <select id="su-template-select" style="width: 100%;"></select>
        </div>
        ` : ''}

        <div id="su-custom-layout-row" style="display: flex; gap: 12px; flex-wrap: wrap;">
          <div class="form-group" style="flex: 2; min-width: 180px; margin-bottom: 0.75rem;">
            <label for="su-layout-kind">Slot Layout</label>
            <select id="su-layout-kind" style="width: 100%;">
              <option value="Unslotted" ${!isEdit || unit.layout_kind === 'Unslotted' ? 'selected' : ''}>Unslotted (open)</option>
              <option value="Grid" ${isEdit && unit.layout_kind === 'Grid' ? 'selected' : ''}>2D Grid (A1..)</option>
              <option value="Stack" ${isEdit && unit.layout_kind === 'Stack' ? 'selected' : ''}>1D Stack (1..N)</option>
            </select>
          </div>
          <div class="form-group" id="su-rows-group" style="flex: 1; min-width: 100px; margin-bottom: 0.75rem; display: none;">
            <label for="su-rows" id="su-rows-label">Rows</label>
            <input type="number" id="su-rows" min="1" max="200" value="${isEdit && unit.layout_rows ? unit.layout_rows : 9}">
          </div>
          <div class="form-group" id="su-cols-group" style="flex: 1; min-width: 100px; margin-bottom: 0.75rem; display: none;">
            <label for="su-cols">Columns</label>
            <input type="number" id="su-cols" min="1" max="99" value="${isEdit && unit.layout_cols ? unit.layout_cols : 9}">
          </div>
        </div>
      </div>

      <div class="form-group" style="margin-bottom: 0.5rem;">
        <label for="su-notes">Notes <span class="text-secondary" style="font-weight: normal;">(optional)</span></label>
        <input type="text" id="su-notes" placeholder="e.g. Room 210, bottom shelf" value="${isEdit && unit.notes ? UIUtils.escapeHTML(unit.notes) : ''}">
      </div>

      ${!isEdit && currentUser && currentUser.role === 'admin' ? `
      <div id="su-save-template-wrap" style="display: none; margin-top: 0.6rem;">
        <label style="display: flex; align-items: center; gap: 8px; cursor: pointer; font-size: 0.85rem; color: var(--text-secondary);">
          <input type="checkbox" id="su-save-template-cb">
          <span>Save dimensions as reusable template</span>
        </label>
        <input type="text" id="su-save-template-name" placeholder="Template name (e.g. 5x5 Cryobox)" style="display: none; margin-top: 0.45rem; width: 100%; max-width: 320px;">
      </div>
      ` : ''}

      <div class="storage-conn-form-actions">
        <button type="button" class="secondary-button artifact-btn-sm su-cancel-btn">Cancel</button>
        <button type="submit" id="su-save-btn" class="button artifact-btn-sm">${isEdit ? 'Save Changes' : 'Create'}</button>
      </div>
    </form>
  `;

  const form = drawerEl.querySelector('.storage-unit-drawer-form');
  const typeSelect = drawerEl.querySelector('#su-type');
  const nameInput = drawerEl.querySelector('#su-name');
  const parentRow = drawerEl.querySelector('#su-parent-row');
  const parentSelect = drawerEl.querySelector('#su-parent');
  const parentSlotGroup = drawerEl.querySelector('#su-parent-slot-group');
  const parentSlotInput = drawerEl.querySelector('#su-parent-slot');
  const layoutSection = drawerEl.querySelector('#su-layout-section');
  const tmplGroup = drawerEl.querySelector('#su-template-group');
  const tmplSelect = drawerEl.querySelector('#su-template-select');
  const customLayoutRow = drawerEl.querySelector('#su-custom-layout-row');
  const layoutSelect = drawerEl.querySelector('#su-layout-kind');
  const rowsGroup = drawerEl.querySelector('#su-rows-group');
  const rowsLabel = drawerEl.querySelector('#su-rows-label');
  const rowsInput = drawerEl.querySelector('#su-rows');
  const colsGroup = drawerEl.querySelector('#su-cols-group');
  const colsInput = drawerEl.querySelector('#su-cols');
  const notesInput = drawerEl.querySelector('#su-notes');
  const saveTmplWrap = drawerEl.querySelector('#su-save-template-wrap');
  const saveTmplCb = drawerEl.querySelector('#su-save-template-cb');
  const saveTmplName = drawerEl.querySelector('#su-save-template-name');
  const saveBtn = drawerEl.querySelector('#su-save-btn');

  const closeDrawer = () => {
    drawerEl.style.display = 'none';
    drawerEl.innerHTML = '';
    if (onCancel) onCancel();
  };
  drawerEl.querySelectorAll('.su-cancel-btn').forEach(btn => { btn.onclick = closeDrawer; });

  let filteredTemplates = [];

  const refreshParentSlotVisibility = () => {
    const pid = parentSelect.value;
    if (!pid || parentRow.style.display === 'none') {
      parentSlotGroup.style.display = 'none';
      return;
    }
    const parentEntry = (allUnits || []).find(e => String(e.unit.id) === pid);
    parentSlotGroup.style.display = (parentEntry && parentEntry.unit.layout_kind !== 'Unslotted') ? 'block' : 'none';
  };

  const refreshLayoutDimensions = () => {
    const type = typeSelect.value;
    const supportsLayout = type === 'Shelf' || type === 'Rack' || type === 'Box';
    const usingTemplate = Boolean(tmplSelect && tmplGroup && tmplGroup.style.display !== 'none' && tmplSelect.value !== '');
    if (customLayoutRow) {
      customLayoutRow.style.display = (supportsLayout && !usingTemplate) ? 'flex' : 'none';
    }
    if (usingTemplate) {
      if (saveTmplWrap) saveTmplWrap.style.display = 'none';
      if (saveTmplCb) saveTmplCb.checked = false;
      if (saveTmplName) saveTmplName.style.display = 'none';
      return;
    }
    const kind = supportsLayout ? layoutSelect.value : 'Unslotted';
    if (!supportsLayout || kind === 'Unslotted') {
      rowsGroup.style.display = 'none';
      colsGroup.style.display = 'none';
      if (saveTmplWrap) saveTmplWrap.style.display = 'none';
    } else if (kind === 'Grid') {
      rowsLabel.textContent = 'Rows (1–26)';
      rowsInput.max = 26;
      rowsGroup.style.display = 'block';
      colsGroup.style.display = 'block';
      if (saveTmplWrap) saveTmplWrap.style.display = 'block';
    } else if (kind === 'Stack') {
      rowsLabel.textContent = 'Slots (1–200)';
      rowsInput.max = 200;
      rowsGroup.style.display = 'block';
      colsGroup.style.display = 'none';
      if (saveTmplWrap) saveTmplWrap.style.display = 'block';
    }
  };

  const refreshForUnitType = (isUserChange) => {
    const childType = typeSelect.value;
    const childRank = StorageUI.UNIT_RANKS[childType];
    nameInput.placeholder = placeholders[childType] || 'Name';

    // 1. Parent row: hidden for Lab
    if (childType === 'Lab') {
      parentRow.style.display = 'none';
      parentSelect.innerHTML = '<option value="">None</option>';
      parentSlotGroup.style.display = 'none';
    } else {
      parentRow.style.display = 'flex';
      const prevSelected = parentSelect.value || (isEdit && unit.parent_id ? String(unit.parent_id) : (presetParent ? String(presetParent.id) : ''));
      const validParents = (allUnits || []).filter(entry => {
        if (isEdit && entry.unit.id === unit.id) return false;
        return StorageUI.UNIT_RANKS[entry.unit.unit_type] < childRank;
      });
      parentSelect.innerHTML = '<option value="">None (Top-Level)</option>' +
        validParents.map(entry => {
          const shortPath = StorageUI.formatShortPath(entry.path, entry.unit.short_id, null);
          return `<option value="${entry.unit.id}" ${String(entry.unit.id) === prevSelected ? 'selected' : ''}>${UIUtils.escapeHTML(shortPath)} — ${UIUtils.escapeHTML(entry.unit.name)}</option>`;
        }).join('');
      refreshParentSlotVisibility();
    }

    // 2. Layout & Type-filtered templates: only for Shelf / Rack / Box (never Lab or Freezer)
    const supportsLayout = childType === 'Shelf' || childType === 'Rack' || childType === 'Box';
    layoutSection.style.display = supportsLayout ? 'block' : 'none';

    if (!supportsLayout) {
      layoutSelect.value = 'Unslotted';
    } else {
      if (!isEdit && (isUserChange || !unit)) {
        if (childType === 'Box') {
          layoutSelect.value = 'Grid';
          rowsInput.value = 9;
          colsInput.value = 9;
        } else if (childType === 'Rack') {
          layoutSelect.value = 'Stack';
          rowsInput.value = 12;
        } else {
          layoutSelect.value = 'Unslotted';
        }
      }
      if (tmplGroup && tmplSelect) {
        filteredTemplates = templates.filter(t => t.unit_type === childType);
        if (filteredTemplates.length > 0) {
          tmplGroup.style.display = 'block';
          tmplSelect.innerHTML = '<option value="">Custom dimensions</option>' +
            filteredTemplates.map((t, idx) => `<option value="${idx}">${UIUtils.escapeHTML(t.name)} (${UIUtils.escapeHTML(StorageUI.formatLayoutLabel(t))})</option>`).join('');
        } else {
          tmplGroup.style.display = 'none';
          tmplSelect.innerHTML = '';
        }
      }
    }
    refreshLayoutDimensions();
  };

  if (tmplSelect) {
    tmplSelect.addEventListener('change', () => {
      const idx = tmplSelect.value;
      if (idx !== '') {
        const t = filteredTemplates[parseInt(idx, 10)];
        if (t) {
          layoutSelect.value = t.layout_kind || 'Unslotted';
          if (t.layout_rows) rowsInput.value = t.layout_rows;
          if (t.layout_cols) colsInput.value = t.layout_cols;
        }
      }
      refreshLayoutDimensions();
    });
  }

  if (saveTmplCb && saveTmplName) {
    saveTmplCb.addEventListener('change', () => {
      saveTmplName.style.display = saveTmplCb.checked ? 'block' : 'none';
    });
  }

  typeSelect.addEventListener('change', () => refreshForUnitType(true));
  parentSelect.addEventListener('change', refreshParentSlotVisibility);
  layoutSelect.addEventListener('change', refreshLayoutDimensions);

  refreshForUnitType(false);
  drawerEl.scrollIntoView({ behavior: 'smooth', block: 'nearest' });
  nameInput.focus();

  form.addEventListener('submit', async (e) => {
    e.preventDefault();
    const name = nameInput.value.trim();
    if (!name) {
      UIUtils.showToast('Storage unit name is required.', 'warning');
      return;
    }
    const unitType = typeSelect.value;
    const supportsLayout = unitType === 'Shelf' || unitType === 'Rack' || unitType === 'Box';
    const parentId = unitType !== 'Lab' && parentSelect.value ? parseInt(parentSelect.value, 10) : null;
    const parentSlot = parentSlotGroup.style.display !== 'none' ? (parentSlotInput.value.trim() || null) : null;
    const layoutKind = supportsLayout ? layoutSelect.value : 'Unslotted';
    const layoutRows = layoutKind !== 'Unslotted' ? parseInt(rowsInput.value, 10) : null;
    const layoutCols = layoutKind === 'Grid' ? parseInt(colsInput.value, 10) : null;
    const notes = notesInput.value.trim() || null;

    const payload = {
      name,
      unit_type: unitType,
      parent_id: parentId,
      parent_slot: parentSlot,
      layout_kind: layoutKind,
      layout_rows: Number.isNaN(layoutRows) ? null : layoutRows,
      layout_cols: Number.isNaN(layoutCols) ? null : layoutCols,
      notes
    };

    try {
      saveBtn.disabled = true;
      saveBtn.textContent = 'Saving...';
      const url = isEdit ? `/api/v1/storage-units/${unit.id}` : '/api/v1/storage-units';
      const method = isEdit ? 'PUT' : 'POST';
      const saved = await ApiUtils.request(url, {
        method,
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify(payload)
      });

      if (saveTmplCb && saveTmplCb.checked && layoutKind !== 'Unslotted') {
        const tmplName = (saveTmplName.value || '').trim() || `${name} Template`;
        const nextTemplates = [...templates, {
          name: tmplName,
          unit_type: unitType,
          layout_kind: layoutKind,
          ...(layoutRows ? { layout_rows: layoutRows } : {}),
          ...(layoutCols ? { layout_cols: layoutCols } : {})
        }];
        await ApiUtils.request('/api/v1/settings/storage_unit_templates', {
          method: 'PUT',
          headers: { 'Content-Type': 'application/json' },
          body: JSON.stringify({ value: nextTemplates })
        });
      }

      UIUtils.showToast(isEdit ? `Updated ${saved.short_id}.` : `Created ${saved.short_id} (${saved.name}).`, 'success');
      drawerEl.style.display = 'none';
      drawerEl.innerHTML = '';
      if (onSaved) onSaved(saved);
    } catch (err) {
      UIUtils.handleError(err, 'Failed to save storage unit.');
      saveBtn.disabled = false;
      saveBtn.textContent = isEdit ? 'Save Changes' : 'Create';
    }
  });
}

async function loadStoragePage(mainElement, currentUser) {
  const isManagerOrAdmin = currentUser && (currentUser.role === 'admin' || currentUser.role === 'lab_manager');

  mainElement.innerHTML = `
    <div class="page-header">
      <div>
        <h2>Physical Storage</h2>
        <p class="text-secondary" style="margin: 4px 0 0 0; font-size: 0.92rem;">
          Browse Labs, Freezers, Shelves, Racks, and Boxes, print location barcodes, or search stored plates &amp; cryovials.
        </p>
      </div>
      <div style="display: flex; gap: 10px; align-items: center;">
        <button type="button" id="btn-print-storage-labels" class="button secondary-button">Print Barcodes</button>
        <button type="button" id="btn-new-storage-unit" class="button">+ New Storage Unit</button>
      </div>
    </div>

    <div class="card" style="margin-bottom: 1rem; padding: 0.9rem 1.1rem;">
      <form id="storage-scan-form" style="display: flex; gap: 10px; flex-wrap: wrap; align-items: center;">
        <span style="font-weight: 600;"><span class="emoji">🔍</span> Scan Barcode:</span>
        <input type="text" id="storage-scan-input" placeholder="Scan or enter LOC-0001 (Unit) or P-/S- (Container)..." style="flex: 1; min-width: 240px;" autocomplete="off">
        <button type="submit" class="button secondary-button">Jump &rarr;</button>
      </form>
    </div>

    <div id="storage-unit-form-drawer" style="display: none;"></div>

    <div class="tab-bar" style="margin-bottom: 1rem;">
      <button type="button" id="tab-btn-units" class="tab-btn active">Storage Hierarchy</button>
      <button type="button" id="tab-btn-inventory" class="tab-btn">Stored Inventory Search</button>
    </div>

    <div id="view-storage-units" class="tab-content" style="display: block;">
      <div class="storage-browser-layout">
        <aside class="storage-browser-sidebar">
          <div class="storage-sidebar-toolbar">
            <input type="text" id="filter-unit-search" placeholder="Filter locations..." autocomplete="off">
            <div style="display: flex; justify-content: space-between; align-items: center; margin-top: 6px;">
              <select id="filter-unit-type" style="font-size: 0.78rem; padding: 3px 6px;">
                <option value="">All types</option>
                <option value="Lab">Lab</option>
                <option value="Freezer">Freezer</option>
                <option value="Shelf">Shelf</option>
                <option value="Rack">Rack</option>
                <option value="Box">Box</option>
              </select>
              <div style="display: flex; gap: 4px;">
                <button type="button" id="btn-expand-all-storage" class="artifact-ghost-btn" style="padding: 2px 6px !important;">Expand</button>
                <button type="button" id="btn-collapse-all-storage" class="artifact-ghost-btn" style="padding: 2px 6px !important;">Collapse</button>
              </div>
            </div>
          </div>
          <div id="storage-units-tree-container" class="storage-sidebar-tree">Loading...</div>
        </aside>
        <section id="storage-browser-inspector" class="storage-browser-inspector">
          <div class="placeholder">Select a location from the left to inspect its contents.</div>
        </section>
      </div>
    </div>

    <div id="view-storage-inventory" class="tab-content" style="display: none;">
      <div style="display: flex; gap: 12px; margin-bottom: 1rem; flex-wrap: wrap; align-items: flex-end;">
        <div class="input-group" style="flex: 2; min-width: 220px; margin-bottom: 0;">
          <label style="font-size: 0.85em;">Subtree / Location</label>
          <div class="select-wrapper">
            <select id="inv-unit-filter" style="width: 100%;"><option value="">All Locations</option></select>
          </div>
        </div>
        <div class="input-group" style="flex: 1; min-width: 150px; margin-bottom: 0;">
          <label style="font-size: 0.85em;">Container Type</label>
          <div class="select-wrapper">
            <select id="inv-type-filter" style="width: 100%;">
              <option value="">All Containers</option>
              <option value="Plate">Plate</option>
              <option value="Cryovial">Cryovial</option>
            </select>
          </div>
        </div>
        <div class="input-group" style="flex: 2; min-width: 220px; margin-bottom: 0;">
          <label style="font-size: 0.85em;">Search Container / Sample / Strain</label>
          <input type="text" id="inv-search-input" placeholder="Short ID, plate name, strain, slot...">
        </div>
        <button type="button" id="inv-search-btn" class="button">Search</button>
      </div>
      <table id="storage-inventory-table" class="display" style="width: 100%;">
        <thead>
          <tr>
            <th>Container</th>
            <th>Name</th>
            <th>Type</th>
            <th>Samples</th>
            <th>Location Path &amp; Slot</th>
            <th>Actions</th>
          </tr>
        </thead>
        <tbody></tbody>
      </table>
      <div id="storage-inventory-map-tray" style="display: none; margin-top: 1rem;"></div>
    </div>
  `;

  let allUnits = [];
  let selectedUnitId = null;
  let expandedIds = new Set();
  let initializedExpanded = false;
  let inventoryTable = null;

  const unitsContainer = document.getElementById('storage-units-tree-container');
  const inspectorContainer = document.getElementById('storage-browser-inspector');
  const formDrawerEl = document.getElementById('storage-unit-form-drawer');
  const unitTypeFilter = document.getElementById('filter-unit-type');
  const unitSearchInput = document.getElementById('filter-unit-search');
  const invUnitFilter = document.getElementById('inv-unit-filter');
  const invTypeFilter = document.getElementById('inv-type-filter');
  const invSearchInput = document.getElementById('inv-search-input');

  const tabUnits = document.getElementById('tab-btn-units');
  const tabInv = document.getElementById('tab-btn-inventory');
  const viewUnits = document.getElementById('view-storage-units');
  const viewInv = document.getElementById('view-storage-inventory');

  tabUnits.addEventListener('click', () => {
    tabUnits.classList.add('active');
    tabInv.classList.remove('active');
    viewUnits.style.display = 'block';
    viewInv.style.display = 'none';
  });

  tabInv.addEventListener('click', () => {
    tabInv.classList.add('active');
    tabUnits.classList.remove('active');
    viewInv.style.display = 'block';
    viewUnits.style.display = 'none';
    loadInventory();
  });

  // Barcode scan jump
  document.getElementById('storage-scan-form').addEventListener('submit', async (e) => {
    e.preventDefault();
    const q = document.getElementById('storage-scan-input').value.trim();
    if (!q) return;
    try {
      const res = await ApiUtils.request(`/api/v1/lookup?q=${encodeURIComponent(q)}`);
      const matches = (res && res.matches) ? res.matches : [];
      if (matches.length === 1) {
        history.pushState({}, '', matches[0].url);
        handleRouting();
      } else if (matches.length > 1) {
        const storageMatch = matches.find(m => m.resource_type === 'storage_unit') || matches[0];
        history.pushState({}, '', storageMatch.url);
        handleRouting();
      } else {
        UIUtils.showToast(`No storage unit or container found for "${q}".`, 'warning');
      }
    } catch (err) {
      UIUtils.handleError(err, 'Lookup failed.');
    }
  });

  function buildHierarchyTree(units, typeVal, q) {
    const byId = new Map();
    const childrenByParent = new Map();
    units.forEach(entry => {
      byId.set(entry.unit.id, entry);
      const pid = entry.unit.parent_id || 0;
      if (!childrenByParent.has(pid)) childrenByParent.set(pid, []);
      childrenByParent.get(pid).push(entry);
    });

    const isFiltering = Boolean(typeVal || q);
    const directMatches = new Set();
    const visibleIds = new Set();

    if (isFiltering) {
      units.forEach(entry => {
        const u = entry.unit;
        const typeOk = !typeVal || u.unit_type === typeVal;
        const textOk = !q || `${u.short_id} ${u.name} ${entry.path_string} ${u.unit_type}`.toLowerCase().includes(q);
        if (typeOk && textOk) {
          directMatches.add(u.id);
          // Keep full ancestor chain visible so tree context is preserved
          let cur = entry;
          let guard = 0;
          while (cur && guard < 32) {
            visibleIds.add(cur.unit.id);
            cur = cur.unit.parent_id ? byId.get(cur.unit.parent_id) : null;
            guard++;
          }
        }
      });
    } else {
      units.forEach(entry => visibleIds.add(entry.unit.id));
    }

    const buildNodes = (parentId) => {
      const kids = (childrenByParent.get(parentId) || []).filter(e => visibleIds.has(e.unit.id));
      return UIUtils.sortNaturally(kids, k => `${k.unit.parent_slot || ''}\0${k.unit.name}`).map(entry => ({
        entry,
        isMatch: directMatches.has(entry.unit.id),
        children: buildNodes(entry.unit.id)
      }));
    };

    return { roots: buildNodes(0), isFiltering };
  }

  function renderTreeNodesHtml(nodes, depth, isFiltering) {
    return nodes.map(node => {
      const entry = node.entry;
      const u = entry.unit;
      const hasChildren = node.children.length > 0;
      const isExpanded = isFiltering || expandedIds.has(u.id);
      const isActive = selectedUnitId === u.id;
      const matchClass = isFiltering && node.isMatch ? 'is-filter-match' : '';
      const activeClass = isActive ? 'is-active' : '';
      const padLeft = 8 + depth * 16;

      return `
        <div class="storage-rail-item ${activeClass} ${matchClass}" data-unit-id="${u.id}" style="padding-left: ${padLeft}px;" title="${UIUtils.escapeHTML(u.name)} (${UIUtils.escapeHTML(u.short_id)} · ${UIUtils.escapeHTML(u.unit_type)})">
          <button type="button" class="storage-rail-caret ${hasChildren ? (isExpanded ? 'is-open' : '') : 'is-leaf'}" data-toggle-id="${u.id}" aria-label="Toggle children">${hasChildren ? '▸' : ''}</button>
          ${StorageUI.unitGlyph(u.unit_type)}
          <span class="storage-rail-name">${UIUtils.escapeHTML(u.name)}</span>
        </div>
        ${hasChildren && isExpanded ? renderTreeNodesHtml(node.children, depth + 1, isFiltering) : ''}
      `;
    }).join('');
  }

  function renderSidebarTree() {
    const typeVal = unitTypeFilter.value;
    const q = (unitSearchInput.value || '').trim().toLowerCase();
    const { roots, isFiltering } = buildHierarchyTree(allUnits, typeVal, q);

    if (roots.length === 0) {
      unitsContainer.innerHTML = `<div class="text-secondary" style="padding: 1rem; font-size: 0.85rem;">No matching locations.</div>`;
      if (allUnits.length === 0) {
        inspectorContainer.innerHTML = `
          <div style="text-align: center; padding: 3rem 1rem;">
            <p class="text-secondary" style="margin: 0 0 1rem 0;">No storage units defined yet. Create a Lab, Freezer, Rack, or Box to get started.</p>
            <button type="button" id="empty-create-unit-btn" class="button">+ Create Your First Storage Unit</button>
          </div>
        `;
        const emptyBtn = document.getElementById('empty-create-unit-btn');
        if (emptyBtn) {
          emptyBtn.addEventListener('click', () => renderStorageUnitDrawer(formDrawerEl, {
            mode: 'create',
            allUnits,
            currentUser,
            onSaved: (created) => { selectedUnitId = created.id; refreshUnits(); }
          }));
        }
      }
      return;
    }

    unitsContainer.innerHTML = renderTreeNodesHtml(roots, 0, isFiltering);

    unitsContainer.querySelectorAll('.storage-rail-caret:not(.is-leaf)').forEach(btn => {
      btn.addEventListener('click', (e) => {
        e.stopPropagation();
        const uid = parseInt(btn.dataset.toggleId, 10);
        if (expandedIds.has(uid)) expandedIds.delete(uid);
        else expandedIds.add(uid);
        renderSidebarTree();
      });
    });

    unitsContainer.querySelectorAll('.storage-rail-item').forEach(row => {
      row.addEventListener('click', () => {
        const uid = parseInt(row.dataset.unitId, 10);
        selectUnitInBrowser(uid);
      });
    });
  }

  function expandAncestorsOf(unitId) {
    const byId = new Map(allUnits.map(e => [e.unit.id, e.unit]));
    let cur = byId.get(unitId);
    let guard = 0;
    while (cur && cur.parent_id && guard < 32) {
      expandedIds.add(cur.parent_id);
      cur = byId.get(cur.parent_id);
      guard++;
    }
  }

  async function selectUnitInBrowser(unitId) {
    selectedUnitId = unitId;
    expandAncestorsOf(unitId);
    expandedIds.add(unitId);
    renderSidebarTree();
    await renderInspector(unitId);
  }

  async function renderInspector(unitId) {
    if (!unitId) {
      inspectorContainer.innerHTML = `<div class="placeholder">Select a location from the left to inspect its contents.</div>`;
      return;
    }
    inspectorContainer.innerHTML = `<div class="text-secondary" style="padding: 1.5rem;">Loading...</div>`;

    let detail = null;
    try {
      detail = await ApiUtils.request(`/api/v1/storage-units/${unitId}`);
    } catch (e) {
      inspectorContainer.innerHTML = `<div class="error" style="padding: 1rem;">Failed to load unit: ${UIUtils.escapeHTML(e.message || 'Unknown error')}</div>`;
      return;
    }

    const u = detail.unit;
    const canEdit = u.unit_type !== 'Lab' || isManagerOrAdmin;
    const canAddChild = u.unit_type !== 'Box';
    const canHoldContainers = u.unit_type !== 'Lab';
    const hasSlotMap = u.layout_kind !== 'Unslotted';
    const fullHref = StorageUI.buildStorageHref(u.short_id, null, { from: 'storage' });

    const breadcrumbHtml = detail.path.map((node, idx) => {
      const isLast = idx === detail.path.length - 1;
      if (isLast) return `<span>${UIUtils.escapeHTML(node.name)}</span>`;
      return `<button type="button" class="storage-crumb-btn" data-select-id="${node.id}">${UIUtils.escapeHTML(node.name)}</button>`;
    }).join(' <span class="text-secondary">›</span> ');

    const metaParts = [u.short_id, u.unit_type];
    if (u.parent_slot) metaParts.push(`Slot ${u.parent_slot}`);
    const dim = StorageUI.formatCompactLayout(u);
    if (dim) metaParts.push(dim);
    const totalOcc = detail.placements.length + detail.children.filter(c => c.parent_slot).length;
    const cap = StorageUI.formatCapacity(u, totalOcc);
    if (cap) metaParts.push(cap);

    const childCountById = new Map(allUnits.map(e => [e.unit.id, e]));

    inspectorContainer.innerHTML = `
      <div class="storage-inspector-header">
        <div>
          <div class="storage-breadcrumb" style="margin-bottom: 4px; font-size: 0.82rem;">${breadcrumbHtml}</div>
          <h3 style="margin: 0; display: flex; align-items: center; gap: 8px;">
            ${StorageUI.unitGlyph(u.unit_type)}
            <span>${UIUtils.escapeHTML(u.name)}</span>
          </h3>
          <div class="storage-tree-inline-meta" style="margin-top: 3px;">${metaParts.map(p => UIUtils.escapeHTML(p)).join(' · ')}</div>
          ${u.notes ? `<p class="text-secondary" style="margin: 6px 0 0 0; font-size: 0.88rem;">${UIUtils.escapeHTML(u.notes)}</p>` : ''}
        </div>
        <div class="storage-inspector-actions">
          <a href="${fullHref}" class="artifact-ghost-btn inspector-nav-link">Full Page ↗</a>
          ${canAddChild ? '<button type="button" id="insp-btn-add-child" class="button secondary-button artifact-btn-sm">+ Sub-Unit</button>' : ''}
          ${canEdit ? '<button type="button" id="insp-btn-edit" class="artifact-ghost-btn">Edit</button>' : ''}
          ${isManagerOrAdmin ? '<button type="button" id="insp-btn-delete" class="artifact-ghost-btn artifact-ghost-btn-danger">Delete</button>' : ''}
        </div>
      </div>

      ${detail.children.length > 0 ? `
        <div class="storage-inspector-section">
          <div class="storage-section-label">Sub-Units (${detail.children.length})</div>
          <div class="storage-child-grid">
            ${detail.children.map(c => {
              const info = childCountById.get(c.id);
              const subMeta = [c.short_id, c.unit_type];
              if (c.parent_slot) subMeta.push(`Slot ${c.parent_slot}`);
              const cDim = StorageUI.formatCompactLayout(c);
              if (cDim) subMeta.push(cDim);
              if (info) {
                const cCap = StorageUI.formatCapacity(c, info.plate_count);
                if (cCap) subMeta.push(cCap);
                else if (info.child_count > 0) subMeta.push(`${info.child_count} sub-unit${info.child_count === 1 ? '' : 's'}`);
              }
              return `
                <button type="button" class="storage-child-card" data-select-id="${c.id}">
                  <div class="storage-child-card-title">
                    ${StorageUI.unitGlyph(c.unit_type)}
                    <span>${UIUtils.escapeHTML(c.name)}</span>
                  </div>
                  <div class="storage-tree-inline-meta">${subMeta.map(p => UIUtils.escapeHTML(p)).join(' · ')}</div>
                </button>
              `;
            }).join('')}
          </div>
        </div>
      ` : ''}

      ${hasSlotMap ? `
        <div class="storage-inspector-section">
          <div style="display: flex; justify-content: space-between; align-items: center; flex-wrap: wrap; gap: 8px; margin-bottom: 0.6rem;">
            <div class="storage-section-label" style="margin: 0;">Slot Map</div>
            ${canHoldContainers ? `
              <form id="insp-quick-store-form" style="display: flex; gap: 6px; flex-wrap: wrap; align-items: center;">
                <input type="text" id="insp-store-plate" placeholder="Plate / Cryovial ID..." autocomplete="off" style="width: 175px; padding: 4px 8px; font-size: 0.85rem;">
                <input type="text" id="insp-store-slot" placeholder="Slot" style="width: 72px; padding: 4px 8px; font-size: 0.85rem;">
                <button type="submit" class="button artifact-btn-sm">Store</button>
              </form>
            ` : ''}
          </div>
          <div class="storage-map-stage">
            <div class="storage-legend" style="margin-bottom: 0.6rem;">
              <span><i class="storage-dot dot-empty"></i> Empty</span>
              <span><i class="storage-dot dot-occupied"></i> Container</span>
              <span><i class="storage-dot dot-child"></i> Sub-Unit</span>
              <span><i class="storage-dot dot-redacted"></i> Other Project</span>
            </div>
            <div id="insp-slot-graphic"></div>
          </div>
        </div>
      ` : ''}

      ${!hasSlotMap && canHoldContainers ? `
        <div class="storage-inspector-section">
          <div style="display: flex; justify-content: space-between; align-items: center; flex-wrap: wrap; gap: 8px; margin-bottom: 0.5rem;">
            <div class="storage-section-label" style="margin: 0;">Stored Containers (${detail.placements.length})</div>
            <form id="insp-unslotted-store-form" style="display: flex; gap: 6px; flex-wrap: wrap; align-items: center;">
              <input type="text" id="insp-unslotted-plate" placeholder="Plate / Cryovial ID..." autocomplete="off" style="width: 175px; padding: 4px 8px; font-size: 0.85rem;">
              <input type="text" id="insp-unslotted-slot" placeholder="Position (opt.)" style="width: 110px; padding: 4px 8px; font-size: 0.85rem;">
              <button type="submit" class="button artifact-btn-sm">Store</button>
            </form>
          </div>
          ${detail.placements.length === 0
            ? `<div class="text-secondary" style="font-size: 0.88rem;">No containers directly stored here.</div>`
            : `
              <div class="artifact-tree">
                ${detail.placements.map(p => {
                  if (p.redacted) {
                    return `<div class="artifact-file-row"><span class="text-secondary">Occupied (another project)</span></div>`;
                  }
                  const pHref = `/plates/${p.plate_id}?from=storage-unit&context_id=${encodeURIComponent(u.short_id)}&context_name=${encodeURIComponent(u.name)}`;
                  const pMeta = [StorageUI.formatContainerType(p.container_type, p.plate_format)];
                  if (p.slot) pMeta.push(p.slot);
                  return `
                    <div class="artifact-file-row">
                      <div class="artifact-file-name storage-tree-label">
                        <a href="${pHref}" class="id-link">${UIUtils.escapeHTML(p.plate_short_id)}</a>
                        <span>${UIUtils.escapeHTML(p.plate_name)}</span>
                        <span class="storage-tree-inline-meta">${pMeta.map(x => UIUtils.escapeHTML(x)).join(' · ')}</span>
                      </div>
                      <div class="artifact-file-actions">
                        <a href="${pHref}" class="artifact-ghost-btn">Open ↗</a>
                      </div>
                    </div>
                  `;
                }).join('')}
              </div>
            `
          }
        </div>
      ` : ''}

      ${detail.children.length === 0 && !hasSlotMap && !canHoldContainers ? `
        <div class="text-secondary" style="padding: 1.5rem 0; font-size: 0.9rem;">
          This ${UIUtils.escapeHTML(u.unit_type)} is empty. Click <strong>+ Sub-Unit</strong> above to add a Freezer, Shelf, Rack, or Box inside it.
        </div>
      ` : ''}
    `;

    // Wire inspector navigation & actions
    inspectorContainer.querySelectorAll('[data-select-id]').forEach(el => {
      el.addEventListener('click', () => {
        selectUnitInBrowser(parseInt(el.dataset.selectId, 10));
      });
    });

    inspectorContainer.querySelectorAll('.inspector-nav-link').forEach(link => {
      link.addEventListener('click', (e) => {
        e.preventDefault();
        const url = new URL(link.href);
        history.pushState({}, '', url.pathname + url.search);
        handleRouting();
      });
    });

    const inspGraphic = document.getElementById('insp-slot-graphic');
    const inspSlotInput = document.getElementById('insp-store-slot');
    const inspPlateInput = document.getElementById('insp-store-plate');
    if (inspGraphic) {
      const draw = (selSlot) => {
        StorageUI.renderSlotGraphic(inspGraphic, detail, {
          selectedSlot: selSlot,
          onSelectEmptySlot: (slot) => {
            if (inspSlotInput) {
              inspSlotInput.value = slot;
              draw(slot);
              if (inspPlateInput) inspPlateInput.focus();
            } else if (canAddChild) {
              renderStorageUnitDrawer(formDrawerEl, {
                mode: 'create',
                presetParent: u,
                presetSlot: slot,
                allUnits,
                currentUser,
                onSaved: () => refreshUnits()
              });
            }
          },
          onClickOccupant: (occ) => {
            if (occ.kind === 'unit' && occ.unit) {
              selectUnitInBrowser(occ.unit.id);
            } else if (occ.kind === 'plate' && occ.placement && occ.placement.plate_id) {
              history.pushState({}, '', `/plates/${occ.placement.plate_id}?from=storage-unit&context_id=${encodeURIComponent(u.short_id)}&context_name=${encodeURIComponent(u.name)}`);
              handleRouting();
            }
          }
        });
      };
      draw(null);
    }

    const bindQuickStore = (formId, pId, sId) => {
      const form = document.getElementById(formId);
      if (!form) return;
      form.addEventListener('submit', async (e) => {
        e.preventDefault();
        const plateIdent = document.getElementById(pId).value.trim();
        const slot = document.getElementById(sId).value.trim() || null;
        if (!plateIdent) return UIUtils.showToast('Enter a Plate or Cryovial Short ID.', 'warning');
        try {
          await ApiUtils.request(`/api/v1/plates/${encodeURIComponent(plateIdent)}/storage`, {
            method: 'PUT',
            headers: { 'Content-Type': 'application/json' },
            body: JSON.stringify({ storage_unit_id: u.id, slot })
          });
          UIUtils.showToast(`Stored ${plateIdent}${slot ? ' in ' + slot : ''}!`, 'success');
          await refreshUnits();
        } catch (err) {
          UIUtils.handleError(err, 'Failed to store container.');
        }
      });
    };
    bindQuickStore('insp-quick-store-form', 'insp-store-plate', 'insp-store-slot');
    bindQuickStore('insp-unslotted-store-form', 'insp-unslotted-plate', 'insp-unslotted-slot');

    const addChildBtn = document.getElementById('insp-btn-add-child');
    if (addChildBtn) {
      addChildBtn.addEventListener('click', () => {
        renderStorageUnitDrawer(formDrawerEl, {
          mode: 'create',
          presetParent: u,
          presetSlot: inspSlotInput ? inspSlotInput.value.trim() : null,
          allUnits,
          currentUser,
          onSaved: (created) => { selectedUnitId = created.id; refreshUnits(); }
        });
      });
    }
    const editBtn = document.getElementById('insp-btn-edit');
    if (editBtn) {
      editBtn.addEventListener('click', () => {
        renderStorageUnitDrawer(formDrawerEl, { mode: 'edit', unit: u, allUnits, currentUser, onSaved: () => refreshUnits() });
      });
    }
    const delBtn = document.getElementById('insp-btn-delete');
    if (delBtn) {
      delBtn.addEventListener('click', async () => {
        if (!confirm(`Delete storage unit ${u.short_id} (${u.name})?`)) return;
        try {
          await ApiUtils.request(`/api/v1/storage-units/${u.id}`, { method: 'DELETE' });
          UIUtils.showToast(`Deleted ${u.short_id}.`, 'success');
          selectedUnitId = u.parent_id || null;
          await refreshUnits();
        } catch (err) {
          UIUtils.handleError(err, 'Could not delete storage unit.');
        }
      });
    }
  }

  async function refreshUnits() {
    try {
      allUnits = await StorageUI.fetchUnits();
      invUnitFilter.innerHTML = '<option value="">All Locations</option>' +
        allUnits.map(e => `<option value="${e.unit.id}">${UIUtils.escapeHTML(StorageUI.formatShortPath(e.path, e.unit.short_id, null))} — ${UIUtils.escapeHTML(e.unit.name)}</option>`).join('');
      if (!initializedExpanded) {
        allUnits.forEach(e => {
          if (e.unit.unit_type === 'Lab' || e.unit.unit_type === 'Freezer') {
            expandedIds.add(e.unit.id);
          }
        });
        initializedExpanded = true;
      }
      if (!selectedUnitId || !allUnits.some(e => e.unit.id === selectedUnitId)) {
        const firstRoot = allUnits.find(e => !e.unit.parent_id) || allUnits[0];
        selectedUnitId = firstRoot ? firstRoot.unit.id : null;
      }
      if (selectedUnitId) expandAncestorsOf(selectedUnitId);
      renderSidebarTree();
      if (selectedUnitId) {
        await renderInspector(selectedUnitId);
      }
    } catch (e) {
      UIUtils.handleError(e, 'Failed to load storage units.');
      unitsContainer.innerHTML = `<div class="error">Failed to load storage units.</div>`;
    }
  }

  async function loadInventory() {
    const params = new URLSearchParams();
    if (invUnitFilter.value) params.set('unit', invUnitFilter.value);
    if (invTypeFilter.value) params.set('container_type', invTypeFilter.value);
    if (invSearchInput.value.trim()) params.set('q', invSearchInput.value.trim());

    try {
      const res = await ApiUtils.request(`/api/v1/storage-locations?${params.toString()}`);
      const items = (res && res.data) ? res.data : [];
      const tableEl = $('#storage-inventory-table');
      if ($.fn.DataTable.isDataTable('#storage-inventory-table')) {
        tableEl.DataTable().destroy();
      }
      const tbody = tableEl.find('tbody');
      tbody.html(items.map(it => {
        const p = it.plate;
        const slot = it.location.slot;
        const href = StorageUI.buildStorageHref(it.unit.short_id, slot);
        return `
          <tr>
            <td><a href="/plates/${p.id}" class="id-link">${UIUtils.escapeHTML(p.short_id)}</a></td>
            <td><a href="/plates/${p.id}">${UIUtils.escapeHTML(p.name)}</a></td>
            <td>${UIUtils.escapeHTML(StorageUI.formatContainerType(p.container_type, p.plate_format))}</td>
            <td>${it.sample_count}</td>
            <td>${StorageUI.formatStorageLinkHtml(it, { from: 'storage' })}</td>
            <td style="white-space: nowrap;">
              <button type="button" class="secondary-button artifact-btn-sm inv-btn-map" data-unit="${UIUtils.escapeHTML(it.unit.short_id)}" data-slot="${UIUtils.escapeHTML(slot || '')}" data-title="${UIUtils.escapeHTML(p.short_id + ' — ' + p.name)}"><span class="emoji">🗺️</span> Map</button>
              <button type="button" class="secondary-button artifact-btn-sm inv-btn-move" data-plate-id="${p.id}">Move</button>
            </td>
          </tr>
        `;
      }).join(''));

      inventoryTable = tableEl.DataTable({
        order: [[4, 'asc']],
        dom: '<"top"lBf>rt<"bottom"ip><"clear">',
        buttons: [
          {
            extend: 'colvis',
            text: '⚙️ Columns',
            collectionLayout: 'fixed columns',
            popoverTitle: 'Toggle Columns Visibility'
          }
        ],
        columnDefs: [
          { type: 'natural', targets: [0, 4] },
          { orderable: false, targets: [5] }
        ]
      });

      const invMapTray = document.getElementById('storage-inventory-map-tray');
      let activeInvMapKey = null;
      if (invMapTray) {
        invMapTray.style.display = 'none';
        invMapTray.innerHTML = '';
      }
      tbody.off('click', '.inv-btn-map').on('click', '.inv-btn-map', async function () {
        if (!invMapTray) return;
        const key = `${this.dataset.unit}:${this.dataset.slot || ''}`;
        if (activeInvMapKey === key && invMapTray.style.display !== 'none') {
          invMapTray.style.display = 'none';
          activeInvMapKey = null;
          this.innerHTML = '<span class="emoji">🗺️</span> Map';
          return;
        }
        tbody.find('.inv-btn-map').html('<span class="emoji">🗺️</span> Map');
        activeInvMapKey = key;
        this.innerHTML = '<span class="emoji">🗺️</span> Hide';
        invMapTray.style.display = 'block';
        await StorageUI.renderInlineMapTray(invMapTray, {
          unitShortId: this.dataset.unit,
          highlightSlot: this.dataset.slot || null,
          backContext: { from: 'storage' },
          onClose: () => {
            invMapTray.style.display = 'none';
            activeInvMapKey = null;
            this.innerHTML = '<span class="emoji">🗺️</span> Map';
          }
        });
      });
      tbody.find('.inv-btn-move').on('click', function () {
        const pid = parseInt(this.dataset.plateId, 10);
        const found = items.find(i => i.plate.id === pid);
        if (found) {
          StorageUI.openMoveToStorageModal({
            plate: found.plate,
            onSaved: () => { loadInventory(); refreshUnits(); }
          });
        }
      });
    } catch (e) {
      UIUtils.handleError(e, 'Failed to load stored inventory.');
    }
  }

  function renderPrintBarcodesDrawer() {
    if (allUnits.length === 0) {
      UIUtils.showToast('Create at least one storage unit before printing barcodes.', 'info');
      return;
    }
    formDrawerEl.style.display = 'block';
    formDrawerEl.innerHTML = `
      <div class="storage-conn-form-panel" style="margin-top: 0; margin-bottom: 1rem;">
        <div style="display: flex; justify-content: space-between; align-items: center; margin-bottom: 0.75rem;">
          <h4 style="margin: 0;">Print Storage Unit Barcodes</h4>
          <button type="button" class="artifact-ghost-btn pb-close-btn">Close ✕</button>
        </div>
        <div style="display: flex; gap: 10px; flex-wrap: wrap; align-items: center; margin-bottom: 0.65rem;">
          <input type="text" id="pb-filter-input" placeholder="Filter units by name, LOC ID, or type..." style="flex: 1; min-width: 200px;">
          <label style="display: inline-flex; align-items: center; gap: 6px; font-size: 0.85rem; cursor: pointer;">
            <input type="checkbox" id="pb-select-all">
            <span>Select all visible</span>
          </label>
        </div>
        <div id="pb-units-list" style="max-height: 220px; overflow-y: auto; border: 1px solid var(--border-color); border-radius: 4px; background: var(--bg-dark-1); padding: 4px 8px;"></div>
        <div class="storage-conn-form-actions">
          <button type="button" class="secondary-button artifact-btn-sm pb-close-btn">Cancel</button>
          <button type="button" id="pb-confirm-print" class="button artifact-btn-sm">Print Selected</button>
        </div>
      </div>
    `;

    const selected = new Set();
    if (selectedUnitId) selected.add(selectedUnitId);

    const listEl = formDrawerEl.querySelector('#pb-units-list');
    const filterEl = formDrawerEl.querySelector('#pb-filter-input');
    const selectAllEl = formDrawerEl.querySelector('#pb-select-all');

    const close = () => {
      formDrawerEl.style.display = 'none';
      formDrawerEl.innerHTML = '';
    };
    formDrawerEl.querySelectorAll('.pb-close-btn').forEach(btn => { btn.onclick = close; });

    const renderList = () => {
      const q = (filterEl.value || '').trim().toLowerCase();
      const visible = allUnits.filter(e => {
        if (!q) return true;
        return `${e.unit.short_id} ${e.unit.name} ${e.unit.unit_type} ${e.path_string}`.toLowerCase().includes(q);
      });
      if (visible.length === 0) {
        listEl.innerHTML = `<div class="text-secondary" style="padding: 8px; font-size: 0.85rem;">No matching units.</div>`;
        return;
      }
      listEl.innerHTML = visible.map(e => {
        const u = e.unit;
        const shortPath = StorageUI.formatShortPath(e.path, u.short_id, null);
        return `
          <label style="display: flex; align-items: center; gap: 8px; padding: 5px 4px; border-bottom: 1px solid var(--border-color); cursor: pointer; font-size: 0.88rem;">
            <input type="checkbox" class="pb-unit-cb" value="${u.id}" ${selected.has(u.id) ? 'checked' : ''}>
            <span style="font-weight: 600;">${UIUtils.escapeHTML(u.name)}</span>
            <span class="storage-tree-inline-meta">${UIUtils.escapeHTML(shortPath)} · ${UIUtils.escapeHTML(u.unit_type)}</span>
          </label>
        `;
      }).join('');
      listEl.querySelectorAll('.pb-unit-cb').forEach(cb => {
        cb.addEventListener('change', () => {
          const id = parseInt(cb.value, 10);
          if (cb.checked) selected.add(id);
          else selected.delete(id);
        });
      });
      selectAllEl.checked = visible.length > 0 && visible.every(e => selected.has(e.unit.id));
    };

    filterEl.addEventListener('input', renderList);
    selectAllEl.addEventListener('change', () => {
      const q = (filterEl.value || '').trim().toLowerCase();
      allUnits.forEach(e => {
        const matches = !q || `${e.unit.short_id} ${e.unit.name} ${e.unit.unit_type} ${e.path_string}`.toLowerCase().includes(q);
        if (matches) {
          if (selectAllEl.checked) selected.add(e.unit.id);
          else selected.delete(e.unit.id);
        }
      });
      renderList();
    });

    formDrawerEl.querySelector('#pb-confirm-print').addEventListener('click', () => {
      const items = allUnits
        .filter(e => selected.has(e.unit.id))
        .map(e => ({ short_id: e.unit.short_id, name: e.unit.name }));
      if (items.length === 0) {
        UIUtils.showToast('Select at least one storage unit to print.', 'warning');
        return;
      }
      if (window.PrintService) {
        PrintService.renderPreview('storage_unit', items);
      }
    });

    renderList();
    formDrawerEl.scrollIntoView({ behavior: 'smooth', block: 'nearest' });
  }

  document.getElementById('btn-print-storage-labels').addEventListener('click', renderPrintBarcodesDrawer);
  document.getElementById('btn-new-storage-unit').addEventListener('click', () => {
    renderStorageUnitDrawer(formDrawerEl, { mode: 'create', allUnits, currentUser, onSaved: (created) => { selectedUnitId = created.id; refreshUnits(); } });
  });
  document.getElementById('btn-expand-all-storage').addEventListener('click', () => {
    allUnits.forEach(e => expandedIds.add(e.unit.id));
    renderSidebarTree();
  });
  document.getElementById('btn-collapse-all-storage').addEventListener('click', () => {
    expandedIds.clear();
    renderSidebarTree();
  });
  unitTypeFilter.addEventListener('change', renderSidebarTree);
  unitSearchInput.addEventListener('input', renderSidebarTree);
  document.getElementById('inv-search-btn').addEventListener('click', loadInventory);
  invSearchInput.addEventListener('keydown', (e) => { if (e.key === 'Enter') { e.preventDefault(); loadInventory(); } });

  await refreshUnits();
}

async function loadStorageUnitDetailPage(mainElement, unitIdentifier, currentUser) {
  const isManagerOrAdmin = currentUser && (currentUser.role === 'admin' || currentUser.role === 'lab_manager');
  const urlParams = new URLSearchParams(window.location.search);
  const highlightSlot = urlParams.get('highlight');

  mainElement.innerHTML = `<div class="placeholder">Loading storage unit details...</div>`;

  let detail = null;
  let allUnits = [];
  try {
    const [d, units] = await Promise.all([
      ApiUtils.request(`/api/v1/storage-units/${encodeURIComponent(unitIdentifier)}`),
      StorageUI.fetchUnits()
    ]);
    detail = d;
    allUnits = units;
  } catch (e) {
    UIUtils.handleError(e, 'Failed to load storage unit.');
    mainElement.innerHTML = `<div class="page-header"><a href="/storage" class="back-arrow">← Back to Storage</a></div><div class="error">${UIUtils.escapeHTML(e.message || 'Storage unit not found.')}</div>`;
    return;
  }

  const u = detail.unit;
  const canEdit = u.unit_type !== 'Lab' || isManagerOrAdmin;
  const canAddChild = u.unit_type !== 'Box';
  const canHoldContainers = u.unit_type !== 'Lab';
  const hasSlotMap = u.layout_kind !== 'Unslotted';

  const parentNode = detail.path.length > 1 ? detail.path[detail.path.length - 2] : null;
  const backLinkHtml = generateBackArrow('/storage');
  const currentBackContext = urlParams.get('from')
    ? {
        from: urlParams.get('from'),
        contextId: urlParams.get('context_id'),
        contextName: urlParams.get('context_name')
      }
    : null;
  const unitBackContext = { from: 'storage-unit', contextId: u.short_id, contextName: u.name };

  const ancestorNodes = detail.path.slice(0, -1);
  const pathHtml = ancestorNodes.length === 0
    ? '<span class="text-secondary">Top-Level</span>'
    : ancestorNodes.map(node =>
        `<a href="/storage/${encodeURIComponent(node.short_id)}" class="su-nav-link">${UIUtils.escapeHTML(node.name)}</a>`
      ).join(' <span class="text-secondary">›</span> ');

  const totalOccupied = detail.placements.length + detail.children.filter(c => c.parent_slot).length;
  let occupancyText = '';
  if (u.layout_kind === 'Grid') {
    const cap = (u.layout_rows || 0) * (u.layout_cols || 0);
    occupancyText = `${totalOccupied} / ${cap} slots occupied`;
  } else if (u.layout_kind === 'Stack') {
    occupancyText = `${totalOccupied} / ${u.layout_rows || 0} slots occupied`;
  } else {
    const parts = [];
    if (canAddChild) parts.push(`${detail.children.length} sub-unit${detail.children.length === 1 ? '' : 's'}`);
    if (canHoldContainers) parts.push(`${detail.placements.length} container${detail.placements.length === 1 ? '' : 's'}`);
    occupancyText = parts.join(' · ') || '—';
  }

  const createdStr = new Date(u.created_at * 1000).toLocaleString();
  const defaultTab = hasSlotMap ? 'map' : (canAddChild ? 'children' : 'containers');

  mainElement.innerHTML = `
    <div class="page-header">
      <div style="display: flex; align-items: center; gap: 15px;">
        ${backLinkHtml}
        <h2>Storage Unit Details</h2>
      </div>
      <div id="action-buttons">
        ${canEdit ? '<button type="button" id="su-btn-edit" class="button">Edit</button>' : ''}
      </div>
    </div>

    <div id="collapsible-bar" class="collapsible-bar">
      <span class="collapsible-chevron">▸</span> <span>Show actions</span>
    </div>
    <div id="collapsible-actions" class="collapsible-content">
      <button type="button" id="su-btn-print" class="button secondary-button">Print Barcode</button>
      ${detail.children.length > 0 ? '<button type="button" id="su-btn-print-children" class="button secondary-button">Print Child Labels</button>' : ''}
      ${canAddChild ? '<button type="button" id="su-btn-add-child" class="button secondary-button">+ Add Sub-Unit</button>' : ''}
      ${isManagerOrAdmin ? '<button type="button" id="su-btn-delete" class="button" style="background-color: #dc3545; border-color: #dc3545; color: white;">Delete</button>' : ''}
    </div>

    <div id="su-detail-form-drawer" style="display: none; margin-top: 0.75rem;"></div>

    <div class="info-grid">
      <div class="info-item"><span class="info-key">ID</span><span class="info-value"><code>${UIUtils.escapeHTML(u.short_id)}</code></span></div>
      <div class="info-item"><span class="info-key">Name</span><span class="info-value">${UIUtils.escapeHTML(u.name)}</span></div>
      <div class="info-item"><span class="info-key">Type</span><span class="info-value">${UIUtils.escapeHTML(u.unit_type)}</span></div>
      <div class="info-item"><span class="info-key">Parent Path</span><span class="info-value">${pathHtml}</span></div>
      ${u.parent_slot ? `<div class="info-item"><span class="info-key">Parent Slot</span><span class="info-value"><code>${UIUtils.escapeHTML(u.parent_slot)}</code></span></div>` : ''}
      <div class="info-item"><span class="info-key">Layout</span><span class="info-value">${UIUtils.escapeHTML(StorageUI.formatLayoutLabel(u))}</span></div>
      <div class="info-item"><span class="info-key">Occupancy</span><span class="info-value">${UIUtils.escapeHTML(occupancyText)}</span></div>
      ${u.notes ? `<div class="info-item"><span class="info-key">Notes</span><span class="info-value" style="white-space: pre-wrap;">${UIUtils.escapeHTML(u.notes)}</span></div>` : ''}
      <div class="info-item"><span class="info-key">Created</span><span class="info-value">${UIUtils.escapeHTML(createdStr)}</span></div>
    </div>

    ${highlightSlot ? `
      <div class="storage-highlight-banner" style="margin-top: 1rem; margin-bottom: 0; display: flex; justify-content: space-between; align-items: center; gap: 10px;">
        <span>Highlighting target slot <strong>${UIUtils.escapeHTML(highlightSlot)}</strong> in <strong>${UIUtils.escapeHTML(u.name)}</strong> (${UIUtils.escapeHTML(u.short_id)})</span>
        <button type="button" id="su-clear-highlight-btn" class="artifact-ghost-btn">Clear ✕</button>
      </div>
    ` : ''}

    <div class="tab-bar" style="margin-top: 1.5rem;">
      ${hasSlotMap ? `<button type="button" id="tab-btn-su-map" class="tab-btn">Slot Map</button>` : ''}
      ${canAddChild ? `<button type="button" id="tab-btn-su-children" class="tab-btn">Sub-Units (${detail.children.length})</button>` : ''}
      ${canHoldContainers ? `<button type="button" id="tab-btn-su-containers" class="tab-btn">Stored Containers (${detail.placements.length})</button>` : ''}
    </div>

    ${hasSlotMap ? `
      <div id="view-su-map" class="tab-content" style="display: none;">
        <div class="table-header" style="flex-wrap: wrap; gap: 10px;">
          <h3>Slot Map</h3>
          ${canHoldContainers ? `
            <form id="su-quick-store-form" class="action-bar" style="flex-wrap: wrap; gap: 8px;">
              <input type="text" id="su-store-plate-input" placeholder="Scan Plate / Cryovial ID..." autocomplete="off" style="min-width: 200px;">
              <input type="text" id="su-store-slot-input" placeholder="${u.layout_kind === 'Grid' ? 'Slot (e.g. B4)' : 'Slot (e.g. 3)'}" style="width: 115px;">
              <button type="submit" class="button">Store</button>
            </form>
          ` : ''}
        </div>
        <div class="storage-map-stage">
          <div class="storage-legend" style="margin-bottom: 0.75rem;">
            <span><i class="storage-dot dot-empty"></i> Empty (click to select)</span>
            <span><i class="storage-dot dot-occupied"></i> Stored Container</span>
            <span><i class="storage-dot dot-child"></i> Sub-Unit</span>
            <span><i class="storage-dot dot-redacted"></i> Occupied (Other Project)</span>
          </div>
          <div id="su-slot-graphic"></div>
        </div>
      </div>
    ` : ''}

    ${canAddChild ? `
      <div id="view-su-children" class="tab-content" style="display: none;">
        <div class="table-header">
          <h3>Sub-Units</h3>
          <div class="action-bar">
            <button type="button" id="su-tab-add-child" class="button">+ Add Sub-Unit</button>
          </div>
        </div>
        ${detail.children.length === 0
          ? '<div class="artifact-tree"><p class="text-secondary" style="margin: 0.65rem 0.4rem;">No shelves, racks, or boxes inside this unit yet.</p></div>'
          : `
            <div class="artifact-tree">
              ${detail.children.map(c => {
                const cMeta = [c.short_id, c.unit_type];
                if (c.parent_slot) cMeta.push(`Slot ${c.parent_slot}`);
                const cDim = StorageUI.formatCompactLayout(c);
                if (cDim) cMeta.push(cDim);
                const childHref = StorageUI.buildStorageHref(c.short_id, null, unitBackContext);
                return `
                  <div class="artifact-file-row">
                    <div class="artifact-file-name storage-tree-label">
                      ${StorageUI.unitGlyph(c.unit_type)}
                      <a href="${childHref}" class="storage-tree-link su-nav-link">${UIUtils.escapeHTML(c.name)}</a>
                      <span class="storage-tree-inline-meta">${cMeta.map(x => UIUtils.escapeHTML(x)).join(' · ')}</span>
                    </div>
                    <div class="artifact-file-actions">
                      <a href="${childHref}" class="artifact-ghost-btn su-nav-link">Open ↗</a>
                    </div>
                  </div>
                `;
              }).join('')}
            </div>
          `
        }
      </div>
    ` : ''}

    ${canHoldContainers ? `
      <div id="view-su-containers" class="tab-content" style="display: none;">
        <div class="table-header" style="flex-wrap: wrap; gap: 10px;">
          <h3>Stored Containers</h3>
          <div class="action-bar" style="flex-wrap: wrap; gap: 8px;">
            ${!hasSlotMap ? `
              <form id="su-unslotted-store-form" style="display: flex; gap: 8px; flex-wrap: wrap; align-items: center;">
                <input type="text" id="su-unslotted-plate-input" placeholder="Scan Plate / Cryovial ID..." autocomplete="off" style="min-width: 190px;">
                <input type="text" id="su-unslotted-slot-input" placeholder="Position note (opt.)" style="width: 145px;">
                <button type="submit" class="button">Store</button>
              </form>
            ` : ''}
          </div>
        </div>
        <table id="su-containers-table" class="display" style="width: 100%;">
          <thead>
            <tr>
              <th>Slot</th>
              <th>Short ID</th>
              <th>Name</th>
              <th>Type</th>
              <th>Samples</th>
              <th>Actions</th>
            </tr>
          </thead>
          <tbody></tbody>
        </table>
      </div>
    ` : ''}
  `;

  const reload = () => loadStorageUnitDetailPage(mainElement, u.short_id, currentUser);
  const detailDrawerEl = document.getElementById('su-detail-form-drawer');

  const clearHighlightBtn = document.getElementById('su-clear-highlight-btn');
  if (clearHighlightBtn) {
    clearHighlightBtn.addEventListener('click', () => {
      history.replaceState({}, '', StorageUI.buildStorageHref(u.short_id, null, currentBackContext));
      reload();
    });
  }

  // Collapsible actions bar (matching project-details / sample-details / well-viewer)
  const collapsibleBar = document.getElementById('collapsible-bar');
  const collapsibleContent = document.getElementById('collapsible-actions');
  const collapsibleChevron = collapsibleBar ? collapsibleBar.querySelector('.collapsible-chevron') : null;
  if (collapsibleBar && collapsibleContent) {
    collapsibleBar.onclick = () => {
      const isOpen = collapsibleContent.classList.toggle('open');
      if (collapsibleChevron) collapsibleChevron.textContent = isOpen ? '▾' : '▸';
      collapsibleBar.querySelector('span:last-child').textContent = isOpen ? 'Hide actions' : 'Show actions';
    };
  }

  // SPA navigation links
  mainElement.querySelectorAll('.su-nav-link').forEach(link => {
    link.addEventListener('click', (e) => {
      e.preventDefault();
      const url = new URL(link.href);
      history.pushState({}, '', url.pathname + url.search);
      handleRouting();
    });
  });

  // Tab switching
  const switchTab = (tabName) => {
    mainElement.querySelectorAll('.tab-content').forEach(el => { el.style.display = 'none'; });
    mainElement.querySelectorAll('.tab-btn').forEach(btn => btn.classList.remove('active'));
    const viewEl = document.getElementById(`view-su-${tabName}`);
    const btnEl = document.getElementById(`tab-btn-su-${tabName}`);
    if (viewEl) viewEl.style.display = 'block';
    if (btnEl) btnEl.classList.add('active');
    if (tabName === 'containers' && $.fn.DataTable.isDataTable('#su-containers-table')) {
      $('#su-containers-table').DataTable().columns.adjust().draw();
    }
  };

  const tabMapBtn = document.getElementById('tab-btn-su-map');
  const tabChildrenBtn = document.getElementById('tab-btn-su-children');
  const tabContainersBtn = document.getElementById('tab-btn-su-containers');
  if (tabMapBtn) tabMapBtn.addEventListener('click', () => switchTab('map'));
  if (tabChildrenBtn) tabChildrenBtn.addEventListener('click', () => switchTab('children'));
  if (tabContainersBtn) tabContainersBtn.addEventListener('click', () => switchTab('containers'));

  // Graphic rendering & slot interaction
  const slotInput = document.getElementById('su-store-slot-input');
  const plateInput = document.getElementById('su-store-plate-input');
  const graphicEl = document.getElementById('su-slot-graphic');
  if (graphicEl) {
    const draw = (selectedSlot) => {
      StorageUI.renderSlotGraphic(graphicEl, detail, {
        highlightSlot,
        selectedSlot,
        onSelectEmptySlot: (slot) => {
          if (slotInput) {
            slotInput.value = slot;
            draw(slot);
            if (plateInput) plateInput.focus();
            UIUtils.showToast(`Selected open slot ${slot}.`, 'info');
          } else if (canAddChild) {
            renderStorageUnitDrawer(detailDrawerEl, { mode: 'create', presetParent: u, presetSlot: slot, allUnits, currentUser, onSaved: reload });
          }
        },
        onClickOccupant: (occ) => {
          if (occ.kind === 'unit') {
            history.pushState({}, '', StorageUI.buildStorageHref(occ.short_id, null, unitBackContext));
            handleRouting();
          } else if (occ.kind === 'plate' && occ.placement && occ.placement.plate_id) {
            history.pushState({}, '', `/plates/${occ.placement.plate_id}?from=storage-unit&context_id=${encodeURIComponent(u.short_id)}&context_name=${encodeURIComponent(u.name)}`);
            handleRouting();
          }
        }
      });
    };
    draw(null);
  }

  // Stored containers DataTable
  if (canHoldContainers) {
    const tableEl = $('#su-containers-table');
    if ($.fn.DataTable.isDataTable('#su-containers-table')) {
      tableEl.DataTable().destroy();
    }
    const tbodyHtml = detail.placements.map(p => {
      const isHl = highlightSlot && p.slot && p.slot.toUpperCase() === highlightSlot.toUpperCase();
      const rowStyle = isHl ? 'style="background: rgba(255, 193, 7, 0.14);"' : '';
      if (p.redacted) {
        return `
          <tr ${rowStyle}>
            <td><code>${UIUtils.escapeHTML(p.slot || '—')}</code></td>
            <td class="text-secondary">Occupied</td>
            <td class="text-secondary">Another project</td>
            <td class="text-secondary">—</td>
            <td class="text-secondary">—</td>
            <td class="text-secondary">—</td>
          </tr>
        `;
      }
      const plateHref = `/plates/${p.plate_id}?from=storage-unit&context_id=${encodeURIComponent(u.short_id)}&context_name=${encodeURIComponent(u.name)}`;
      return `
        <tr ${rowStyle}>
          <td><code>${UIUtils.escapeHTML(p.slot || '—')}</code></td>
          <td><a href="${plateHref}" class="id-link">${UIUtils.escapeHTML(p.plate_short_id)}</a></td>
          <td><a href="${plateHref}">${UIUtils.escapeHTML(p.plate_name)}</a></td>
          <td>${UIUtils.escapeHTML(StorageUI.formatContainerType(p.container_type, p.plate_format))}</td>
          <td>${p.sample_count ?? 0}</td>
          <td style="white-space: nowrap;">
            <button type="button" class="artifact-ghost-btn pl-btn-move" data-plate-id="${p.plate_id}">Move</button>
            <button type="button" class="artifact-ghost-btn pl-btn-print" data-short="${UIUtils.escapeHTML(p.plate_short_id)}" data-name="${UIUtils.escapeHTML(p.plate_name)}">Label</button>
            <button type="button" class="artifact-ghost-btn artifact-ghost-btn-danger pl-btn-checkout" data-plate-id="${p.plate_id}" data-short="${UIUtils.escapeHTML(p.plate_short_id)}">Check Out</button>
          </td>
        </tr>
      `;
    }).join('');
    tableEl.find('tbody').html(tbodyHtml);
    tableEl.DataTable({
      pageLength: 25,
      order: [[0, 'asc']],
      dom: '<"top"lBf>rt<"bottom"ip><"clear">',
      buttons: [
        {
          extend: 'colvis',
          text: '⚙️ Columns',
          collectionLayout: 'fixed columns',
          popoverTitle: 'Toggle Columns Visibility'
        }
      ],
      language: { emptyTable: 'No containers currently stored in this unit.' },
      columnDefs: [
        { type: 'natural', targets: [0, 1, 2] },
        { orderable: false, targets: [5] }
      ]
    });
  }

  // Store container handler (shared between arrayed map bar & unslotted tab form)
  const submitQuickStore = async (pInput, sInput) => {
    const plateIdent = pInput.value.trim();
    const slot = sInput.value.trim() || null;
    if (!plateIdent) {
      UIUtils.showToast('Scan or enter a Plate or Cryovial Short ID.', 'warning');
      return;
    }
    try {
      const res = await ApiUtils.request(`/api/v1/plates/${encodeURIComponent(plateIdent)}/storage`, {
        method: 'PUT',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({ storage_unit_id: u.id, slot })
      });
      const movedHighlighted = highlightSlot && detail.placements.some(p =>
        !p.redacted &&
        p.slot && p.slot.toUpperCase() === highlightSlot.toUpperCase() &&
        (String(p.plate_id) === plateIdent || (p.plate_short_id && p.plate_short_id.toUpperCase() === plateIdent.toUpperCase()))
      );
      if (movedHighlighted && res && res.location) {
        history.replaceState({}, '', StorageUI.buildStorageHref(u.short_id, res.location.slot, currentBackContext));
      }
      UIUtils.showToast(`Stored ${plateIdent}${res && res.location && res.location.slot ? ' in ' + res.location.slot : ''}!`, 'success');
      reload();
    } catch (err) {
      UIUtils.handleError(err, 'Failed to store container.');
    }
  };

  const storeForm = document.getElementById('su-quick-store-form');
  if (storeForm) {
    storeForm.addEventListener('submit', (e) => {
      e.preventDefault();
      submitQuickStore(plateInput, slotInput);
    });
  }

  const unslottedForm = document.getElementById('su-unslotted-store-form');
  if (unslottedForm) {
    unslottedForm.addEventListener('submit', (e) => {
      e.preventDefault();
      submitQuickStore(
        document.getElementById('su-unslotted-plate-input'),
        document.getElementById('su-unslotted-slot-input')
      );
    });
  }

  const openAddChild = () => {
    renderStorageUnitDrawer(detailDrawerEl, {
      mode: 'create',
      presetParent: u,
      presetSlot: slotInput ? slotInput.value.trim() : null,
      allUnits,
      currentUser,
      onSaved: reload
    });
  };
  ['su-btn-add-child', 'su-tab-add-child'].forEach(id => {
    const btn = document.getElementById(id);
    if (btn) btn.addEventListener('click', openAddChild);
  });

  // Action buttons
  document.getElementById('su-btn-print').addEventListener('click', () => {
    if (window.PrintService) PrintService.renderPreview('storage_unit', [{ short_id: u.short_id, name: u.name }]);
  });
  const printChildrenBtn = document.getElementById('su-btn-print-children');
  if (printChildrenBtn) {
    printChildrenBtn.addEventListener('click', () => {
      if (window.PrintService) {
        PrintService.renderPreview('storage_unit', detail.children.map(c => ({ short_id: c.short_id, name: c.name })));
      }
    });
  }
  const editBtn = document.getElementById('su-btn-edit');
  if (editBtn) {
    editBtn.addEventListener('click', () => {
      renderStorageUnitDrawer(detailDrawerEl, { mode: 'edit', unit: u, allUnits, currentUser, onSaved: reload });
    });
  }
  const delBtn = document.getElementById('su-btn-delete');
  if (delBtn) {
    delBtn.addEventListener('click', async () => {
      if (!confirm(`Delete storage unit ${u.short_id} (${u.name})?`)) return;
      try {
        await ApiUtils.request(`/api/v1/storage-units/${u.id}`, { method: 'DELETE' });
        UIUtils.showToast(`Deleted ${u.short_id}.`, 'success');
        history.pushState({}, '', parentNode ? `/storage/${encodeURIComponent(parentNode.short_id)}` : '/storage');
        handleRouting();
      } catch (err) {
        UIUtils.handleError(err, 'Could not delete storage unit.');
      }
    });
  }

  // Delegated listeners for DataTable rows so pagination/filtering preserves clicks
  $('#su-containers-table tbody')
    .on('click', '.pl-btn-print', function () {
      if (window.PrintService) {
        PrintService.renderPreview('plate', [{ short_id: this.dataset.short, name: this.dataset.name }]);
      }
    })
    .on('click', '.pl-btn-move', function () {
      const pid = parseInt(this.dataset.plateId, 10);
      const p = detail.placements.find(x => x.plate_id === pid);
      if (p) {
        const wasHighlighted = Boolean(highlightSlot && p.slot && p.slot.toUpperCase() === highlightSlot.toUpperCase());
        StorageUI.openMoveToStorageModal({
          plate: {
            id: p.plate_id,
            short_id: p.plate_short_id,
            name: p.plate_name,
            storage: { storage_unit_id: u.id, storage_unit_short_id: u.short_id, path: detail.path_string, slot: p.slot }
          },
          onSaved: (res) => {
            if (wasHighlighted) {
              if (res && res.unit) {
                const nextHref = StorageUI.buildStorageHref(res.unit.short_id, res.location ? res.location.slot : null, currentBackContext);
                history.replaceState({}, '', nextHref);
                loadStorageUnitDetailPage(mainElement, res.unit.short_id, currentUser);
                return;
              }
              history.replaceState({}, '', StorageUI.buildStorageHref(u.short_id, null, currentBackContext));
            }
            reload();
          }
        });
      }
    })
    .on('click', '.pl-btn-checkout', async function () {
      const pid = parseInt(this.dataset.plateId, 10);
      const p = detail.placements.find(x => x.plate_id === pid);
      const wasHighlighted = Boolean(highlightSlot && p && p.slot && p.slot.toUpperCase() === highlightSlot.toUpperCase());
      if (!confirm(`Check out ${this.dataset.short} from ${u.name}?`)) return;
      try {
        await ApiUtils.request(`/api/v1/plates/${pid}/storage`, { method: 'DELETE' });
        UIUtils.showToast(`Checked out ${this.dataset.short}.`, 'success');
        if (wasHighlighted) {
          history.replaceState({}, '', StorageUI.buildStorageHref(u.short_id, null, currentBackContext));
        }
        reload();
      } catch (err) {
        UIUtils.handleError(err, 'Failed to check out container.');
      }
    });

  switchTab(defaultTab);
}

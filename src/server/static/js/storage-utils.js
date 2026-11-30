/* src/server/static/js/storage-utils.js */

window.StorageUI = {
  UNIT_ICONS: {
    Lab: '🏛️',
    Freezer: '🧊',
    Shelf: '📚',
    Rack: '🗄️',
    Box: '📦'
  },

  UNIT_RANKS: {
    Lab: 0,
    Freezer: 1,
    Shelf: 2,
    Rack: 3,
    Box: 4
  },

  DEFAULT_TEMPLATES: [
    { name: '9x9 Cryobox (81-slot)', unit_type: 'Box', layout_kind: 'Grid', layout_rows: 9, layout_cols: 9 },
    { name: '10x10 Cryobox (100-slot)', unit_type: 'Box', layout_kind: 'Grid', layout_rows: 10, layout_cols: 10 },
    { name: '8x12 SBS Tube Rack (96-slot)', unit_type: 'Box', layout_kind: 'Grid', layout_rows: 8, layout_cols: 12 },
    { name: '12-Slot Plate Tower Rack', unit_type: 'Rack', layout_kind: 'Stack', layout_rows: 12 },
    { name: '4-Box Freezer Rack', unit_type: 'Rack', layout_kind: 'Stack', layout_rows: 4 },
    { name: 'Standard Freezer Shelf', unit_type: 'Shelf', layout_kind: 'Unslotted' }
  ],

  UNIT_GLYPHS: {
    Lab: `<svg class="artifact-glyph" viewBox="0 0 16 16" fill="none" stroke="currentColor" stroke-width="1.4" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M2 14h12M3.5 14V6l4.5-3.5L12.5 6v8"/><path d="M6.5 14v-3.5h3V14"/></svg>`,
    Freezer: `<svg class="artifact-glyph" viewBox="0 0 16 16" fill="none" stroke="currentColor" stroke-width="1.4" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><rect x="3" y="2" width="10" height="12" rx="1.5"/><path d="M3 6.5h10M10.5 4.25v.5M10.5 8.5v2"/></svg>`,
    Shelf: `<svg class="artifact-glyph" viewBox="0 0 16 16" fill="none" stroke="currentColor" stroke-width="1.4" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M2 5h12M2 10.5h12M3.5 5v5.5M12.5 5v5.5"/></svg>`,
    Rack: `<svg class="artifact-glyph" viewBox="0 0 16 16" fill="none" stroke="currentColor" stroke-width="1.4" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><rect x="2.5" y="2.5" width="11" height="11" rx="1.5"/><path d="M2.5 6h11M2.5 9.5h11"/></svg>`,
    Box: `<svg class="artifact-glyph" viewBox="0 0 16 16" fill="none" stroke="currentColor" stroke-width="1.4" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><rect x="2.5" y="2.5" width="11" height="11" rx="1.5"/><path d="M8 2.5v11M2.5 8h11"/></svg>`
  },

  unitIcon(unitType) {
    return this.UNIT_ICONS[unitType] || '📍';
  },

  unitGlyph(unitType) {
    return this.UNIT_GLYPHS[unitType] || this.UNIT_GLYPHS.Box;
  },

  formatCompactLayout(unit) {
    if (!unit || unit.layout_kind === 'Unslotted') return null;
    if (unit.layout_kind === 'Grid') {
      return `${unit.layout_rows || 0}×${unit.layout_cols || 0}`;
    }
    if (unit.layout_kind === 'Stack') {
      return `${unit.layout_rows || 0}-slot`;
    }
    return null;
  },

  formatCapacity(unit, plateCount) {
    if (!unit) return null;
    if (unit.layout_kind === 'Grid') {
      const cap = (unit.layout_rows || 0) * (unit.layout_cols || 0);
      return `${plateCount}/${cap}`;
    }
    if (unit.layout_kind === 'Stack') {
      const cap = unit.layout_rows || 0;
      return `${plateCount}/${cap}`;
    }
    return plateCount > 0 ? `${plateCount} stored` : null;
  },

  formatLayoutLabel(unit) {
    if (!unit || unit.layout_kind === 'Unslotted') return 'Unslotted';
    if (unit.layout_kind === 'Grid') {
      const r = unit.layout_rows || 0;
      const c = unit.layout_cols || 0;
      return `${r}×${c} Grid (${r * c} slots)`;
    }
    if (unit.layout_kind === 'Stack') {
      const r = unit.layout_rows || 0;
      return `${r}-Slot Stack`;
    }
    return unit.layout_kind;
  },

  formatContainerType(containerType, plateFormat) {
    const ct = containerType || 'Plate';
    return plateFormat ? `${plateFormat} ${ct}` : ct;
  },

  buildStorageHref(unitShortId, slot, backContext) {
    const params = new URLSearchParams();
    if (slot) params.set('highlight', slot);
    if (backContext && backContext.from) {
      params.set('from', backContext.from);
      if (backContext.contextId !== undefined && backContext.contextId !== null && backContext.contextId !== '') {
        params.set('context_id', String(backContext.contextId));
      }
      if (backContext.contextName) {
        params.set('context_name', String(backContext.contextName));
      }
    }
    const qs = params.toString();
    return `/storage/${encodeURIComponent(unitShortId)}${qs ? '?' + qs : ''}`;
  },

  formatShortPath(pathNodes, fallbackShortId, slot) {
    const base = Array.isArray(pathNodes) && pathNodes.length > 0
      ? pathNodes.map(n => n.short_id).join(' / ')
      : (fallbackShortId || '');
    return slot ? (base ? `${base} / ${slot}` : slot) : base;
  },

  formatStorageLinkHtml(summary, backContext) {
    if (!summary) {
      return '<span class="text-secondary" style="font-size: 0.88em;">Unstored</span>';
    }
    // Supports both plate.storage summary and sample/inventory entry objects
    const unitShortId = summary.storage_unit_short_id || (summary.unit && summary.unit.short_id) || '';
    const slot = summary.slot !== undefined ? summary.slot : (summary.location ? summary.location.slot : null);
    const fullBase = summary.path_string || (typeof summary.path === 'string' ? summary.path : '');
    const fullTooltip = slot ? `${fullBase} / ${slot}` : fullBase;
    const shortBase = summary.short_path
      || (Array.isArray(summary.path) ? this.formatShortPath(summary.path, unitShortId, null) : unitShortId);
    const displayText = slot ? `${shortBase} / ${slot}` : shortBase;
    const href = this.buildStorageHref(unitShortId, slot, backContext);
    return `<a href="${href}" class="storage-inline-link storage-short-path" title="${UIUtils.escapeHTML(fullTooltip)}">${UIUtils.escapeHTML(displayText)}</a>`;
  },

  formatStoredCheckHtml(summary, backContext) {
    if (!summary) return '';
    const href = this.buildStorageHref(summary.storage_unit_short_id, summary.slot, backContext);
    const tooltip = summary.slot ? `${summary.path} · ${summary.slot}` : summary.path;
    return `<a href="${href}" class="storage-check-link" title="${UIUtils.escapeHTML(tooltip)}" aria-label="Stored at ${UIUtils.escapeHTML(tooltip)}">✓</a>`;
  },

  async fetchTemplates() {
    try {
      const res = await fetch('/api/v1/settings/storage_unit_templates');
      if (res.ok) {
        const items = await res.json();
        if (Array.isArray(items) && items.length > 0) {
          return items.filter(t => t && typeof t.name === 'string' && t.name.trim());
        }
      }
    } catch (e) {
      console.warn('Falling back to default storage unit templates', e);
    }
    return this.DEFAULT_TEMPLATES.map(t => ({ ...t }));
  },

  async fetchUnits() {
    const res = await ApiUtils.request('/api/v1/storage-units');
    return (res && res.data) ? res.data : [];
  },

  gridCoord(rowIdx, colIdx) {
    return `${String.fromCharCode(65 + rowIdx)}${colIdx + 1}`;
  },

  getEmptySlotsForUnit(unitDetail) {
    const unit = unitDetail.unit;
    const occupied = new Set();
    (unitDetail.placements || []).forEach(p => {
      if (p.slot) occupied.add(p.slot.toUpperCase());
    });
    (unitDetail.children || []).forEach(c => {
      if (c.parent_slot) occupied.add(c.parent_slot.toUpperCase());
    });
    const empty = [];
    if (unit.layout_kind === 'Grid') {
      const rows = unit.layout_rows || 0;
      const cols = unit.layout_cols || 0;
      for (let r = 0; r < rows; r++) {
        for (let c = 0; c < cols; c++) {
          const coord = this.gridCoord(r, c);
          if (!occupied.has(coord)) empty.push(coord);
        }
      }
    } else if (unit.layout_kind === 'Stack') {
      const rows = unit.layout_rows || 0;
      for (let r = 1; r <= rows; r++) {
        const coord = String(r);
        if (!occupied.has(coord)) empty.push(coord);
      }
    }
    return empty;
  },

  /**
   * Renders a 2D Grid or 1D Vertical Stack graphic for a storage unit.
   * options: {
   *   compact?: boolean,
   *   highlightSlot?: string,
   *   selectedSlot?: string,
   *   allowClickOccupied?: boolean,
   *   onSelectEmptySlot?: (slot: string) => void,
   *   onClickOccupant?: (occupantInfo) => void
   * }
   */
  renderSlotGraphic(containerEl, unitDetail, options = {}) {
    if (!containerEl || !unitDetail || !unitDetail.unit) return;
    const unit = unitDetail.unit;
    const compact = !!options.compact;
    const highlightUpper = options.highlightSlot ? String(options.highlightSlot).trim().toUpperCase() : null;
    const selectedUpper = options.selectedSlot ? String(options.selectedSlot).trim().toUpperCase() : null;

    // Build slot -> occupant lookup (both plates and child storage units)
    const occupantBySlot = {};
    (unitDetail.children || []).forEach(child => {
      if (child.parent_slot) {
        occupantBySlot[child.parent_slot.toUpperCase()] = {
          kind: 'unit',
          slot: child.parent_slot,
          unit: child,
          short_id: child.short_id,
          label: child.name,
          redacted: false
        };
      }
    });
    (unitDetail.placements || []).forEach(p => {
      if (p.slot) {
        occupantBySlot[p.slot.toUpperCase()] = {
          kind: 'plate',
          slot: p.slot,
          placement: p,
          short_id: p.plate_short_id || 'Occupied',
          label: p.plate_name || 'Occupied',
          redacted: !!p.redacted
        };
      }
    });

    if (unit.layout_kind === 'Unslotted') {
      const totalItems = (unitDetail.children || []).length + (unitDetail.placements || []).length;
      containerEl.innerHTML = `
        <div class="storage-unslotted-card">
          <div>${this.unitIcon(unit.unit_type)} <strong>${UIUtils.escapeHTML(unit.name)}</strong> (${UIUtils.escapeHTML(unit.short_id)}) — Unslotted ${UIUtils.escapeHTML(unit.unit_type)}</div>
          <div class="text-secondary" style="font-size: 0.85em; margin-top: 4px;">
            Currently holds ${totalItems} item(s). ${highlightUpper ? `Target position: <code>${UIUtils.escapeHTML(options.highlightSlot)}</code>` : 'No fixed slot grid required.'}
          </div>
        </div>
      `;
      return;
    }

    if (unit.layout_kind === 'Stack') {
      const rows = unit.layout_rows || 0;
      let html = `<div class="storage-stack-graphic ${compact ? 'is-compact' : ''}">`;
      for (let i = 1; i <= rows; i++) {
        const slot = String(i);
        const occ = occupantBySlot[slot];
        const isHighlight = highlightUpper === slot;
        const isSelected = selectedUpper === slot;
        const classes = ['storage-stack-slot'];
        if (occ) classes.push(occ.redacted ? 'is-redacted' : (occ.kind === 'unit' ? 'is-child-unit' : 'is-occupied'));
        else classes.push('is-empty');
        if (isHighlight) classes.push('is-highlighted');
        if (isSelected) classes.push('is-selected');

        let contentHtml = `<span class="text-secondary">Empty</span>`;
        let title = `Slot ${slot}: Empty`;
        if (occ) {
          if (occ.redacted) {
            contentHtml = `<span>🔒 Occupied</span>`;
            title = `Slot ${slot}: Occupied (another project)`;
          } else if (occ.kind === 'unit') {
            contentHtml = `<span>${this.unitIcon(occ.unit.unit_type)} <strong>${UIUtils.escapeHTML(occ.short_id)}</strong> ${compact ? '' : '· ' + UIUtils.escapeHTML(occ.label)}</span>`;
            title = `Slot ${slot}: ${occ.unit.unit_type} ${occ.short_id} — ${occ.label}`;
          } else {
            const p = occ.placement;
            const icon = p.container_type === 'Cryovial' ? '🧪' : '🧫';
            contentHtml = `<span>${icon} <strong>${UIUtils.escapeHTML(occ.short_id)}</strong> ${compact ? '' : '· ' + UIUtils.escapeHTML(occ.label)}</span>`;
            title = `Slot ${slot}: ${p.container_type} ${occ.short_id} — ${occ.label}`;
          }
        }
        html += `
          <button type="button" class="${classes.join(' ')}" data-slot="${slot}" title="${UIUtils.escapeHTML(title)}">
            <span class="storage-stack-num">Slot ${slot}</span>
            <span class="storage-stack-body">${contentHtml}</span>
          </button>
        `;
      }
      html += `</div>`;
      containerEl.innerHTML = html;
    } else if (unit.layout_kind === 'Grid') {
      const rows = unit.layout_rows || 0;
      const cols = unit.layout_cols || 0;
      let html = `<div class="storage-grid-scroll"><div class="storage-grid-graphic ${compact ? 'is-compact' : ''}" style="grid-template-columns: ${compact ? '22px' : '28px'} repeat(${cols}, minmax(${compact ? '22px' : '44px'}, 1fr));">`;
      // Top-left corner + column headers
      html += `<div class="storage-grid-header"></div>`;
      for (let c = 1; c <= cols; c++) {
        html += `<div class="storage-grid-header">${c}</div>`;
      }
      for (let r = 0; r < rows; r++) {
        const rowChar = String.fromCharCode(65 + r);
        html += `<div class="storage-grid-header">${rowChar}</div>`;
        for (let c = 0; c < cols; c++) {
          const coord = this.gridCoord(r, c);
          const occ = occupantBySlot[coord];
          const isHighlight = highlightUpper === coord;
          const isSelected = selectedUpper === coord;
          const classes = ['storage-grid-cell'];
          if (occ) classes.push(occ.redacted ? 'is-redacted' : (occ.kind === 'unit' ? 'is-child-unit' : 'is-occupied'));
          else classes.push('is-empty');
          if (isHighlight) classes.push('is-highlighted');
          if (isSelected) classes.push('is-selected');

          let inner = `<span class="storage-cell-coord">${coord}</span>`;
          let title = `${coord}: Empty`;
          if (occ) {
            if (occ.redacted) {
              inner = compact ? `<span class="storage-cell-coord">🔒</span>` : `<span class="storage-cell-coord">${coord}</span><span class="storage-cell-sub">🔒</span>`;
              title = `${coord}: Occupied (another project)`;
            } else if (occ.kind === 'unit') {
              inner = compact
                ? `<span class="storage-cell-coord">${coord}</span>`
                : `<span class="storage-cell-coord">${coord}</span><span class="storage-cell-sub">${UIUtils.escapeHTML(occ.short_id)}</span>`;
              title = `${coord}: ${occ.unit.unit_type} ${occ.short_id} — ${occ.label}`;
            } else {
              const p = occ.placement;
              inner = compact
                ? `<span class="storage-cell-coord">${coord}</span>`
                : `<span class="storage-cell-coord">${coord}</span><span class="storage-cell-sub">${UIUtils.escapeHTML(occ.short_id)}</span>`;
              title = `${coord}: ${p.container_type} ${occ.short_id} — ${occ.label}`;
            }
          }
          html += `<button type="button" class="${classes.join(' ')}" data-slot="${coord}" title="${UIUtils.escapeHTML(title)}">${inner}</button>`;
        }
      }
      html += `</div></div>`;
      containerEl.innerHTML = html;
    }

    // Wire click events
    containerEl.querySelectorAll('[data-slot]').forEach(btn => {
      btn.addEventListener('click', () => {
        const slot = btn.dataset.slot;
        const occ = occupantBySlot[slot.toUpperCase()];
        if (occ) {
          if (options.onClickOccupant && !occ.redacted) {
            options.onClickOccupant(occ);
          } else if (occ.redacted) {
            UIUtils.showToast(`Slot ${slot} is occupied by another project.`, 'warning');
          }
        } else if (options.onSelectEmptySlot) {
          options.onSelectEmptySlot(slot);
        }
      });
    });
  },

  /**
   * Renders the highlighted storage slot graphic and full location path inside
   * an inline tray element (avoiding pop-up modals).
   */
  async renderInlineMapTray(trayEl, { unitShortId, highlightSlot, backContext, onClose }) {
    if (!trayEl || !unitShortId) return;
    trayEl.innerHTML = `<div class="storage-map-stage"><div class="text-secondary">Loading storage map...</div></div>`;
    try {
      const detail = await ApiUtils.request(`/api/v1/storage-units/${encodeURIComponent(unitShortId)}`);
      const shortText = this.formatShortPath(detail.path, detail.unit.short_id, highlightSlot);
      const fullText = highlightSlot ? `${detail.path_string} / ${highlightSlot}` : detail.path_string;
      const href = this.buildStorageHref(unitShortId, highlightSlot, backContext);
      trayEl.innerHTML = `
        <div class="storage-map-stage" style="width: 100%; box-sizing: border-box;">
          <div style="display: flex; justify-content: space-between; align-items: center; flex-wrap: wrap; gap: 8px; margin-bottom: 0.65rem;">
            <div>
              <span class="storage-short-path" style="font-weight: 600;">${UIUtils.escapeHTML(shortText)}</span>
              <span class="text-secondary" style="font-size: 0.85em; margin-left: 8px;">${UIUtils.escapeHTML(fullText)}</span>
            </div>
            <div style="display: flex; align-items: center; gap: 6px;">
              <a href="${href}" class="artifact-ghost-btn">Open in Storage Explorer ↗</a>
              ${onClose ? '<button type="button" class="artifact-ghost-btn btn-close-inline-map">Close ✕</button>' : ''}
            </div>
          </div>
          <div class="storage-inline-map-body"></div>
        </div>
      `;
      const closeBtn = trayEl.querySelector('.btn-close-inline-map');
      if (closeBtn && onClose) closeBtn.onclick = onClose;
      this.renderSlotGraphic(trayEl.querySelector('.storage-inline-map-body'), detail, {
        highlightSlot,
        onClickOccupant: (occ) => {
          if (occ.kind === 'plate' && occ.placement && occ.placement.plate_id) {
            window.location.href = `/plates/${occ.placement.plate_id}`;
          } else if (occ.kind === 'unit') {
            window.location.href = `/storage/${encodeURIComponent(occ.short_id)}`;
          }
        }
      });
    } catch (e) {
      trayEl.innerHTML = `<div class="storage-map-stage"><span style="color:#dc3545;">Failed to load storage map: ${UIUtils.escapeHTML(e.message || 'Unknown error')}</span></div>`;
    }
  },

  /**
   * Opens the Store / Move modal for a single plate/cryovial OR a batch of plates.
   */
  async openMoveToStorageModal({ plate, plates, onSaved }) {
    const targets = plates && plates.length > 0 ? plates : (plate ? [plate] : []);
    if (targets.length === 0) return;
    const isBulk = targets.length > 1;
    const single = targets[0];

    const modal = document.createElement('div');
    modal.className = 'modal';
    modal.style.display = 'block';
    modal.innerHTML = `
      <div class="modal-content" style="max-width: 780px;">
        <span class="close-button">&times;</span>
        <h3>${isBulk ? `Store / Move ${targets.length} Plates` : `Store / Move ${UIUtils.escapeHTML(single.short_id || single.name)}`}</h3>
        <p class="text-secondary" style="margin-top: 0; font-size: 0.9em;">
          Scan a storage unit barcode (e.g. <code>LOC-0004</code>) or choose a Freezer, Shelf, Rack, or Box below.
          ${isBulk ? 'Selected plates will be placed into sequential open slots starting from your chosen slot (or the first open slot).' : ''}
        </p>

        <div class="form-container" style="margin-top: 0.75rem;">
          <div style="display: flex; gap: 10px; flex-wrap: wrap; align-items: flex-end;">
            <div class="input-group" style="flex: 1; min-width: 210px; margin-bottom: 0;">
              <label for="move-scan-unit">Scan Storage Barcode</label>
              <div style="display: flex; gap: 6px;">
                <input type="text" id="move-scan-unit" placeholder="Scan LOC-0004..." autocomplete="off" style="flex: 1;">
                <button type="button" id="move-scan-btn" class="button secondary-button">Load</button>
              </div>
            </div>
            <div class="input-group" style="flex: 2; min-width: 260px; margin-bottom: 0;">
              <label for="move-unit-select">Destination Storage Unit</label>
              <div class="select-wrapper">
                <select id="move-unit-select" style="width: 100%;"><option value="">Loading storage units...</option></select>
              </div>
            </div>
          </div>

          <div id="move-unit-graphic-wrap" style="margin-top: 1rem; display: none;">
            <div id="move-unit-path-banner" style="font-size: 0.9em; font-weight: 600; margin-bottom: 0.5rem;"></div>
            <div id="move-unit-graphic"></div>
          </div>

          <div style="display: flex; gap: 12px; margin-top: 1rem; flex-wrap: wrap;">
            <div class="input-group" style="flex: 1; min-width: 160px; margin-bottom: 0;">
              <label for="move-slot-input">${isBulk ? 'Starting Slot (optional)' : 'Slot / Position'}</label>
              <input type="text" id="move-slot-input" placeholder="Click a slot above or type e.g. B4 or 3" value="${!isBulk && single.storage && single.storage.slot ? UIUtils.escapeHTML(single.storage.slot) : ''}">
            </div>
            <div class="input-group" style="flex: 2; min-width: 220px; margin-bottom: 0;">
              <label for="move-notes-input">Notes (optional)</label>
              <input type="text" id="move-notes-input" placeholder="e.g. Master stock shelf">
            </div>
          </div>

          <div style="display: flex; justify-content: space-between; align-items: center; margin-top: 1.25rem; gap: 10px;">
            <div>
              ${!isBulk && single.storage ? '<button type="button" id="move-remove-btn" class="secondary-button" style="color:#dc3545; border-color:rgba(220,53,69,0.45);">Check Out / Remove</button>' : ''}
            </div>
            <div style="display: flex; gap: 8px;">
              <button type="button" class="secondary-button move-cancel-btn">Cancel</button>
              <button type="button" id="move-save-btn" class="button">${isBulk ? `Store ${targets.length} Plates` : 'Save Location'}</button>
            </div>
          </div>
        </div>
      </div>
    `;
    document.body.appendChild(modal);

    const close = () => modal.remove();
    modal.querySelector('.close-button').onclick = close;
    modal.querySelector('.move-cancel-btn').onclick = close;
    modal.addEventListener('click', e => { if (e.target === modal) close(); });

    const scanInput = modal.querySelector('#move-scan-unit');
    const scanBtn = modal.querySelector('#move-scan-btn');
    const unitSelect = modal.querySelector('#move-unit-select');
    const slotInput = modal.querySelector('#move-slot-input');
    const notesInput = modal.querySelector('#move-notes-input');
    const graphicWrap = modal.querySelector('#move-unit-graphic-wrap');
    const pathBanner = modal.querySelector('#move-unit-path-banner');
    const graphicEl = modal.querySelector('#move-unit-graphic');
    const saveBtn = modal.querySelector('#move-save-btn');
    const removeBtn = modal.querySelector('#move-remove-btn');

    let allUnits = [];
    let currentDetail = null;

    const loadUnitDetail = async (identifier) => {
      if (!identifier) {
        currentDetail = null;
        graphicWrap.style.display = 'none';
        return;
      }
      try {
        const detail = await ApiUtils.request(`/api/v1/storage-units/${encodeURIComponent(identifier)}`);
        if (detail.unit.unit_type === 'Lab') {
          UIUtils.showToast('Containers cannot be stored directly inside a Lab folder. Pick a Freezer, Shelf, Rack, or Box.', 'warning');
          return;
        }
        currentDetail = detail;
        unitSelect.value = String(detail.unit.id);
        graphicWrap.style.display = 'block';
        pathBanner.innerHTML = `<span class="storage-short-path">${UIUtils.escapeHTML(this.formatShortPath(detail.path, detail.unit.short_id, null))}</span> <span class="text-secondary" style="font-weight: normal; margin-left: 6px;">${UIUtils.escapeHTML(detail.unit.name)} · ${UIUtils.escapeHTML(this.formatLayoutLabel(detail.unit))}</span>`;
        const renderPicker = () => {
          this.renderSlotGraphic(graphicEl, detail, {
            selectedSlot: slotInput.value.trim(),
            onSelectEmptySlot: (slot) => {
              slotInput.value = slot;
              renderPicker();
            }
          });
        };
        renderPicker();
      } catch (e) {
        UIUtils.handleError(e, 'Could not load storage unit.');
      }
    };

    try {
      allUnits = (await this.fetchUnits()).filter(entry => entry.unit.unit_type !== 'Lab');
      if (allUnits.length === 0) {
        unitSelect.innerHTML = '<option value="">No storage units defined yet — create one in /storage</option>';
      } else {
        unitSelect.innerHTML = '<option value="">-- Select Storage Unit --</option>' +
          allUnits.map(entry => {
            const shortPath = this.formatShortPath(entry.path, entry.unit.short_id, null);
            const dim = this.formatCompactLayout(entry.unit);
            return `<option value="${entry.unit.id}">${UIUtils.escapeHTML(shortPath)} — ${UIUtils.escapeHTML(entry.unit.name)}${dim ? ' (' + UIUtils.escapeHTML(dim) + ')' : ''}</option>`;
          }).join('');
      }
      if (!isBulk && single.storage && single.storage.storage_unit_id) {
        await loadUnitDetail(single.storage.storage_unit_id);
      }
    } catch (e) {
      UIUtils.handleError(e, 'Failed to load storage units.');
    }

    unitSelect.addEventListener('change', () => loadUnitDetail(unitSelect.value));
    scanBtn.addEventListener('click', () => {
      const code = scanInput.value.trim();
      if (code) loadUnitDetail(code);
    });
    scanInput.addEventListener('keydown', (e) => {
      if (e.key === 'Enter') {
        e.preventDefault();
        const code = scanInput.value.trim();
        if (code) loadUnitDetail(code);
      }
    });
    slotInput.addEventListener('input', () => {
      if (currentDetail) {
        this.renderSlotGraphic(graphicEl, currentDetail, {
          selectedSlot: slotInput.value.trim(),
          onSelectEmptySlot: (slot) => {
            slotInput.value = slot;
            slotInput.dispatchEvent(new Event('input'));
          }
        });
      }
    });

    if (removeBtn) {
      removeBtn.addEventListener('click', async () => {
        if (!confirm(`Check out ${single.short_id || single.name} from physical storage?`)) return;
        try {
          removeBtn.disabled = true;
          await ApiUtils.request(`/api/v1/plates/${single.id}/storage`, { method: 'DELETE' });
          UIUtils.showToast('Container removed from storage.', 'success');
          close();
          if (onSaved) onSaved(null);
        } catch (e) {
          UIUtils.handleError(e, 'Failed to remove from storage.');
          removeBtn.disabled = false;
        }
      });
    }

    saveBtn.addEventListener('click', async () => {
      if (!currentDetail) {
        UIUtils.showToast('Please select or scan a destination storage unit.', 'warning');
        return;
      }
      const unit = currentDetail.unit;
      const notes = notesInput.value.trim() || null;

      try {
        saveBtn.disabled = true;
        saveBtn.textContent = 'Saving...';

        if (!isBulk) {
          const slot = slotInput.value.trim() || null;
          if (unit.layout_kind !== 'Unslotted' && !slot) {
            UIUtils.showToast('Please click or enter a slot for this arrayed storage unit.', 'warning');
            saveBtn.disabled = false;
            saveBtn.textContent = 'Save Location';
            return;
          }
          const payload = { storage_unit_id: unit.id, slot, notes };
          const res = await ApiUtils.request(`/api/v1/plates/${single.id}/storage`, {
            method: 'PUT',
            headers: { 'Content-Type': 'application/json' },
            body: JSON.stringify(payload)
          });
          UIUtils.showToast(`Stored in ${res.path_string}${res.location.slot ? ' · ' + res.location.slot : ''}`, 'success');
          close();
          if (onSaved) onSaved(res);
        } else {
          // Sequential placement for bulk selection
          let slotsToUse = [];
          if (unit.layout_kind !== 'Unslotted') {
            const emptySlots = this.getEmptySlotsForUnit(currentDetail);
            const startRaw = slotInput.value.trim().toUpperCase();
            let startIdx = 0;
            if (startRaw) {
              const found = emptySlots.indexOf(startRaw);
              if (found === -1) {
                UIUtils.showToast(`Starting slot "${startRaw}" is not an open slot in ${unit.name}.`, 'warning');
                saveBtn.disabled = false;
                saveBtn.textContent = `Store ${targets.length} Plates`;
                return;
              }
              startIdx = found;
            }
            slotsToUse = emptySlots.slice(startIdx, startIdx + targets.length);
            if (slotsToUse.length < targets.length) {
              UIUtils.showToast(`Not enough open slots in ${unit.name} (need ${targets.length}, found ${slotsToUse.length}).`, 'warning');
              saveBtn.disabled = false;
              saveBtn.textContent = `Store ${targets.length} Plates`;
              return;
            }
          }
          let stored = 0;
          for (let i = 0; i < targets.length; i++) {
            const p = targets[i];
            const slot = unit.layout_kind === 'Unslotted' ? (slotInput.value.trim() || null) : slotsToUse[i];
            await ApiUtils.request(`/api/v1/plates/${p.id}/storage`, {
              method: 'PUT',
              headers: { 'Content-Type': 'application/json' },
              body: JSON.stringify({ storage_unit_id: unit.id, slot, notes })
            });
            stored++;
          }
          UIUtils.showToast(`Stored ${stored} plate(s) in ${currentDetail.path_string}.`, 'success');
          close();
          if (onSaved) onSaved({ count: stored });
        }
      } catch (e) {
        UIUtils.handleError(e, 'Failed to store container.');
        saveBtn.disabled = false;
        saveBtn.textContent = isBulk ? `Store ${targets.length} Plates` : 'Save Location';
      }
    });
  },

  /**
   * Atomic 1-step "Freeze / Create Cryovial & Store" modal.
   * Works either from Sample Details (preset sample) OR from an empty Box slot (presetUnit + presetSlot).
   */
  async openCreateCryovialModal({ sample, presetUnitDetail, presetSlot, onCreated }) {
    const modal = document.createElement('div');
    modal.className = 'modal';
    modal.style.display = 'block';
    modal.innerHTML = `
      <div class="modal-content" style="max-width: 780px;">
        <span class="close-button">&times;</span>
        <h3><span class="emoji">🧪</span> Freeze / Store New Cryovial</h3>
        <p class="text-secondary" style="margin-top: 0; font-size: 0.9em;">
          Creates a 1-well Cryovial, links the sample to A1, and places it in your selected box slot in one step.
        </p>

        <div class="form-container" style="margin-top: 0.75rem;">
          ${sample
            ? `<div class="input-group"><label>Sample</label><input type="text" value="${UIUtils.escapeHTML(sample.short_id)} (${UIUtils.escapeHTML(sample.sample_type)})" disabled></div>`
            : `<div class="input-group"><label for="cryo-sample-ident">Sample Short ID / ID <span style="color:red">*</span></label><input type="text" id="cryo-sample-ident" placeholder="Scan or enter Sample Short ID (e.g. UCR-003-0001)"></div>`
          }

          <div class="input-group">
            <label for="cryo-name-input">Cryovial Label Name</label>
            <input type="text" id="cryo-name-input" placeholder="e.g. Rhodotorula Master Stock #1" value="${sample ? UIUtils.escapeHTML(sample.short_id + ' Cryovial') : ''}">
          </div>

          <div style="display: flex; gap: 10px; flex-wrap: wrap; align-items: flex-end;">
            <div class="input-group" style="flex: 1; min-width: 200px; margin-bottom: 0;">
              <label for="cryo-scan-unit">Scan Box / Rack Barcode</label>
              <div style="display: flex; gap: 6px;">
                <input type="text" id="cryo-scan-unit" placeholder="LOC-0004..." autocomplete="off" style="flex: 1;">
                <button type="button" id="cryo-scan-btn" class="button secondary-button">Load</button>
              </div>
            </div>
            <div class="input-group" style="flex: 2; min-width: 240px; margin-bottom: 0;">
              <label for="cryo-unit-select">Destination Storage Unit</label>
              <div class="select-wrapper">
                <select id="cryo-unit-select" style="width: 100%;"><option value="">Loading storage units...</option></select>
              </div>
            </div>
          </div>

          <div id="cryo-graphic-wrap" style="margin-top: 1rem; display: none;">
            <div id="cryo-path-banner" style="font-size: 0.9em; font-weight: 600; margin-bottom: 0.5rem;"></div>
            <div id="cryo-graphic"></div>
          </div>

          <div style="display: flex; gap: 12px; margin-top: 1rem; flex-wrap: wrap;">
            <div class="input-group" style="flex: 1; min-width: 160px; margin-bottom: 0;">
              <label for="cryo-slot-input">Slot</label>
              <input type="text" id="cryo-slot-input" placeholder="Click slot above or type e.g. B4" value="${presetSlot ? UIUtils.escapeHTML(presetSlot) : ''}">
            </div>
            <div class="input-group" style="flex: 2; min-width: 200px; margin-bottom: 0;">
              <label for="cryo-notes-input">Notes (optional)</label>
              <input type="text" id="cryo-notes-input" placeholder="e.g. 25% glycerol stock">
            </div>
          </div>

          <label style="display: flex; align-items: center; gap: 8px; margin-top: 1rem; cursor: pointer;">
            <input type="checkbox" id="cryo-print-after" checked>
            <span>Open cryo label print dialog immediately after storing</span>
          </label>

          <div style="display: flex; justify-content: flex-end; gap: 8px; margin-top: 1.25rem;">
            <button type="button" class="secondary-button cryo-cancel-btn">Cancel</button>
            <button type="button" id="cryo-save-btn" class="button">Create &amp; Store Cryovial</button>
          </div>
        </div>
      </div>
    `;
    document.body.appendChild(modal);

    const close = () => modal.remove();
    modal.querySelector('.close-button').onclick = close;
    modal.querySelector('.cryo-cancel-btn').onclick = close;
    modal.addEventListener('click', e => { if (e.target === modal) close(); });

    const sampleInput = modal.querySelector('#cryo-sample-ident');
    const nameInput = modal.querySelector('#cryo-name-input');
    const scanInput = modal.querySelector('#cryo-scan-unit');
    const scanBtn = modal.querySelector('#cryo-scan-btn');
    const unitSelect = modal.querySelector('#cryo-unit-select');
    const slotInput = modal.querySelector('#cryo-slot-input');
    const notesInput = modal.querySelector('#cryo-notes-input');
    const printCheck = modal.querySelector('#cryo-print-after');
    const graphicWrap = modal.querySelector('#cryo-graphic-wrap');
    const pathBanner = modal.querySelector('#cryo-path-banner');
    const graphicEl = modal.querySelector('#cryo-graphic');
    const saveBtn = modal.querySelector('#cryo-save-btn');

    let currentDetail = null;

    const showDetail = (detail) => {
      if (detail.unit.unit_type === 'Lab') {
        UIUtils.showToast('Choose a Freezer, Shelf, Rack, or Box (not a Lab folder).', 'warning');
        return;
      }
      currentDetail = detail;
      unitSelect.value = String(detail.unit.id);
      graphicWrap.style.display = 'block';
      pathBanner.innerHTML = `<span class="storage-short-path">${UIUtils.escapeHTML(this.formatShortPath(detail.path, detail.unit.short_id, null))}</span> <span class="text-secondary" style="font-weight: normal; margin-left: 6px;">${UIUtils.escapeHTML(detail.unit.name)}</span>`;
      const draw = () => {
        this.renderSlotGraphic(graphicEl, detail, {
          selectedSlot: slotInput.value.trim(),
          onSelectEmptySlot: (s) => {
            slotInput.value = s;
            draw();
          }
        });
      };
      draw();
    };

    const loadUnitDetail = async (identifier) => {
      if (!identifier) {
        currentDetail = null;
        graphicWrap.style.display = 'none';
        return;
      }
      try {
        const detail = await ApiUtils.request(`/api/v1/storage-units/${encodeURIComponent(identifier)}`);
        showDetail(detail);
      } catch (e) {
        UIUtils.handleError(e, 'Could not load storage unit.');
      }
    };

    try {
      const units = (await this.fetchUnits()).filter(e => e.unit.unit_type !== 'Lab');
      unitSelect.innerHTML = '<option value="">-- Select Storage Unit (optional) --</option>' +
        units.map(e => {
          const shortPath = this.formatShortPath(e.path, e.unit.short_id, null);
          return `<option value="${e.unit.id}">${UIUtils.escapeHTML(shortPath)} — ${UIUtils.escapeHTML(e.unit.name)}</option>`;
        }).join('');
      if (presetUnitDetail) {
        showDetail(presetUnitDetail);
      }
    } catch (e) {
      UIUtils.handleError(e, 'Failed to load storage units.');
    }

    unitSelect.addEventListener('change', () => loadUnitDetail(unitSelect.value));
    scanBtn.addEventListener('click', () => { if (scanInput.value.trim()) loadUnitDetail(scanInput.value.trim()); });
    scanInput.addEventListener('keydown', (e) => {
      if (e.key === 'Enter') {
        e.preventDefault();
        if (scanInput.value.trim()) loadUnitDetail(scanInput.value.trim());
      }
    });

    saveBtn.addEventListener('click', async () => {
      const targetSampleIdent = sample ? String(sample.id) : (sampleInput ? sampleInput.value.trim() : '');
      if (!targetSampleIdent) {
        UIUtils.showToast('Please enter a sample Short ID.', 'warning');
        return;
      }
      if (currentDetail && currentDetail.unit.layout_kind !== 'Unslotted' && !slotInput.value.trim()) {
        UIUtils.showToast('Please click or enter a slot for this arrayed storage unit.', 'warning');
        return;
      }
      try {
        saveBtn.disabled = true;
        saveBtn.textContent = 'Creating...';
        const payload = {
          name: nameInput.value.trim() || null,
          storage_unit_id: currentDetail ? currentDetail.unit.id : null,
          slot: slotInput.value.trim() || null,
          notes: notesInput.value.trim() || null
        };
        const res = await ApiUtils.request(`/api/v1/samples/${encodeURIComponent(targetSampleIdent)}/cryovials`, {
          method: 'POST',
          headers: { 'Content-Type': 'application/json' },
          body: JSON.stringify(payload)
        });
        UIUtils.showToast(`Created Cryovial ${res.plate.short_id}!`, 'success');
        close();
        if (printCheck && printCheck.checked && window.PrintService) {
          PrintService.renderPreview('plate', [{ short_id: res.plate.short_id, name: res.plate.name }]);
        }
        if (onCreated) onCreated(res);
      } catch (e) {
        UIUtils.handleError(e, 'Failed to create cryovial.');
        saveBtn.disabled = false;
        saveBtn.textContent = 'Create & Store Cryovial';
      }
    });
  }
};

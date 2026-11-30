/* src/server/static/js/well-viewer.js */

async function loadWellViewerPage(mainElement, plateId) {
  const backLinkHtml = generateBackArrow('/plates');

  // --- 1. STATE ---
  const state = {
    plateId: plateId,
    plate: null,
    wells: [],
    samples: [],
    resultDefinitions: [],
    plateResults: [],
    currentResultUid: null,
    isPatchMode: false,
    selectedWellCoordinate: null,
    plateResultsTable: null,
    overlaysLoaded: false,
    overlaysData: null,
    currentOverlayIndex: 0
  };

  // --- 2. HTML SKELETON ---
  mainElement.innerHTML = `
    <div class="page-header">
      <div>
        ${backLinkHtml}
        <h2 id="plate-title">Well Viewer</h2>
      </div>
      <div class="header-actions">
        <a href="/plates/${plateId}/plan" class="button" style="text-decoration: none;">Launch Planner</a>
      </div>
    </div>

    <div id="collapsible-bar" class="collapsible-bar">
      <span class="collapsible-chevron">▸</span> <span>Show actions</span>
    </div>
    <div id="collapsible-actions" class="collapsible-content">
      <button onclick="UploadService.openWizard('plate-layout', '${plateId}')" class="button secondary-button" style="display: inline-flex; align-items: center; justify-content: center; gap: 8px;">
          <span style="font-size: 1.1em;">📄</span> Upload Layout
      </button>
      <button id="store-move-plate-button" class="button secondary-button"><span class="emoji">🧊</span> Store / Move</button>
      <button id="add-result-button" class="button">Add Plate Data</button>
      <button id="export-csv-button" class="secondary-button">Export CSV</button>
      <button id="archive-plate-button" class="secondary-button">Archive Plate</button>
      <button id="delete-plate-button" class="secondary-button" style="color: #dc3545; border-color: rgba(220, 53, 69, 0.45);">Delete Plate</button>
    </div>

    <div id="storage-collapsible-bar" class="collapsible-bar">
      <span id="storage-collapsible-chevron" class="collapsible-chevron">▸</span>
      <span id="storage-collapsible-label">Show storage</span>
    </div>
    <div id="storage-collapsible-content" class="collapsible-content" style="flex-direction: column; align-items: stretch; gap: 10px;">
      <div style="display: flex; align-items: center; justify-content: space-between; flex-wrap: wrap; gap: 10px;">
        <div id="plate-storage-info" class="text-secondary">Loading physical storage status...</div>
        <div id="plate-storage-actions" style="display: flex; gap: 8px; flex-wrap: wrap;"></div>
      </div>
      <div id="plate-storage-map-tray" style="display: none; width: 100%;"></div>
    </div>

    <div class="tab-bar" style="margin-top: 1rem; margin-bottom: 1rem;">
        <button id="tab-btn-layout" class="tab-btn active">Plate Layout</button>
        <button id="tab-btn-dashboard" class="tab-btn">Data Matrix</button>
        <button id="tab-btn-results" class="tab-btn">Plate Level Data</button>
        <button id="tab-btn-overlays" class="tab-btn" style="display: none;">Plate Media</button>
    </div>

    <div id="view-layout" class="tab-content" style="display: block;">
      <div class="plate-stage">
        <div class="plate-frame">
          <div id="well-grid">Loading...</div>
        </div>
      </div>
    </div>

    <div id="view-dashboard" class="tab-content" style="display: none;">
      <div class="table-header">
          <h3>Plate Data Matrix</h3>
      </div>
      <table id="dashboard-table" class="display nowrap" style="width:100%">
      </table>
    </div>

    <div id="view-results" class="tab-content" style="display: none;">
      <div class="plate-results">
        <div style="display:flex; align-items:center; gap:15px; margin-bottom: 1rem;">
          <h3>Plate Level Data</h3>
          <button id="export-results-button" class="secondary-button" style="padding: 0.25rem 0.5rem; font-size: 0.85rem;">Export CSV</button>
        </div>
        <table id="plate-results-table" class="display" style="width:100%;">
            <thead><tr><th>Name</th><th>Value</th><th>Updated At</th></tr></thead>
            <tbody></tbody>
        </table>
      </div>
    </div>

    <div id="view-overlays" class="tab-content" style="display: none;">
      <div id="plate-overlays-container">
        <div class="placeholder">Loading plate media...</div>
      </div>
    </div>
    
    <div id="well-modal" class="modal" style="display:none;">
      <div class="modal-content">
        <span class="close-button">&times;</span>
        <h3 id="modal-well-coordinate"></h3>
        <div id="modal-sample-info"></div>
        <div class="input-group">
          <div class="select-wrapper">
            <select id="modal-sample-select"></select>
          </div>
          <button id="modal-assign-button" class="button">Assign</button>
        </div>
        <button id="modal-unassign-button" class="button" style="display:none; background-color: #dc3545; border-color: #dc3545;">Unassign</button>
      </div>
    </div>

    <div id="add-result-modal" class="modal" style="display:none;">
      <div class="modal-content">
        <span class="close-button">&times;</span>
        <h3 id="resultModalTitle">Add Data to Plate</h3>
        <div class="form-container">
            <div class="input-group">
                <label for="result-definition-select">Data Definition</label>
                <div class="select-wrapper">
                    <select id="result-definition-select"><option value="">Loading...</option></select>
                </div>
            </div>
            
            <div id="scalarInputGroup" class="input-group">
                <label for="result-value-input">Value</label>
                <input type="text" id="result-value-input" />
            </div>
            
            <div id="timeSeriesInputGroup" class="input-group" style="display:none;">
                <label>Value to Append:</label>
                <input type="text" id="tsValueInput" placeholder="Measurement">
                <small class="text-secondary" style="margin-top:5px; display:block;">Step number (Time) will be auto-assigned</small>
            </div>
            
            <button id="save-result-btn" class="button">Save Data</button>
        </div>
      </div>
    </div>

    <div id="export-modal" class="modal" style="display:none;">
      <div class="modal-content">
        <span class="close-button">&times;</span>
        <h3>Export Plate Layout</h3>
        <p>Select the format for the CSV export:</p>
        <div class="input-group">
            <div class="select-wrapper">
              <select id="export-format-select-modal">
                <option value="alphanumeric">Alphanumeric</option>
                <option value="numeric">Numeric</option>
                <option value="matrix">Matrix</option>
              </select>
            </div>
        </div>
        <button id="confirm-export-button" class="button">Download</button>
      </div>
    </div>
  `;

  // --- 3. DOM ELEMENTS ---
  const dom = {
    wellGrid: document.getElementById('well-grid'),
    plateTitle: document.getElementById('plate-title'),
    exportCsvButton: document.getElementById('export-csv-button'),
    exportResultsButton: document.getElementById('export-results-button'),
    addResultButton: document.getElementById('add-result-button'),
    storeMovePlateButton: document.getElementById('store-move-plate-button'),
    plateStorageInfo: document.getElementById('plate-storage-info'),
    plateStorageActions: document.getElementById('plate-storage-actions'),
    plateStorageMapTray: document.getElementById('plate-storage-map-tray'),
    archivePlateButton: document.getElementById('archive-plate-button'),
    deletePlateButton: document.getElementById('delete-plate-button'),
    
    // Tabs
    btnLayout: document.getElementById('tab-btn-layout'),
    btnDashboard: document.getElementById('tab-btn-dashboard'),
    btnResults: document.getElementById('tab-btn-results'),
    btnOverlays: document.getElementById('tab-btn-overlays'),
    overlaysContainer: document.getElementById('plate-overlays-container'),
    
    exportModal: document.getElementById('export-modal'),
    exportFormatSelectModal: document.getElementById('export-format-select-modal'),
    confirmExportButton: document.getElementById('confirm-export-button'),
    
    wellModal: document.getElementById('well-modal'),
    modalWellCoordinate: document.getElementById('modal-well-coordinate'),
    modalSampleInfo: document.getElementById('modal-sample-info'),
    modalSampleSelect: document.getElementById('modal-sample-select'),
    modalAssignButton: document.getElementById('modal-assign-button'),
    modalUnassignButton: document.getElementById('modal-unassign-button'),
    
    addResultModal: document.getElementById('add-result-modal'),
    resultModalTitle: document.getElementById('resultModalTitle'),
    resultDefinitionSelect: document.getElementById('result-definition-select'),
    resultValueInput: document.getElementById('result-value-input'),
    scalarInputGroup: document.getElementById('scalarInputGroup'),
    timeSeriesInputGroup: document.getElementById('timeSeriesInputGroup'),
    tsValueInput: document.getElementById('tsValueInput'),
    saveResultButton: document.getElementById('save-result-btn'),
    
    plateResultsTableJq: $('#plate-results-table'),

    // Collapsible
    collapsibleBar: document.getElementById('collapsible-bar'),
    collapsibleContent: document.getElementById('collapsible-actions'),
    collapsibleChevron: document.querySelector('#collapsible-bar .collapsible-chevron'),
    storageCollapsibleBar: document.getElementById('storage-collapsible-bar'),
    storageCollapsibleContent: document.getElementById('storage-collapsible-content'),
    storageCollapsibleChevron: document.getElementById('storage-collapsible-chevron'),
    storageCollapsibleLabel: document.getElementById('storage-collapsible-label')
  };

  // Bind close buttons
  mainElement.querySelectorAll('.close-button').forEach(btn => {
    btn.addEventListener('click', (e) => {
        e.target.closest('.modal').style.display = 'none';
    });
  });

  // --- 4. CORE FUNCTIONS ---
  
  async function init() {
    try {
        await fetchData();
        renderHeader();
        renderStorageBanner();
        renderWells();
        renderResultDefinitionsDropdown();
        renderPlateResults();
        setupEventListeners();
        
        switchTab('layout');
        renderDashboard();
        fetchPlateOverlays();
    } catch (error) {
        UIUtils.handleError(error, "Failed to load plate data.");
    }
  }

  async function fetchData() {
    const [plateRes, resultDefsRes, resultsRes] = await Promise.all([
      ApiUtils.request(`/api/v1/plates/${state.plateId}`),
      ApiUtils.request('/api/v1/result-definitions'),
      ApiUtils.request(`/api/v1/plates/${state.plateId}/results`)
    ]);

    state.plate = plateRes.plate;
    state.wells = plateRes.wells;
    state.resultDefinitions = resultDefsRes.data;
    state.plateResults = resultsRes.data;

    // Fetch samples after plate is loaded
    const samplesRes = await ApiUtils.request(`/api/v1/projects/${state.plate.project_id}/samples`);
    state.samples = samplesRes.data;
  }

  function renderHeader() {
    const statusSuffix = state.plate.status === 'Archived' ? ' (Archived)' : '';
    const ctIcon = state.plate.container_type === 'Cryovial' ? '🧪 ' : '🧫 ';
    dom.plateTitle.textContent = `${ctIcon}[${state.plate.short_id || state.plate.id}] ${state.plate.name}${statusSuffix}`;
    if (dom.archivePlateButton) {
      dom.archivePlateButton.textContent = state.plate.status === 'Archived' ? 'Restore Plate' : 'Archive Plate';
    }
  }

  function updateStorageToggleLabel() {
    if (!dom.storageCollapsibleLabel || !dom.storageCollapsibleContent) return;
    const isOpen = dom.storageCollapsibleContent.classList.contains('open');
    const st = state.plate && state.plate.storage;
    if (isOpen) {
      dom.storageCollapsibleLabel.textContent = 'Hide storage';
    } else if (st) {
      const hint = st.slot ? `${st.storage_unit_short_id} / ${st.slot}` : st.storage_unit_short_id;
      dom.storageCollapsibleLabel.innerHTML = `Show storage <span class="storage-tree-inline-meta" style="margin-left: 6px;">${UIUtils.escapeHTML(hint)}</span>`;
    } else {
      dom.storageCollapsibleLabel.innerHTML = `Show storage <span class="storage-tree-inline-meta" style="margin-left: 6px;">Unstored</span>`;
    }
  }

  function toggleStorageCollapsible(expand) {
    if (!dom.storageCollapsibleContent) return;
    const isOpen = dom.storageCollapsibleContent.classList.toggle('open', expand);
    if (dom.storageCollapsibleChevron) {
      dom.storageCollapsibleChevron.textContent = isOpen ? '▾' : '▸';
    }
    updateStorageToggleLabel();
  }

  function renderStorageBanner() {
    if (!dom.plateStorageInfo || !dom.plateStorageActions) return;
    const st = state.plate.storage;
    const ctLabel = state.plate.container_type || 'Plate';
    updateStorageToggleLabel();
    if (dom.plateStorageMapTray) {
      dom.plateStorageMapTray.style.display = 'none';
      dom.plateStorageMapTray.innerHTML = '';
    }

    if (st) {
      const plateBackContext = { from: 'plate', contextId: state.plate.id, contextName: state.plate.short_id || state.plate.name };
      dom.plateStorageInfo.innerHTML = `
        <div style="display: flex; align-items: center; gap: 10px; flex-wrap: wrap;">
          <span class="storage-tree-inline-meta">${UIUtils.escapeHTML(ctLabel)}</span>
          <span>${StorageUI.formatStorageLinkHtml(st, plateBackContext)}</span>
        </div>
      `;
      dom.plateStorageActions.innerHTML = `
        <button type="button" id="btn-plate-view-map" class="secondary-button artifact-btn-sm"><span class="emoji">🗺️</span> Show Map</button>
        <button type="button" id="btn-plate-move-storage" class="secondary-button artifact-btn-sm">Move</button>
        <button type="button" id="btn-plate-checkout-storage" class="artifact-ghost-btn artifact-ghost-btn-danger">Check Out</button>
      `;
      const mapBtn = dom.plateStorageActions.querySelector('#btn-plate-view-map');
      mapBtn.onclick = async () => {
        if (!dom.plateStorageMapTray) return;
        const isOpen = dom.plateStorageMapTray.style.display !== 'none';
        if (isOpen) {
          dom.plateStorageMapTray.style.display = 'none';
          mapBtn.innerHTML = '<span class="emoji">🗺️</span> Show Map';
          return;
        }
        dom.plateStorageMapTray.style.display = 'block';
        mapBtn.innerHTML = '<span class="emoji">🗺️</span> Hide Map';
        await StorageUI.renderInlineMapTray(dom.plateStorageMapTray, {
          unitShortId: st.storage_unit_short_id,
          highlightSlot: st.slot,
          backContext: plateBackContext
        });
      };
      dom.plateStorageActions.querySelector('#btn-plate-move-storage').onclick = openMoveModal;
      dom.plateStorageActions.querySelector('#btn-plate-checkout-storage').onclick = async () => {
        if (!confirm(`Check out ${state.plate.short_id} from ${st.path}?`)) return;
        try {
          await ApiUtils.request(`/api/v1/plates/${state.plate.id}/storage`, { method: 'DELETE' });
          state.plate.storage = null;
          renderStorageBanner();
          UIUtils.showToast('Checked out from physical storage.', 'success');
        } catch (err) {
          UIUtils.handleError(err, 'Failed to check out from storage.');
        }
      };
    } else {
      dom.plateStorageInfo.innerHTML = `
        <div style="display: flex; align-items: center; gap: 10px; flex-wrap: wrap;">
          <span class="storage-tree-inline-meta">${UIUtils.escapeHTML(ctLabel)}</span>
          <span class="text-secondary">Not currently assigned to physical storage.</span>
        </div>
      `;
      dom.plateStorageActions.innerHTML = state.plate.status === 'Archived'
        ? ''
        : `<button type="button" id="btn-plate-store-now" class="button artifact-btn-sm">Store in Freezer</button>`;
      const storeBtn = dom.plateStorageActions.querySelector('#btn-plate-store-now');
      if (storeBtn) storeBtn.onclick = openMoveModal;
    }
  }

  function openMoveModal() {
    StorageUI.openMoveToStorageModal({
      plate: state.plate,
      onSaved: async () => {
        const fresh = await ApiUtils.request(`/api/v1/plates/${state.plateId}`);
        state.plate = fresh.plate;
        renderStorageBanner();
      }
    });
  }

  function renderResultDefinitionsDropdown() {
    if (state.resultDefinitions.length > 0) {
      dom.resultDefinitionSelect.innerHTML = '<option value="">Select a definition...</option>' + 
        state.resultDefinitions.map(def => `<option value="${def.id}">${def.name} (${def.data_type})</option>`).join('');
    } else {
      dom.resultDefinitionSelect.innerHTML = '<option value="">No result definitions found</option>';
    }
  }

  function renderWells() {
    const plate_format = state.plate.plate_format;
    let rows, cols;
    dom.wellGrid.className = '';

    if (plate_format === '1-well') {
      dom.wellGrid.style.gridTemplateRows = '';
      dom.wellGrid.style.gridTemplateColumns = '';
      dom.wellGrid.style.gridAutoFlow = '';
      const item = state.wells[0];
      if (!item) {
        dom.wellGrid.innerHTML = '<div class="placeholder">No tube slot found.</div>';
        return;
      }
      const well = item.well;
      const sample = well.sample_id ? state.samples.find(s => s.id === well.sample_id) : null;
      const sampleDisplay = sample ? (sample.short_id || sample.id) : 'Empty Cryovial (click to assign sample)';
      dom.wellGrid.innerHTML = `
        <div class="well cryovial-single-card ${well.sample_id ? 'assigned' : ''}" data-coordinate="${well.coordinate}">
          <div class="emoji" style="font-size: 2rem;">🧪</div>
          <div style="font-weight: 700; font-size: 1.05rem;">${UIUtils.escapeHTML(state.plate.short_id || state.plate.name)} (${well.coordinate})</div>
          <div class="well-sample-id" style="font-size: 0.95rem;">${UIUtils.escapeHTML(sampleDisplay)}</div>
          <small class="text-secondary">Click to assign or change sample</small>
        </div>
      `;
      return;
    }

    if (plate_format.startsWith('24')) { [rows, cols] = [4, 6]; dom.wellGrid.classList.add('density-low'); }
    else if (plate_format.startsWith('48')) { [rows, cols] = [6, 8]; dom.wellGrid.classList.add('density-low'); }
    else if (plate_format.startsWith('96')) { [rows, cols] = [8, 12]; dom.wellGrid.classList.add('density-medium'); }
    else if (plate_format.startsWith('384')) { [rows, cols] = [16, 24]; dom.wellGrid.classList.add('density-high'); }
    else { [rows, cols] = [0, 0]; }
    
    dom.wellGrid.style.gridTemplateRows = `repeat(${rows}, 1fr)`;
    dom.wellGrid.style.gridTemplateColumns = `repeat(${cols}, 1fr)`;
    dom.wellGrid.style.gridAutoFlow = 'column';

    dom.wellGrid.innerHTML = state.wells.map(item => {
      const well = item.well;
      const isEdge = item.is_edge;
      const sample = well.sample_id ? state.samples.find(s => s.id === well.sample_id) : null;
      const sampleDisplay = sample ? (sample.short_id || sample.id) : '';

      return `
            <div class="well ${well.sample_id ? 'assigned' : ''} ${isEdge ? 'edge-well' : ''}" 
                 data-coordinate="${well.coordinate}" 
                 title="${well.coordinate}${isEdge ? ' (Edge Well)' : ''}${sample ? ': ' + (sample.short_id || sample.id) : ''}">
              <div class="well-coord">${well.coordinate}</div>
              ${sample ? `<div class="well-sample-id">${sampleDisplay}</div>` : ''}
            </div>`;
    }).join('');
  }

  function renderPlateResults() {
    const resultDefMap = Object.fromEntries(state.resultDefinitions.map(def => [def.id, def]));
    
    if ($.fn.DataTable.isDataTable('#plate-results-table')) {
      dom.plateResultsTableJq.DataTable().destroy();
    }

    if (state.plateResults.length === 0) {
      dom.plateResultsTableJq.find('thead').html('<tr><th>Data Definition</th><th>Value</th><th>Updated At</th><th>Actions</th></tr>');
      dom.plateResultsTableJq.find('tbody').html('<tr><td colspan="4" class="text-secondary" style="text-align:center;">No data has been added to this plate yet.</td></tr>');
      return;
    }
    
    dom.plateResultsTableJq.find('thead').html('<tr><th></th><th>Data Definition</th><th>Value</th><th>Updated At</th><th>Actions</th></tr>');

    const tableBody = state.plateResults.map(res => {
      const def = resultDefMap[res.result_definition_id];
      const defName = def ? def.name : `Def #${res.result_definition_id}`;
      
      let isTimeSeries = false;
      let value = 'N/A';
      let btnHtml = '';
      let rowClass = '';
      
      if (!res.value) {
          value = `<span class="badge" style="background-color:var(--bg-dark-2); color:var(--text-secondary); border: 1px solid var(--border-color);">Pending</span>`;
          btnHtml = `<button class="button action-fill" data-uid="${res.uid}" data-defid="${res.result_definition_id}">Fill</button>`;
      } else if (res.value.type && res.value.type.endsWith('Series')) {
        isTimeSeries = true;
        rowClass = 'has-timeseries';
        value = `[TimeSeries: ${res.value.value ? res.value.value.length : 0} points]`;
        btnHtml = `<button class="button action-append" data-uid="${res.uid}" data-defid="${res.result_definition_id}">Append</button>`;
      } else if (res.value.type && res.value.type.includes('Date')) {
        value = ApiUtils.formatIsoDate(res.value.value, res.value.type);
        btnHtml = `<button class="secondary-button action-edit" data-uid="${res.uid}" data-defid="${res.result_definition_id}">Edit</button>`;
      } else if (res.value.type === 'FileLink') {
        value = `<a href="${res.value.value}" target="_blank">${res.value.value}</a>`;
        btnHtml = `<button class="secondary-button action-edit" data-uid="${res.uid}" data-defid="${res.result_definition_id}">Edit</button>`;
      } else {
        if (res.value.type === 'Float' && typeof res.value.value === 'number') {
            value = Number.isInteger(res.value.value) ? res.value.value.toFixed(1) : res.value.value;
        } else {
            value = res.value.value;
        }
        btnHtml = `<button class="secondary-button action-edit" data-uid="${res.uid}" data-defid="${res.result_definition_id}">Edit</button>`;
      }
      
      const updatedDate = new Date(res.updated_at * 1000).toLocaleString();
      const rawData = encodeURIComponent(JSON.stringify(res.value?.value || []));
      
      return `<tr class="${rowClass}" data-type="${res.value ? res.value.type : ''}" data-raw='${rawData}'>
                <td class="${isTimeSeries ? 'dt-control' : ''}" style="cursor:pointer; width:30px; text-align:center;">${isTimeSeries ? '<span class="dt-caret">&#9656;</span>' : ''}</td>
                <td>${defName}</td>
                <td>${value}</td>
                <td>${updatedDate}</td>
                <td>${btnHtml}</td>
              </tr>`;
    }).join('');
    
    dom.plateResultsTableJq.find('tbody').html(tableBody);
    state.plateResultsTable = dom.plateResultsTableJq.DataTable({ 
        pageLength: 5, 
        lengthChange: false,
        columns: [
            { orderable: false },
            { orderable: true },
            { orderable: true },
            { orderable: true },
            { orderable: false }
        ]
    });
  }

  async function renderDashboard() {
    try {
      const res = await ApiUtils.request(`/api/v1/plates/${state.plateId}/dashboard`);
      if (res.columns.length === 0) return;
      
      res.columns.forEach(col => { col.defaultContent = ""; });
      
      // Inject Well coordinate into data based on sample ID
      res.data.forEach(row => {
          if (row.entity_type === "Sample") {
              // state.wells contains objects like { well: { sample_id: 5, coordinate: "A1" } }
              const wellObj = state.wells.find(w => w.well.sample_id === row.id);
              row.well_coordinate = wellObj ? wellObj.well.coordinate : "";
          }
      });

      // Insert Well column right after Short ID
      res.columns.splice(2, 0, { title: "Well", data: "well_coordinate", visible: true, defaultContent: "" });
      UIUtils.applyNaturalColumnTypes(res.columns);

      if ($.fn.DataTable.isDataTable('#dashboard-table')) {
          $('#dashboard-table').DataTable().destroy();
          $('#dashboard-table').empty();
      }
      
      $('#dashboard-table').DataTable({
          data: res.data,
          columns: res.columns,
          pageLength: 15,
          scrollX: true,
          dom: 'Bfrtip',
          buttons: [
              'colvis',
              {
                  extend: 'csv',
                  text: 'Export Displayed CSV (Wide)',
                  filename: `plate_${state.plateId}_matrix`
              }
          ]
      });
    } catch (e) {
      console.error(e);
      UIUtils.handleError(e, "Failed to load plate dashboard");
    }
  }

  function switchTab(tabName) {
    document.querySelectorAll('.tab-content').forEach(el => el.style.display = 'none');
    document.querySelectorAll('.tab-btn').forEach(btn => btn.classList.remove('active'));

    document.getElementById(`tab-btn-${tabName}`).classList.add('active');
    document.getElementById(`view-${tabName}`).style.display = 'block';

    if (tabName === 'dashboard' && $.fn.DataTable.isDataTable('#dashboard-table')) {
        $('#dashboard-table').DataTable().columns.adjust().draw();
    }
    if (tabName === 'overlays') {
        renderPlateOverlays();
    }
  }

  async function fetchPlateOverlays() {
    try {
      const res = await ApiUtils.request(`/api/v1/plates/${state.plateId}/media?include_signed_urls=true`);
      if (res && Array.isArray(res.media) && res.media.length > 0) {
        state.overlaysData = res;
        state.currentOverlayIndex = res.media.length - 1;
        dom.btnOverlays.textContent = `Plate Media (${res.media.length})`;
        dom.btnOverlays.style.display = 'inline-block';
      }
    } catch (_err) {
      // Quietly keep tab hidden if project has no canonical analysis run or media for this plate
    }
  }

  function extractOverlayFilename(uri) {
    if (!uri) return '';
    const idx = uri.lastIndexOf('/');
    return idx >= 0 ? uri.slice(idx + 1) : uri;
  }

  function inferMediaKind(item) {
    if (item.media_type) return item.media_type.toLowerCase();
    const lower = (item.uri || '').toLowerCase().split('?')[0];
    if (lower.endsWith('.png') || lower.endsWith('.jpg') || lower.endsWith('.jpeg') || lower.endsWith('.webp') || lower.endsWith('.gif') || lower.endsWith('.svg')) {
      return 'image';
    }
    if (lower.endsWith('.html') || lower.endsWith('.htm') || lower.endsWith('.pdf')) {
      return 'document';
    }
    return 'file';
  }

  function renderMediaStageHtml(item, idx) {
    const resolvedUrl = item.signed_url || ((item.uri && (item.uri.startsWith('https://') || item.uri.startsWith('http://'))) ? item.uri : '');
    if (!resolvedUrl) {
      return `<div class="placeholder">Download URL unavailable (configure storage connection in Admin Panel).</div>`;
    }
    const kind = inferMediaKind(item);
    if (kind === 'image') {
      return `<img id="img-plate-overlay" class="plate-overlay-img" src="${resolvedUrl}" alt="Plate media item ${idx + 1}">`;
    }
    if (kind === 'document') {
      return `<iframe class="artifact-preview-frame" src="${resolvedUrl}" title="Plate media ${idx + 1}"></iframe>`;
    }
    return `<div class="placeholder"><a class="button secondary-button" href="${resolvedUrl}" target="_blank" rel="noopener">Download ${UIUtils.escapeHTML(extractOverlayFilename(item.uri))}</a></div>`;
  }

  function renderPlateOverlays() {
    if (!dom.overlaysContainer) return;
    if (!state.overlaysData || !state.overlaysData.media || state.overlaysData.media.length === 0) {
      dom.overlaysContainer.innerHTML = `<div class="placeholder">No media registered for this plate.</div>`;
      return;
    }

    const items = state.overlaysData.media;
    const total = items.length;
    const idx = Math.max(0, Math.min(total - 1, state.currentOverlayIndex));
    state.currentOverlayIndex = idx;
    const current = items[idx];
    const resolvedUrl = current.signed_url || ((current.uri && (current.uri.startsWith('https://') || current.uri.startsWith('http://'))) ? current.uri : '');
    const filename = current.label || extractOverlayFilename(current.uri);

    dom.overlaysContainer.innerHTML = `
      <div class="analysis-runs-card">
        <div class="plate-overlay-controls">
          <div class="plate-overlay-nav">
            <button type="button" id="btn-overlay-prev" class="secondary-button artifact-btn-sm" ${idx === 0 ? 'disabled' : ''}>← Prev</button>
            <span class="plate-overlay-counter">Item <strong>${idx + 1}</strong> / ${total} <span class="text-secondary">(t=${current.time})</span></span>
            <button type="button" id="btn-overlay-next" class="secondary-button artifact-btn-sm" ${idx === total - 1 ? 'disabled' : ''}>Next →</button>
          </div>
          ${total > 1 ? `<input type="range" id="slider-overlay-frame" class="plate-overlay-slider" min="0" max="${total - 1}" value="${idx}">` : ''}
          <div class="artifact-file-actions">
            <span class="plate-overlay-filename" title="${UIUtils.escapeHTML(current.uri)}">${UIUtils.escapeHTML(filename)}</span>
            <button type="button" id="btn-copy-overlay-uri" class="artifact-ghost-btn" data-uri="${UIUtils.escapeHTML(current.uri)}">Copy URI</button>
            ${resolvedUrl ? `<a class="button secondary-button artifact-btn-sm" href="${resolvedUrl}" target="_blank" rel="noopener">Open ↗</a>` : ''}
          </div>
        </div>

        <div class="plate-overlay-stage">
          ${renderMediaStageHtml(current, idx)}
        </div>
      </div>
    `;

    const updateFrame = (newIdx) => {
      const clamped = Math.max(0, Math.min(total - 1, newIdx));
      if (clamped === state.currentOverlayIndex) return;
      state.currentOverlayIndex = clamped;
      renderPlateOverlays();
      const nextItem = items[clamped + 1];
      if (nextItem && nextItem.signed_url && inferMediaKind(nextItem) === 'image') {
        const pre = new Image();
        pre.src = nextItem.signed_url;
      }
    };

    const prevBtn = document.getElementById('btn-overlay-prev');
    const nextBtn = document.getElementById('btn-overlay-next');
    const slider = document.getElementById('slider-overlay-frame');
    const copyBtn = document.getElementById('btn-copy-overlay-uri');

    if (prevBtn) prevBtn.onclick = () => updateFrame(state.currentOverlayIndex - 1);
    if (nextBtn) nextBtn.onclick = () => updateFrame(state.currentOverlayIndex + 1);
    if (slider) {
      slider.oninput = (e) => {
        const i = parseInt(e.target.value, 10);
        state.currentOverlayIndex = i;
        const item = items[i];
        const imgEl = document.getElementById('img-plate-overlay');
        if (imgEl && item.signed_url && inferMediaKind(item) === 'image') {
          imgEl.src = item.signed_url;
        } else {
          renderPlateOverlays();
          return;
        }
        const counterEl = dom.overlaysContainer.querySelector('.plate-overlay-counter');
        if (counterEl) counterEl.innerHTML = `Item <strong>${i + 1}</strong> / ${total} <span class="text-secondary">(t=${item.time})</span>`;
        const fnEl = dom.overlaysContainer.querySelector('.plate-overlay-filename');
        if (fnEl) {
          fnEl.textContent = item.label || extractOverlayFilename(item.uri);
          fnEl.title = item.uri;
        }
        if (prevBtn) prevBtn.disabled = i === 0;
        if (nextBtn) nextBtn.disabled = i === total - 1;
      };
    }
    if (copyBtn) {
      copyBtn.onclick = async () => {
        const uri = state.overlaysData.media[state.currentOverlayIndex].uri;
        const orig = copyBtn.textContent;
        try {
          await navigator.clipboard.writeText(uri);
          copyBtn.textContent = 'Copied';
          setTimeout(() => { copyBtn.textContent = orig; }, 1400);
        } catch (_e) {
          UIUtils.showToast(uri, 'info');
        }
      };
    }
  }

  // --- 5. EVENT LISTENERS ---

  function toggleCollapsible(expand) {
    const isOpen = dom.collapsibleContent.classList.toggle('open', expand);
    dom.collapsibleChevron.textContent = isOpen ? '▾' : '▸';
    dom.collapsibleBar.querySelector('span:last-child').textContent = isOpen ? 'Hide actions' : 'Show actions';
  }

  function setupEventListeners() {
    dom.collapsibleBar.addEventListener('click', () => toggleCollapsible());
    if (dom.storageCollapsibleBar) {
      dom.storageCollapsibleBar.addEventListener('click', () => toggleStorageCollapsible());
    }

    dom.btnLayout.addEventListener('click', () => switchTab('layout'));
    dom.btnDashboard.addEventListener('click', () => switchTab('dashboard'));
    dom.btnResults.addEventListener('click', () => switchTab('results'));
    dom.btnOverlays.addEventListener('click', () => switchTab('overlays'));

    // --- Export ---
    dom.exportCsvButton.addEventListener('click', () => dom.exportModal.style.display = 'block');
    dom.confirmExportButton.addEventListener('click', () => {
        const format = dom.exportFormatSelectModal.value;
        window.location.href = `/api/v1/plates/${state.plateId}/export?export_format=${format}&t=${new Date().getTime()}`;
        dom.exportModal.style.display = 'none';
    });
    dom.exportResultsButton.addEventListener('click', () => {
        window.location.href = `/api/v1/plates/${state.plateId}/results?format=csv&t=${new Date().getTime()}`;
    });

    const navigateBackFromPlate = () => {
      const params = new URLSearchParams(window.location.search);
      const from = params.get('from');
      const contextId = params.get('context_id');
      const target = (from === 'project' && contextId) ? `/projects/${contextId}` : '/plates';
      history.pushState({}, "", target);
      handleRouting();
    };

    dom.archivePlateButton.addEventListener('click', async () => {
      const label = `[${state.plate.short_id || state.plate.id}] ${state.plate.name}`;
      if (state.plate.status === 'Archived') {
        try {
          const updated = await ApiUtils.request(`/api/v1/plates/${state.plateId}`, {
            method: 'PUT',
            headers: { 'Content-Type': 'application/json' },
            body: JSON.stringify({ name: state.plate.name, status: 'Active' })
          });
          state.plate = updated;
          renderHeader();
          UIUtils.showToast("Plate restored to Active", "success");
        } catch (err) {
          UIUtils.handleError(err, "Failed to restore plate");
        }
        return;
      }
      const storageNote = state.plate.storage ? ' This will also release its physical storage slot.' : '';
      if (!confirm(`Archive plate ${label}? (Its short ID stays retired and can be restored later.)${storageNote}`)) return;
      try {
        await ApiUtils.request(`/api/v1/plates/${state.plateId}`, { method: 'DELETE' });
        UIUtils.showToast("Plate archived", "success");
        setTimeout(navigateBackFromPlate, 350);
      } catch (err) {
        UIUtils.handleError(err, "Failed to archive plate");
      }
    });

    dom.deletePlateButton.addEventListener('click', async () => {
      const label = `[${state.plate.short_id || state.plate.id}] ${state.plate.name}`;
      const assignedWells = (state.wells || []).filter(w => w.well && w.well.sample_id != null).length;
      const plateDataCount = (state.plateResults || []).length;
      const hasData = assignedWells > 0 || plateDataCount > 0;

      const promptMsg = hasData
        ? `WARNING: Plate ${label} currently has assigned data (${assignedWells} assigned well(s), ${plateDataCount} plate data value(s)).\n\nPermanently delete this plate, its wells, and its assigned data values, and reclaim trailing plate IDs?`
        : `Permanently delete plate ${label} and reclaim its plate ID if trailing? This cannot be undone.`;

      if (!confirm(promptMsg)) return;
      try {
        await ApiUtils.request(`/api/v1/plates/${state.plateId}?permanent=true`, { method: 'DELETE' });
        UIUtils.showToast("Plate permanently deleted", "success");
        setTimeout(navigateBackFromPlate, 350);
      } catch (err) {
        UIUtils.handleError(err, "Failed to delete plate");
      }
    });

    // --- Well Grid Clicks ---
    dom.wellGrid.addEventListener('click', e => {
      const wellDiv = e.target.closest('.well');
      if (!wellDiv) return;

      state.selectedWellCoordinate = wellDiv.dataset.coordinate;
      const wellItem = state.wells.find(w => w.well.coordinate === state.selectedWellCoordinate);
      if (!wellItem) return;
      const well = wellItem.well;

      dom.modalWellCoordinate.textContent = `Well: ${state.selectedWellCoordinate}`;
      const inputGroup = dom.wellModal.querySelector('.input-group');

      if (well.sample_id) {
        const sample = state.samples.find(s => s.id === well.sample_id);
        if (sample) {
          const sampleDisplay = sample.short_id || sample.id;
          dom.modalSampleInfo.innerHTML = `Sample: <a href="/samples/${sample.id}?from=plate&context_id=${state.plateId}&context_name=${state.plate.name}" style="color: var(--color-accent);">${sampleDisplay}</a>`;
        } else {
          dom.modalSampleInfo.textContent = `Sample ID: ${well.sample_id} (not in this project)`;
        }
        inputGroup.style.display = 'none';
        dom.modalUnassignButton.style.display = 'block';
      } else {
        if (state.samples.length === 0) {
          dom.modalSampleSelect.innerHTML = '<option value="">No samples in project</option>';
        } else {
          const sortedSamples = UIUtils.sortNaturally(state.samples, s => s.short_id || s.id);
          dom.modalSampleSelect.innerHTML = sortedSamples.map(s =>
            `<option value="${s.id}">${s.short_id || s.id}</option>`
          ).join('');
        }
        dom.modalSampleInfo.textContent = 'No sample assigned.';
        inputGroup.style.display = 'flex';
        dom.modalUnassignButton.style.display = 'none';
      }
      dom.wellModal.style.display = 'block';
    });

    dom.modalAssignButton.addEventListener('click', handleAssignSample);
    dom.modalUnassignButton.addEventListener('click', handleUnassignSample);

    // --- Add/Edit Results ---
    dom.addResultButton.addEventListener('click', () => {
      state.currentResultUid = null;
      state.isPatchMode = false;
      dom.resultDefinitionSelect.disabled = false;
      dom.resultDefinitionSelect.value = '';
      dom.resultValueInput.value = '';
      dom.tsValueInput.value = '';
      dom.resultModalTitle.textContent = "Add Plate Data";
      dom.resultDefinitionSelect.dispatchEvent(new Event('change'));
      dom.addResultModal.style.display = 'block';
    });

    if (dom.storeMovePlateButton) {
      dom.storeMovePlateButton.addEventListener('click', openMoveModal);
    }

    dom.resultDefinitionSelect.addEventListener('change', handleResultTypeChange);
    dom.saveResultButton.addEventListener('click', handleSaveResult);

    // --- DataTable Events ---
    $('#plate-results-table tbody').on('click', 'td.dt-control', handleDataTableRowExpand);
    $('#plate-results-table tbody').on('click', '.action-fill, .action-edit, .action-append', handleDataTableActionClick);

    // --- Global Window Clicks ---
    // Ensure we don't bind this multiple times if loadWellViewerPage is called repeatedly
    window.onclick = function(event) {
        if (event.target == dom.wellModal) dom.wellModal.style.display = "none";
        if (event.target == dom.addResultModal) dom.addResultModal.style.display = "none";
        if (event.target == dom.exportModal) dom.exportModal.style.display = "none";
    }
  }

  // --- 6. EVENT HANDLERS ---

  async function handleAssignSample() {
    const sampleId = dom.modalSampleSelect.value;
    if (!sampleId) return;
    try {
      await ApiUtils.request(`/api/v1/plates/${state.plateId}/wells/${state.selectedWellCoordinate}`, {
        method: 'PATCH',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({ sample_id: parseInt(sampleId, 10) })
      });
      // Refresh well data
      const data = await ApiUtils.request(`/api/v1/plates/${state.plateId}`);
      state.wells = data.wells;
      renderWells();
      dom.wellModal.style.display = 'none';
      UIUtils.showToast("Sample assigned successfully", "success");
    } catch (error) {
      UIUtils.handleError(error, "Error assigning sample");
    }
  }

  async function handleUnassignSample() {
    try {
      await ApiUtils.request(`/api/v1/plates/${state.plateId}/wells/${state.selectedWellCoordinate}`, {
        method: 'PATCH',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({ sample_id: null })
      });
      // Refresh well data
      const data = await ApiUtils.request(`/api/v1/plates/${state.plateId}`);
      state.wells = data.wells;
      renderWells();
      dom.wellModal.style.display = 'none';
      UIUtils.showToast("Sample unassigned", "info");
    } catch (error) {
      UIUtils.handleError(error, "Error unassigning sample");
    }
  }

  function handleResultTypeChange() {
    const defId = dom.resultDefinitionSelect.value;
    if (!defId) {
        dom.scalarInputGroup.style.display = 'block';
        dom.timeSeriesInputGroup.style.display = 'none';
        return;
    }
    
    const def = state.resultDefinitions.find(d => d.id === parseInt(defId, 10));
    if (!def) return;
    
    const type = def.data_type;

    if (type.endsWith('Series') && state.isPatchMode) {
        dom.scalarInputGroup.style.display = 'none';
        dom.timeSeriesInputGroup.style.display = 'block';
        const inner = type.replace('Series', '');
        if (inner === 'Integer') { dom.tsValueInput.type = 'text'; dom.tsValueInput.inputMode = 'numeric'; }
        else if (inner === 'Float') { dom.tsValueInput.type = 'text'; dom.tsValueInput.inputMode = 'decimal'; }
        else if (inner.includes('Date')) dom.tsValueInput.type = inner === 'Date' ? 'date' : 'datetime-local';
        else dom.tsValueInput.type = 'text';
    } else {
        dom.scalarInputGroup.style.display = 'block';
        dom.timeSeriesInputGroup.style.display = 'none';
        if (type === 'Integer') { dom.resultValueInput.type = 'text'; dom.resultValueInput.inputMode = 'numeric'; }
        else if (type === 'Float') { dom.resultValueInput.type = 'text'; dom.resultValueInput.inputMode = 'decimal'; }
        else if (type === 'Date') dom.resultValueInput.type = 'date';
        else if (type === 'Datetime') dom.resultValueInput.type = 'datetime-local';
        else dom.resultValueInput.type = 'text';
    }
  }

  function handleDataTableRowExpand() {
    const tr = $(this).closest('tr');
    const row = state.plateResultsTable.row(tr);
    
    if (row.child.isShown()) {
        row.child.hide();
        tr.removeClass('shown');
    } else if (tr.hasClass('has-timeseries')) {
        const rawDataStr = tr.attr('data-raw');
        const dataType = tr.attr('data-type');
        const innerType = dataType.replace('Series', '');
        const data = JSON.parse(decodeURIComponent(rawDataStr));
        
        let html = '<div style="padding: 10px; background: var(--bg-dark); border-radius: 4px; display:flex; gap: 20px;">';
        html += '<div style="flex:1; max-height:200px; overflow-y:auto;">';
        html += '<table class="display" style="width:100%; font-size:0.85rem;">';
        html += '<thead><tr><th>Time</th><th>Value</th></tr></thead><tbody>';
        
        const plotData = [];
        data.forEach(pt => {
            let v = pt.value;
            if (innerType === 'Float' && typeof v === 'number') {
                v = Number.isInteger(v) ? v.toFixed(1) : v;
            }
            if (innerType.includes('Date')) v = ApiUtils.formatIsoDate(v, innerType);
            else if (innerType === 'FileLink') v = `<a href="${v}" target="_blank">${v}</a>`;
            html += `<tr><td>${pt.time}</td><td>${v}</td></tr>`;
            
            if (typeof pt.value === 'number') {
                plotData.push({ x: pt.time, y: pt.value });
            }
        });        html += '</tbody></table></div>';
        
        const chartId = 'chart-' + Math.random().toString(36).substr(2, 9);
        html += `<div style="flex:1; position:relative; min-height: 200px;"><canvas id="${chartId}"></canvas></div>`;
        html += '</div>';

        row.child(html).show();
        tr.addClass('shown');
        
        if (plotData.length > 0) {
            UIUtils.renderTimeSeriesChart(chartId, plotData);
        }
    }
  }

  function handleDataTableActionClick(e) {
    e.stopPropagation();
    const btn = $(this);
    const uid = btn.data('uid');
    const defId = btn.data('defid');
    
    state.currentResultUid = uid;
    dom.resultDefinitionSelect.value = defId;
    dom.resultDefinitionSelect.disabled = true;
    
    const def = state.resultDefinitions.find(d => d.id === parseInt(defId, 10));
    const type = def ? def.data_type : null;
    const isAppend = btn.hasClass('action-append') || (type && type.endsWith('Series'));
    
    state.isPatchMode = isAppend;
    
    dom.resultDefinitionSelect.dispatchEvent(new Event('change'));
    
    dom.resultModalTitle.textContent = isAppend ? "Append TimeSeries Point" : "Edit Plate Data";
    dom.addResultModal.style.display = 'block';
  }

  async function handleSaveResult() {
    const resultDefinitionId = dom.resultDefinitionSelect.value;
    if (!resultDefinitionId) return UIUtils.showToast('Please select a data definition.', 'warning');

    const def = state.resultDefinitions.find(d => d.id === parseInt(resultDefinitionId, 10));
    if (!def) return UIUtils.showToast('Selected data definition not found.', 'error');

    let endpoint = `/api/v1/plates/${state.plateId}/results`;
    let method = 'POST';
    let payload = { result_definition_id: parseInt(resultDefinitionId, 10) };

    try {
        if (state.isPatchMode && def.data_type.endsWith('Series')) {
            const valRaw = dom.tsValueInput.value.trim();
            const innerType = def.data_type.replace('Series', '');
            
            // Use ApiUtils to strict parse the primitive value for appending
            const parsedVal = ApiUtils._parsePrimitive(valRaw, innerType);
            
            payload = { value: { type: innerType, value: parsedVal } };
            endpoint = `/api/v1/results/${state.currentResultUid}/append`;
            method = 'PATCH';
        } else {
            if (state.currentResultUid) {
                endpoint = `/api/v1/results/${state.currentResultUid}`;
                method = 'PUT';
                delete payload.result_definition_id;
            }

            const value = dom.resultValueInput.value.trim();
            if (value) {
                payload.value = ApiUtils.parseResultInput(value, def.data_type);
            }
        }

        const resData = await ApiUtils.request(endpoint, {
            method: method,
            headers: { 'Content-Type': 'application/json' },
            body: JSON.stringify(payload)
        });

        if (!state.currentResultUid) {
            state.plateResults.push(resData);
        } else {
            const idx = state.plateResults.findIndex(r => r.uid === resData.uid);
            if (idx !== -1) state.plateResults[idx] = resData;
        }
        
        renderPlateResults();
        dom.addResultModal.style.display = 'none';
        dom.resultValueInput.value = '';
        dom.tsValueInput.value = '';
        UIUtils.showToast("Result saved successfully", "success");

    } catch (error) {
        UIUtils.handleError(error, "Failed to save result.");
    }
  }

  // --- 7. BOOTSTRAP ---
  init();
}

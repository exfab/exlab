/* src/server/static/js/analytics.js */

async function loadAnalyticsPage(mainElement, _currentUser) {
  const fmtNum = (n) => (n === null || n === undefined ? '—' : Number(n).toLocaleString());

  mainElement.innerHTML = `
    <div class="page-header">
      <div>
        <h2>Strain &amp; Phenotyping Analytics</h2>
        <p class="text-secondary" style="margin: 4px 0 0 0; font-size: 0.92rem;">
          Deduplicated strain counts, species breakdowns, plate counts, and registered run imaging across accessible projects.
        </p>
      </div>
      <div style="display: flex; gap: 8px; flex-wrap: wrap; align-items: center;">
        <button type="button" id="anl-btn-copy-md" class="button secondary-button">Copy Markdown</button>
        <button type="button" id="anl-btn-export-csv" class="button secondary-button">Export CSV</button>
      </div>
    </div>

    <div class="card analytics-filter-bar">
      <div class="analytics-filter-controls">
        <div class="analytics-filter-field">
          <label for="anl-group-by">Group By</label>
          <select id="anl-group-by">
            <option value="organism_group" selected>Organism Group (Growth Form)</option>
            <option value="domain">Domain</option>
          </select>
        </div>

        <div class="analytics-filter-field">
          <label for="anl-category">Sample Scope</label>
          <select id="anl-category">
            <option value="all" selected>All Active Samples</option>
            <option value="Source">Source Only (Organisms)</option>
            <option value="Experimental">Experimental Only (Colonies)</option>
          </select>
        </div>

        <div class="analytics-filter-field" id="anl-meta-key-wrap" style="display: none;">
          <label for="anl-meta-key">Project Metadata</label>
          <select id="anl-meta-key">
            <option value="">All Metadata</option>
          </select>
        </div>

        <div class="analytics-filter-field" id="anl-meta-val-wrap" style="display: none;">
          <label for="anl-meta-val" id="anl-meta-val-label">Value</label>
          <select id="anl-meta-val">
            <option value="">All Values</option>
          </select>
        </div>

        <div class="analytics-filter-field" id="anl-media-tool-wrap" style="display: none;">
          <label for="anl-media-tool">Imaging Run Tool</label>
          <select id="anl-media-tool">
            <option value="">Auto (Prefer Raw Imager)</option>
          </select>
        </div>

        <div class="analytics-filter-field">
          <label>Projects</label>
          <button type="button" id="anl-projects-toggle" class="button secondary-button" style="text-align: left;">
            All Active Projects ▾
          </button>
        </div>

        <label class="analytics-checkbox-label">
          <input type="checkbox" id="anl-include-archived">
          <span>Include Archived</span>
        </label>
      </div>

      <div id="anl-projects-drawer" class="analytics-projects-drawer" style="display: none;">
        <div style="display: flex; gap: 8px; flex-wrap: wrap; align-items: center; margin-bottom: 0.5rem;">
          <input type="text" id="anl-projects-search" placeholder="Filter projects by ID or name..." style="flex: 1; min-width: 200px;">
          <button type="button" id="anl-proj-select-all" class="artifact-ghost-btn">All</button>
          <button type="button" id="anl-proj-select-with-strains" class="artifact-ghost-btn">With Strains</button>
          <button type="button" id="anl-proj-clear" class="artifact-ghost-btn">Clear</button>
          <button type="button" id="anl-proj-apply" class="button artifact-btn-sm">Apply</button>
        </div>
        <div id="anl-projects-list" class="analytics-projects-list"></div>
      </div>
    </div>

    <div id="anl-kpi-strip" class="info-grid" style="margin-top: 1rem;"></div>

    <div class="tab-bar" style="margin-top: 1.5rem;">
      <button type="button" id="anl-tab-overview" class="tab-btn active">Overview &amp; Projects</button>
      <button type="button" id="anl-tab-species" class="tab-btn">Species Breakdown</button>
      <button type="button" id="anl-tab-coverage" class="tab-btn">Data Coverage</button>
    </div>

    <div id="anl-view-overview" class="tab-content" style="display: block;">
      <div class="analytics-overview-grid">
        <div class="card" style="padding: 1rem;">
          <h3 id="anl-chart-title" style="margin: 0 0 0.75rem 0;">Unique Strains by Organism Group</h3>
          <div style="position: relative; height: 280px;">
            <canvas id="anl-groups-chart"></canvas>
          </div>
        </div>
        <div class="card" style="padding: 1rem;">
          <h3 id="anl-group-cards-title" style="margin: 0 0 0.75rem 0;">Group Summary</h3>
          <div id="anl-group-cards" class="analytics-group-cards"></div>
        </div>
      </div>

      <div style="margin-top: 1.5rem;">
        <div class="table-header">
          <h3>Projects Breakdown</h3>
          <span id="anl-overlap-note" class="text-secondary" style="font-size: 0.88rem;"></span>
        </div>
        <table id="anl-projects-table" class="display" style="width: 100%;">
          <thead>
            <tr>
              <th>Project</th>
              <th>Status</th>
              <th>Unique Strains</th>
              <th>Shared</th>
              <th>Species</th>
              <th>Source</th>
              <th>Experimental</th>
              <th>Plates</th>
              <th>Images</th>
              <th>Colonies Imaged</th>
            </tr>
          </thead>
          <tbody></tbody>
          <tfoot></tfoot>
        </table>
      </div>
    </div>

    <div id="anl-view-species" class="tab-content" style="display: none;">
      <div class="analytics-species-toolbar">
        <input type="text" id="anl-species-search" placeholder="Filter species, group, domain, or project..." style="flex: 1; min-width: 220px; max-width: 380px;">
        <select id="anl-species-group-filter" aria-label="Filter by group" style="padding: 6px 10px; font-size: 0.88rem;">
          <option value="">All Groups</option>
        </select>
        <select id="anl-species-top-n" aria-label="Species shown in chart" style="padding: 6px 10px; font-size: 0.88rem;">
          <option value="15" selected>Chart: Top 15</option>
          <option value="25">Chart: Top 25</option>
          <option value="0">Chart: All</option>
        </select>
        <label class="analytics-checkbox-label" style="padding-bottom: 0;">
          <input type="checkbox" id="anl-species-log-scale">
          <span>Log scale</span>
        </label>
        <span id="anl-species-count-label" class="text-secondary" style="font-size: 0.88rem; margin-left: auto;"></span>
      </div>
      <div id="anl-species-chart-card" class="card" style="padding: 1rem 1.15rem; margin-bottom: 1rem;">
        <div style="display: flex; justify-content: space-between; align-items: baseline; flex-wrap: wrap; gap: 8px; margin-bottom: 0.65rem;">
          <h3 id="anl-species-chart-title" style="margin: 0;">Top Species by Unique Strains</h3>
          <div id="anl-species-chart-legend" class="analytics-chart-legend"></div>
        </div>
        <div id="anl-species-chart-wrap" style="position: relative; height: 320px;">
          <canvas id="anl-species-chart"></canvas>
        </div>
      </div>
      <div id="anl-species-sections"></div>
    </div>

    <div id="anl-view-coverage" class="tab-content" style="display: none;">
      <div id="anl-coverage-content"></div>
    </div>
  `;

  const state = {
    groupBy: 'organism_group',
    category: 'all',
    includeArchived: false,
    mediaTool: '',
    metadataKey: '',
    metadataValue: '',
    metadataTemplate: [],
    selectedProjectIds: null, // null = all accessible projects
    allKnownProjects: [],
    data: null,
    chartInstance: null,
    speciesChartInstance: null,
    speciesGroupFilter: '',
    speciesTopN: 15,
    speciesLogScale: false,
    activeTab: 'overview'
  };

  const GROUP_PALETTE = [
    { fill: 'rgba(56, 139, 253, 0.78)', border: '#388bfd' },
    { fill: 'rgba(46, 160, 67, 0.78)', border: '#2ea043' },
    { fill: 'rgba(210, 153, 34, 0.80)', border: '#d29922' },
    { fill: 'rgba(163, 113, 247, 0.78)', border: '#a371f7' },
    { fill: 'rgba(247, 129, 102, 0.78)', border: '#f78166' },
    { fill: 'rgba(57, 197, 207, 0.78)', border: '#39c5cf' },
    { fill: 'rgba(139, 148, 158, 0.72)', border: '#8b949e' }
  ];

  const groupByEl = document.getElementById('anl-group-by');
  const categoryEl = document.getElementById('anl-category');
  const metaKeyWrap = document.getElementById('anl-meta-key-wrap');
  const metaKeyEl = document.getElementById('anl-meta-key');
  const metaValWrap = document.getElementById('anl-meta-val-wrap');
  const metaValLabel = document.getElementById('anl-meta-val-label');
  const metaValEl = document.getElementById('anl-meta-val');
  const mediaToolWrap = document.getElementById('anl-media-tool-wrap');
  const mediaToolEl = document.getElementById('anl-media-tool');
  const includeArchEl = document.getElementById('anl-include-archived');
  const projToggleBtn = document.getElementById('anl-projects-toggle');
  const projDrawer = document.getElementById('anl-projects-drawer');
  const projSearchEl = document.getElementById('anl-projects-search');
  const projListEl = document.getElementById('anl-projects-list');
  const speciesSearchEl = document.getElementById('anl-species-search');
  const speciesGroupEl = document.getElementById('anl-species-group-filter');
  const speciesTopNEl = document.getElementById('anl-species-top-n');
  const speciesLogEl = document.getElementById('anl-species-log-scale');

  const activeGroups = () => {
    if (!state.data) return [];
    return state.groupBy === 'domain'
      ? (state.data.by_domain || [])
      : (state.data.by_organism_group || []);
  };

  const buildQueryParams = (extraFormat) => {
    const params = new URLSearchParams();
    if (state.selectedProjectIds && state.selectedProjectIds.size > 0) {
      params.set('project_id', [...state.selectedProjectIds].join(','));
    }
    if (state.category && state.category !== 'all') {
      params.set('category', state.category);
    }
    if (state.includeArchived) {
      params.set('include_archived', 'true');
    }
    if (state.mediaTool) {
      params.set('media_tool', state.mediaTool);
    }
    if (state.metadataKey && state.metadataValue) {
      params.set('metadata_key', state.metadataKey);
      params.set('metadata_value', state.metadataValue);
    }
    if (extraFormat) {
      params.set('format', extraFormat);
    }
    const qs = params.toString();
    return qs ? `?${qs}` : '';
  };

  function updateProjectToggleLabel() {
    if (!state.selectedProjectIds) {
      projToggleBtn.textContent = state.includeArchived
        ? 'All Projects (incl. Archived) ▾'
        : 'All Active Projects ▾';
    } else if (state.selectedProjectIds.size === 0) {
      projToggleBtn.textContent = 'No Projects Selected ▾';
    } else {
      projToggleBtn.textContent = `${state.selectedProjectIds.size} Selected Project${state.selectedProjectIds.size === 1 ? '' : 's'} ▾`;
    }
  }

  function collectMetadataOptions() {
    const keyToValues = new Map();
    const ensureKey = (k) => {
      if (!k) return null;
      if (!keyToValues.has(k)) keyToValues.set(k, new Set());
      return keyToValues.get(k);
    };
    (state.metadataTemplate || []).forEach(def => {
      if (!def || !def.key) return;
      const set = ensureKey(def.key);
      if (Array.isArray(def.field_type) && def.field_type[0] === 'Enum' && Array.isArray(def.field_type[1])) {
        def.field_type[1].forEach(opt => {
          const clean = String(opt || '').trim();
          if (clean) set.add(clean);
        });
      }
    });
    (state.allKnownProjects || []).forEach(p => {
      if (p.metadata && typeof p.metadata === 'object' && !Array.isArray(p.metadata)) {
        Object.entries(p.metadata).forEach(([k, v]) => {
          if (v === null || v === undefined) return;
          const clean = String(v).trim();
          const set = ensureKey(k);
          if (set && clean) set.add(clean);
        });
      }
    });
    return keyToValues;
  }

  function syncMetadataFilterControls() {
    const keyToValues = collectMetadataOptions();
    const keys = [...keyToValues.keys()].sort((a, b) => a.localeCompare(b));
    if (keys.length === 0) {
      metaKeyWrap.style.display = 'none';
      metaValWrap.style.display = 'none';
      state.metadataKey = '';
      state.metadataValue = '';
      return;
    }
    metaKeyWrap.style.display = 'flex';
    if (state.metadataKey && !keyToValues.has(state.metadataKey)) {
      state.metadataKey = '';
      state.metadataValue = '';
    }
    metaKeyEl.innerHTML = '<option value="">None</option>' +
      keys.map(k => `<option value="${UIUtils.escapeHTML(k)}" ${k === state.metadataKey ? 'selected' : ''}>${UIUtils.escapeHTML(k)}</option>`).join('');

    if (!state.metadataKey) {
      metaValWrap.style.display = 'none';
      state.metadataValue = '';
      return;
    }
    metaValWrap.style.display = 'flex';
    metaValLabel.textContent = state.metadataKey;
    const vals = [...(keyToValues.get(state.metadataKey) || [])].sort((a, b) => a.localeCompare(b));
    metaValEl.innerHTML = '<option value="">All Values</option>' +
      vals.map(v => `<option value="${UIUtils.escapeHTML(v)}" ${v === state.metadataValue ? 'selected' : ''}>${UIUtils.escapeHTML(v)}</option>`).join('') +
      `<option value="__unset__" ${state.metadataValue === '__unset__' ? 'selected' : ''}>(Unset)</option>`;
  }

  function renderProjectPickerList() {
    const q = (projSearchEl.value || '').trim().toLowerCase();
    const visible = state.allKnownProjects.filter(p => {
      if (!q) return true;
      const metaText = p.metadata && typeof p.metadata === 'object'
        ? Object.entries(p.metadata).map(([k, v]) => `${k} ${v}`).join(' ')
        : '';
      return `${p.project_short_id} ${p.project_name} ${p.status} ${metaText}`.toLowerCase().includes(q);
    });
    if (visible.length === 0) {
      projListEl.innerHTML = `<div class="text-secondary" style="padding: 8px; font-size: 0.85rem;">No matching projects.</div>`;
      return;
    }
    projListEl.innerHTML = visible.map(p => {
      const checked = !state.selectedProjectIds || state.selectedProjectIds.has(p.project_short_id);
      const activeMetaVal = state.metadataKey && p.metadata && p.metadata[state.metadataKey]
        ? `${state.metadataKey}: ${p.metadata[state.metadataKey]}`
        : '';
      const metaSuffix = activeMetaVal ? ` · ${activeMetaVal}` : '';
      return `
        <label class="analytics-proj-option">
          <input type="checkbox" class="anl-proj-cb" value="${UIUtils.escapeHTML(p.project_short_id)}" ${checked ? 'checked' : ''}>
          <code>${UIUtils.escapeHTML(p.project_short_id)}</code>
          <span class="analytics-proj-name">${UIUtils.escapeHTML(p.project_name)}</span>
          <span class="storage-tree-inline-meta">${p.unique_strains} strain${p.unique_strains === 1 ? '' : 's'}${UIUtils.escapeHTML(metaSuffix)}</span>
        </label>
      `;
    }).join('');
    projListEl.querySelectorAll('.anl-proj-cb').forEach(cb => {
      cb.addEventListener('change', () => {
        if (!state.selectedProjectIds) {
          state.selectedProjectIds = new Set(state.allKnownProjects.map(p => p.project_short_id));
        }
        if (cb.checked) state.selectedProjectIds.add(cb.value);
        else state.selectedProjectIds.delete(cb.value);
        if (state.selectedProjectIds.size === state.allKnownProjects.length) {
          state.selectedProjectIds = null;
        }
        updateProjectToggleLabel();
      });
    });
  }

  function switchTab(tabName) {
    state.activeTab = tabName;
    ['overview', 'species', 'coverage'].forEach(t => {
      const btn = document.getElementById(`anl-tab-${t}`);
      const view = document.getElementById(`anl-view-${t}`);
      if (btn) btn.classList.toggle('active', t === tabName);
      if (view) view.style.display = t === tabName ? 'block' : 'none';
    });
    if (tabName === 'overview' && $.fn.DataTable.isDataTable('#anl-projects-table')) {
      $('#anl-projects-table').DataTable().columns.adjust().draw();
    } else if (tabName === 'species' && state.data) {
      renderSpeciesSections();
    }
  }

  function renderKpis() {
    const t = state.data.totals;
    const sharedHint = t.shared_strains_across_projects > 0
      ? `<div class="text-secondary" style="font-size: 0.78rem; margin-top: 2px;">${fmtNum(t.shared_strains_across_projects)} shared across projects</div>`
      : '';
    const imgText = t.registered_images !== null && t.registered_images !== undefined
      ? fmtNum(t.registered_images)
      : '—';
    const colImagedText = t.colonies_imaged !== null && t.colonies_imaged !== undefined
      ? fmtNum(t.colonies_imaged)
      : '—';

    document.getElementById('anl-kpi-strip').innerHTML = `
      <div class="info-item">
        <span class="info-key">Unique Strains</span>
        <span class="info-value" style="font-size: 1.3rem; font-weight: 700;">${fmtNum(t.unique_strains)}</span>
        ${sharedHint}
      </div>
      <div class="info-item">
        <span class="info-key">Distinct Species</span>
        <span class="info-value" style="font-size: 1.3rem; font-weight: 700;">${fmtNum(t.distinct_species)}</span>
      </div>
      <div class="info-item">
        <span class="info-key">Projects</span>
        <span class="info-value" style="font-size: 1.3rem; font-weight: 700;">${fmtNum(t.projects_count)}</span>
      </div>
      <div class="info-item">
        <span class="info-key">Source Samples</span>
        <span class="info-value" style="font-size: 1.3rem; font-weight: 700;">${fmtNum(t.source_samples)}</span>
        <div class="text-secondary" style="font-size: 0.78rem; margin-top: 2px;">${fmtNum(t.source_strains)} source strains</div>
      </div>
      <div class="info-item">
        <span class="info-key">Experimental (Colonies)</span>
        <span class="info-value" style="font-size: 1.3rem; font-weight: 700;">${fmtNum(t.experimental_samples)}</span>
        <div class="text-secondary" style="font-size: 0.78rem; margin-top: 2px;">${fmtNum(t.experimental_strains)} plated strains</div>
      </div>
      <div class="info-item">
        <span class="info-key">Plates</span>
        <span class="info-value" style="font-size: 1.3rem; font-weight: 700;">${fmtNum(t.plates_count)}</span>
        <div class="text-secondary" style="font-size: 0.78rem; margin-top: 2px;">${fmtNum(t.occupied_wells_count)} occupied wells</div>
      </div>
      <div class="info-item">
        <span class="info-key">Registered Images</span>
        <span class="info-value" style="font-size: 1.3rem; font-weight: 700;">${imgText}</span>
        <div class="text-secondary" style="font-size: 0.78rem; margin-top: 2px;">Colonies imaged: ${colImagedText}</div>
      </div>
    `;
  }

  function renderGroupsChartAndCards() {
    const groups = activeGroups();
    const labelMode = state.groupBy === 'domain' ? 'Domain' : 'Organism Group';
    document.getElementById('anl-chart-title').textContent = `Unique Strains by ${labelMode}`;
    document.getElementById('anl-group-cards-title').textContent = `${labelMode} Summary`;

    const cardsEl = document.getElementById('anl-group-cards');
    if (groups.length === 0) {
      cardsEl.innerHTML = `<div class="text-secondary">No active strain linkages match the current filters.</div>`;
    } else {
      cardsEl.innerHTML = groups.map(g => {
        const mediaParts = [];
        if (g.registered_images !== null && g.registered_images !== undefined) {
          mediaParts.push(`${fmtNum(g.registered_images)} images`);
        }
        if (g.colonies_imaged !== null && g.colonies_imaged !== undefined) {
          mediaParts.push(`${fmtNum(g.colonies_imaged)} colonies imaged`);
        }
        const mediaLine = mediaParts.length > 0
          ? `<div class="storage-tree-inline-meta" style="margin-top: 3px;">${mediaParts.join(' · ')}</div>`
          : '';
        return `
          <div class="analytics-group-card">
            <div style="display: flex; justify-content: space-between; align-items: baseline; gap: 8px;">
              <strong>${UIUtils.escapeHTML(g.name)}</strong>
              <span style="font-weight: 700; font-size: 1.05rem;">${fmtNum(g.unique_strains)} strains</span>
            </div>
            <div class="storage-tree-inline-meta" style="margin-top: 4px;">
              ${fmtNum(g.distinct_species)} species · ${fmtNum(g.source_samples)} source · ${fmtNum(g.experimental_samples)} exp.
            </div>
            <div class="text-secondary" style="font-size: 0.8rem; margin-top: 3px;">
              Projects: ${g.projects.map(p => UIUtils.escapeHTML(p)).join(', ') || '—'}
            </div>
            ${mediaLine}
          </div>
        `;
      }).join('');
    }

    const canvas = document.getElementById('anl-groups-chart');
    if (state.chartInstance) {
      state.chartInstance.destroy();
      state.chartInstance = null;
    }
    if (canvas && window.Chart) {
      const style = getComputedStyle(document.documentElement);
      const textColor = style.getPropertyValue('--text-primary').trim() || '#e6edf3';
      const secondaryColor = style.getPropertyValue('--text-secondary').trim() || textColor;
      const gridColor = style.getPropertyValue('--border-color').trim() || 'rgba(128,128,128,0.2)';
      state.chartInstance = new Chart(canvas, {
        type: 'bar',
        data: {
          labels: groups.map(g => g.name),
          datasets: [
            {
              label: 'Unique Strains',
              data: groups.map(g => g.unique_strains),
              backgroundColor: 'rgba(56, 139, 253, 0.72)',
              borderColor: '#388bfd',
              borderWidth: 1,
              borderRadius: 4
            },
            {
              label: 'Distinct Species',
              data: groups.map(g => g.distinct_species),
              backgroundColor: 'rgba(46, 160, 67, 0.65)',
              borderColor: '#2ea043',
              borderWidth: 1,
              borderRadius: 4
            }
          ]
        },
        options: {
          indexAxis: 'y',
          responsive: true,
          maintainAspectRatio: false,
          plugins: {
            legend: { labels: { color: textColor } }
          },
          scales: {
            x: {
              beginAtZero: true,
              title: {
                display: true,
                text: 'Count (Unique Strains / Distinct Species)',
                color: secondaryColor,
                font: { size: 12, weight: '600' }
              },
              ticks: { color: textColor, precision: 0 },
              grid: { color: gridColor }
            },
            y: {
              title: {
                display: true,
                text: labelMode,
                color: secondaryColor,
                font: { size: 12, weight: '600' }
              },
              ticks: { color: textColor },
              grid: { display: false }
            }
          }
        }
      });
    }
  }

  function renderProjectsTable() {
    const t = state.data.totals;
    const rows = state.data.by_project || [];
    const overlapNote = document.getElementById('anl-overlap-note');
    if (overlapNote) {
      overlapNote.textContent = t.shared_strains_across_projects > 0
        ? `* ${fmtNum(t.shared_strains_across_projects)} strain(s) appear in multiple selected projects and are counted once in totals.`
        : '';
    }

    const tableEl = $('#anl-projects-table');
    if ($.fn.DataTable.isDataTable('#anl-projects-table')) {
      tableEl.DataTable().destroy();
    }

    tableEl.find('tbody').html(rows.map(p => {
      const imgCell = p.registered_images !== null && p.registered_images !== undefined
        ? `<span title="${UIUtils.escapeHTML(p.primary_media_tool || '')}">${fmtNum(p.registered_images)}</span>`
        : '<span class="text-secondary">—</span>';
      const colCell = p.colonies_imaged !== null && p.colonies_imaged !== undefined
        ? fmtNum(p.colonies_imaged)
        : '<span class="text-secondary">—</span>';
      const metaValRaw = state.metadataKey && p.metadata && p.metadata[state.metadataKey] !== undefined && p.metadata[state.metadataKey] !== null
        ? String(p.metadata[state.metadataKey]).trim()
        : '';
      const metaSubLine = state.metadataKey
        ? `<div class="storage-tree-inline-meta" style="margin-top: 2px;">${UIUtils.escapeHTML(state.metadataKey)}: ${metaValRaw ? UIUtils.escapeHTML(metaValRaw) : '—'}</div>`
        : '';
      return `
        <tr>
          <td>
            <a href="/projects/${p.project_id}?from=analytics" class="id-link anl-spa-link">${UIUtils.escapeHTML(p.project_short_id)}</a>
            <div class="text-secondary" style="font-size: 0.82rem;">${UIUtils.escapeHTML(p.project_name)}</div>
            ${metaSubLine}
          </td>
          <td>${UIUtils.escapeHTML(p.status)}</td>
          <td data-order="${p.unique_strains}"><strong>${fmtNum(p.unique_strains)}</strong></td>
          <td data-order="${p.shared_strains}">${p.shared_strains > 0 ? fmtNum(p.shared_strains) : '<span class="text-secondary">0</span>'}</td>
          <td data-order="${p.distinct_species}">${fmtNum(p.distinct_species)}</td>
          <td data-order="${p.source_samples}">${fmtNum(p.source_samples)}</td>
          <td data-order="${p.experimental_samples}">${fmtNum(p.experimental_samples)}</td>
          <td data-order="${p.plates_count}" title="${fmtNum(p.occupied_wells_count)} occupied wells">${fmtNum(p.plates_count)}</td>
          <td data-order="${p.registered_images ?? -1}">${imgCell}</td>
          <td data-order="${p.colonies_imaged ?? -1}">${colCell}</td>
        </tr>
      `;
    }).join(''));

    tableEl.find('tfoot').html(`
      <tr style="font-weight: 700; border-top: 2px solid var(--border-color);">
        <td>TOTAL (Deduplicated)</td>
        <td>—</td>
        <td>${fmtNum(t.unique_strains)}</td>
        <td>${fmtNum(t.shared_strains_across_projects)}</td>
        <td>${fmtNum(t.distinct_species)}</td>
        <td>${fmtNum(t.source_samples)}</td>
        <td>${fmtNum(t.experimental_samples)}</td>
        <td title="${fmtNum(t.occupied_wells_count)} occupied wells">${fmtNum(t.plates_count)}</td>
        <td>${t.registered_images !== null && t.registered_images !== undefined ? fmtNum(t.registered_images) : '—'}</td>
        <td>${t.colonies_imaged !== null && t.colonies_imaged !== undefined ? fmtNum(t.colonies_imaged) : '—'}</td>
      </tr>
    `);

    tableEl.DataTable({
      pageLength: 25,
      order: [[2, 'desc']],
      dom: '<"top"lBf>rt<"bottom"ip><"clear">',
      buttons: [
        {
          extend: 'colvis',
          text: '⚙️ Columns',
          collectionLayout: 'fixed columns',
          popoverTitle: 'Toggle Columns Visibility'
        }
      ],
      language: { emptyTable: 'No projects match the current filter.' },
      columnDefs: [{ type: 'natural', targets: [0] }]
    });

    tableEl.find('tbody').on('click', '.anl-spa-link', function (e) {
      e.preventDefault();
      const url = new URL(this.href);
      history.pushState({}, '', url.pathname + url.search);
      handleRouting();
    });
  }

  function syncSpeciesGroupDropdown() {
    const groups = activeGroups();
    const names = groups.map(g => g.name);
    if (state.speciesGroupFilter && !names.includes(state.speciesGroupFilter)) {
      state.speciesGroupFilter = '';
    }
    speciesGroupEl.innerHTML = '<option value="">All Groups</option>' +
      names.map(name => `<option value="${UIUtils.escapeHTML(name)}" ${name === state.speciesGroupFilter ? 'selected' : ''}>${UIUtils.escapeHTML(name)}</option>`).join('');
  }

  function renderSpeciesChart(flatEntries, groupColorMap) {
    const card = document.getElementById('anl-species-chart-card');
    const titleEl = document.getElementById('anl-species-chart-title');
    const legendEl = document.getElementById('anl-species-chart-legend');
    const wrapEl = document.getElementById('anl-species-chart-wrap');
    const canvas = document.getElementById('anl-species-chart');

    if (state.speciesChartInstance) {
      state.speciesChartInstance.destroy();
      state.speciesChartInstance = null;
    }
    if (!card || !canvas || !window.Chart) return;

    if (flatEntries.length === 0) {
      card.style.display = 'none';
      return;
    }
    card.style.display = 'block';

    const sorted = flatEntries.slice().sort((a, b) =>
      b.unique_strains - a.unique_strains || a.species.localeCompare(b.species)
    );
    const limit = state.speciesTopN > 0 ? state.speciesTopN : sorted.length;
    const shown = sorted.slice(0, limit);
    const scopeLabel = state.speciesGroupFilter ? state.speciesGroupFilter : 'All Groups';
    titleEl.textContent = shown.length < sorted.length
      ? `Top ${shown.length} of ${sorted.length} Species by Unique Strains (${scopeLabel})`
      : `Species by Unique Strains (${scopeLabel})`;

    const shownGroups = [];
    shown.forEach(item => {
      if (!shownGroups.includes(item.groupName)) shownGroups.push(item.groupName);
    });
    legendEl.innerHTML = shownGroups.map(gName => {
      const col = groupColorMap.get(gName) || GROUP_PALETTE[0];
      return `<span class="analytics-legend-item"><i class="analytics-legend-swatch" style="background:${col.fill}; border-color:${col.border};"></i>${UIUtils.escapeHTML(gName)}</span>`;
    }).join('');

    const heightPx = Math.max(220, Math.min(620, shown.length * 26 + 80));
    wrapEl.style.height = `${heightPx}px`;

    const style = getComputedStyle(document.documentElement);
    const textColor = style.getPropertyValue('--text-primary').trim() || '#e6edf3';
    const secondaryColor = style.getPropertyValue('--text-secondary').trim() || textColor;
    const gridColor = style.getPropertyValue('--border-color').trim() || 'rgba(128,128,128,0.2)';

    const xScale = state.speciesLogScale
      ? {
          type: 'logarithmic',
          min: 1,
          title: {
            display: true,
            text: 'Unique Strains (log scale)',
            color: secondaryColor,
            font: { size: 12, weight: '600' }
          },
          ticks: {
            color: textColor,
            callback: (val) => {
              const n = Number(val);
              if (!Number.isFinite(n)) return '';
              const log10 = Math.log10(n);
              const frac = Math.abs(log10 - Math.round(log10));
              if (frac < 1e-6 || n === 2 || n === 5 || n === 20 || n === 50 || n === 200 || n === 500) {
                return n.toLocaleString();
              }
              return '';
            }
          },
          grid: { color: gridColor }
        }
      : {
          beginAtZero: true,
          title: {
            display: true,
            text: 'Unique Strains',
            color: secondaryColor,
            font: { size: 12, weight: '600' }
          },
          ticks: { color: textColor, precision: 0 },
          grid: { color: gridColor }
        };

    state.speciesChartInstance = new Chart(canvas, {
      type: 'bar',
      data: {
        labels: shown.map(item => item.species),
        datasets: [
          {
            label: 'Unique Strains',
            data: shown.map(item => item.unique_strains),
            backgroundColor: shown.map(item => (groupColorMap.get(item.groupName) || GROUP_PALETTE[0]).fill),
            borderColor: shown.map(item => (groupColorMap.get(item.groupName) || GROUP_PALETTE[0]).border),
            borderWidth: 1,
            borderRadius: 4
          }
        ]
      },
      options: {
        indexAxis: 'y',
        responsive: true,
        maintainAspectRatio: false,
        plugins: {
          legend: { display: false },
          tooltip: {
            callbacks: {
              afterLabel: (ctx) => {
                const item = shown[ctx.dataIndex];
                if (!item) return [];
                const extra = [
                  `Group: ${item.groupName}`,
                  `Samples: ${fmtNum(item.source_samples)} source · ${fmtNum(item.experimental_samples)} exp.`
                ];
                if (item.projects && item.projects.length > 0) {
                  extra.push(`Projects: ${item.projects.join(', ')}`);
                }
                return extra;
              }
            }
          }
        },
        scales: {
          x: xScale,
          y: {
            title: {
              display: true,
              text: 'Species',
              color: secondaryColor,
              font: { size: 12, weight: '600' }
            },
            ticks: { color: textColor, autoSkip: false },
            grid: { display: false }
          }
        }
      }
    });
  }

  function renderSpeciesSections() {
    syncSpeciesGroupDropdown();
    const groups = activeGroups();
    const groupColorMap = new Map();
    groups.forEach((g, idx) => {
      groupColorMap.set(g.name, GROUP_PALETTE[idx % GROUP_PALETTE.length]);
    });

    const visibleGroups = state.speciesGroupFilter
      ? groups.filter(g => g.name === state.speciesGroupFilter)
      : groups;
    const q = (speciesSearchEl.value || '').trim().toLowerCase();
    const container = document.getElementById('anl-species-sections');
    const countLabel = document.getElementById('anl-species-count-label');
    const hasAnyColoniesImaged = visibleGroups.some(g =>
      (g.species_breakdown || []).some(s => s.colonies_imaged !== null && s.colonies_imaged !== undefined)
    );

    const flatForChart = [];
    let totalSpeciesRows = 0;
    const sectionsHtml = visibleGroups.map(g => {
      const filteredSp = (g.species_breakdown || []).filter(sp => {
        if (!q) return true;
        return `${g.name} ${sp.species} ${sp.domain} ${sp.organism_group} ${sp.projects.join(' ')}`.toLowerCase().includes(q);
      });
      if (filteredSp.length === 0) return '';
      filteredSp.forEach(sp => flatForChart.push({ ...sp, groupName: g.name }));
      totalSpeciesRows += filteredSp.length;
      const projMap = new Map((state.data.by_project || []).map(p => [p.project_short_id, p.project_id]));
      const groupTotalStrains = q
        ? filteredSp.reduce((acc, s) => acc + s.unique_strains, 0)
        : g.unique_strains;

      return `
        <div class="card" style="padding: 1rem 1.15rem; margin-bottom: 1rem;">
          <div style="display: flex; justify-content: space-between; align-items: baseline; flex-wrap: wrap; gap: 8px; margin-bottom: 0.75rem;">
            <h3 style="margin: 0;">${UIUtils.escapeHTML(g.name)} (${fmtNum(groupTotalStrains)} Strain${groupTotalStrains === 1 ? '' : 's'})</h3>
            <span class="storage-tree-inline-meta">${filteredSp.length} species · ${fmtNum(g.source_samples)} source · ${fmtNum(g.experimental_samples)} exp.</span>
          </div>
          <div style="overflow-x: auto;">
            <table class="analytics-species-table">
              <thead>
                <tr>
                  <th>Species</th>
                  <th>Projects</th>
                  <th style="text-align: right;">Unique Strains</th>
                  <th style="text-align: right;">Source Samples</th>
                  <th style="text-align: right;">Exp. Samples</th>
                  ${hasAnyColoniesImaged ? '<th style="text-align: right;">Colonies Imaged</th>' : ''}
                </tr>
              </thead>
              <tbody>
                ${filteredSp.map(sp => {
                  const projLinks = sp.projects.map(sid => {
                    const pid = projMap.get(sid);
                    if (pid) {
                      return `<a href="/projects/${pid}?from=analytics" class="id-link anl-spa-link">${UIUtils.escapeHTML(sid)}</a>`;
                    }
                    return `<code>${UIUtils.escapeHTML(sid)}</code>`;
                  }).join(', ');
                  return `
                    <tr>
                      <td>${UIUtils.escapeHTML(sp.species)}</td>
                      <td>${projLinks || '<span class="text-secondary">—</span>'}</td>
                      <td style="text-align: right; font-weight: 600;">${fmtNum(sp.unique_strains)}</td>
                      <td style="text-align: right;">${fmtNum(sp.source_samples)}</td>
                      <td style="text-align: right;">${fmtNum(sp.experimental_samples)}</td>
                      ${hasAnyColoniesImaged ? `<td style="text-align: right;">${sp.colonies_imaged !== null && sp.colonies_imaged !== undefined ? fmtNum(sp.colonies_imaged) : '—'}</td>` : ''}
                    </tr>
                  `;
                }).join('')}
              </tbody>
              <tfoot>
                <tr>
                  <td><strong>TOTAL</strong></td>
                  <td></td>
                  <td style="text-align: right;"><strong>${fmtNum(groupTotalStrains)}</strong></td>
                  <td style="text-align: right;"><strong>${fmtNum(filteredSp.reduce((a, s) => a + s.source_samples, 0))}</strong></td>
                  <td style="text-align: right;"><strong>${fmtNum(filteredSp.reduce((a, s) => a + s.experimental_samples, 0))}</strong></td>
                  ${hasAnyColoniesImaged ? `<td style="text-align: right;"><strong>${g.colonies_imaged !== null && g.colonies_imaged !== undefined ? fmtNum(g.colonies_imaged) : '—'}</strong></td>` : ''}
                </tr>
              </tfoot>
            </table>
          </div>
        </div>
      `;
    }).filter(Boolean).join('');

    renderSpeciesChart(flatForChart, groupColorMap);
    countLabel.textContent = `${totalSpeciesRows} species row${totalSpeciesRows === 1 ? '' : 's'}`;
    container.innerHTML = sectionsHtml || `<div class="card" style="padding: 1.5rem;"><span class="text-secondary">No species entries match your filter.</span></div>`;
    container.querySelectorAll('.anl-spa-link').forEach(link => {
      link.addEventListener('click', (e) => {
        e.preventDefault();
        const url = new URL(link.href);
        history.pushState({}, '', url.pathname + url.search);
        handleRouting();
      });
    });
  }

  function renderCoverageTab() {
    const c = state.data.coverage;
    const pctLinked = c.total_catalog_strains > 0
      ? Math.round((c.linked_strains / c.total_catalog_strains) * 100)
      : 0;
    document.getElementById('anl-coverage-content').innerHTML = `
      <div class="info-grid">
        <div class="info-item">
          <span class="info-key">Total Catalog Strains</span>
          <span class="info-value" style="font-size: 1.25rem; font-weight: 700;">${fmtNum(c.total_catalog_strains)}</span>
        </div>
        <div class="info-item">
          <span class="info-key">Linked in Selected Scope</span>
          <span class="info-value" style="font-size: 1.25rem; font-weight: 700;">${fmtNum(c.linked_strains)} (${pctLinked}%)</span>
        </div>
        <div class="info-item">
          <span class="info-key">Unlinked Catalog Strains</span>
          <span class="info-value" style="font-size: 1.25rem; font-weight: 700;">${fmtNum(c.unlinked_catalog_strains)}</span>
        </div>
        <div class="info-item">
          <span class="info-key">Strains Missing Domain</span>
          <span class="info-value" style="font-size: 1.25rem; font-weight: 700; ${c.strains_missing_domain > 0 ? 'color: #d29922;' : ''}">${fmtNum(c.strains_missing_domain)}</span>
        </div>
        <div class="info-item">
          <span class="info-key">Strains Missing Species</span>
          <span class="info-value" style="font-size: 1.25rem; font-weight: 700; ${c.strains_missing_species > 0 ? 'color: #d29922;' : ''}">${fmtNum(c.strains_missing_species)}</span>
        </div>
        <div class="info-item">
          <span class="info-key">Samples Without Strain/Community</span>
          <span class="info-value" style="font-size: 1.25rem; font-weight: 700; ${c.samples_without_strain > 0 ? 'color: #d29922;' : ''}">${fmtNum(c.samples_without_strain)}</span>
        </div>
      </div>
      <div class="card" style="margin-top: 1rem; padding: 1rem 1.2rem; display: flex; justify-content: space-between; align-items: center; flex-wrap: wrap; gap: 12px;">
        <div class="text-secondary" style="font-size: 0.9rem;">
          Need to assign <code>domain</code> or <code>taxonomic_group</code> values to existing strains? Use the Bulk Update CSV workflow on the Strains page.
        </div>
        <a href="/strains" class="button secondary-button anl-coverage-strains-link">Open Strains Catalog ↗</a>
      </div>
    `;
    const link = document.querySelector('.anl-coverage-strains-link');
    if (link) {
      link.addEventListener('click', (e) => {
        e.preventDefault();
        history.pushState({}, '', '/strains');
        handleRouting();
      });
    }
  }

  function buildMarkdownReport() {
    if (!state.data) return '';
    const t = state.data.totals;
    const groups = activeGroups();
    const projects = state.data.by_project || [];
    const lines = [];

    lines.push('### Project Summary');
    lines.push('');
    if (state.metadataKey && state.metadataValue) {
      const valLabel = state.metadataValue === '__unset__' ? '(Unset)' : state.metadataValue;
      lines.push(`_Filter: ${state.metadataKey} = ${valLabel}_`);
      lines.push('');
    }
    const hasImages = t.registered_images !== null && t.registered_images !== undefined;
    if (hasImages) {
      lines.push('| Project | Unique Strains | Shared | Species | Source | Experimental | Plates | Images | Colonies Imaged |');
      lines.push('|:--------|---------------:|-------:|--------:|-------:|-------------:|-------:|-------:|----------------:|');
    } else {
      lines.push('| Project | Unique Strains | Shared | Species | Source | Experimental | Plates |');
      lines.push('|:--------|---------------:|-------:|--------:|-------:|-------------:|-------:|');
    }
    projects.forEach(p => {
      if (hasImages) {
        lines.push(`| ${p.project_short_id} | ${p.unique_strains} | ${p.shared_strains} | ${p.distinct_species} | ${p.source_samples} | ${p.experimental_samples} | ${p.plates_count} | ${p.registered_images ?? '—'} | ${p.colonies_imaged ?? '—'} |`);
      } else {
        lines.push(`| ${p.project_short_id} | ${p.unique_strains} | ${p.shared_strains} | ${p.distinct_species} | ${p.source_samples} | ${p.experimental_samples} | ${p.plates_count} |`);
      }
    });
    if (hasImages) {
      lines.push(`| **TOTAL (Deduplicated)** | **${t.unique_strains}** | **${t.shared_strains_across_projects}** | **${t.distinct_species}** | **${t.source_samples}** | **${t.experimental_samples}** | **${t.plates_count}** | **${t.registered_images ?? '—'}** | **${t.colonies_imaged ?? '—'}** |`);
    } else {
      lines.push(`| **TOTAL (Deduplicated)** | **${t.unique_strains}** | **${t.shared_strains_across_projects}** | **${t.distinct_species}** | **${t.source_samples}** | **${t.experimental_samples}** | **${t.plates_count}** |`);
    }
    if (t.shared_strains_across_projects > 0) {
      lines.push('');
      lines.push(`* ${t.shared_strains_across_projects} strain(s) appear in multiple selected projects and are not double counted in the total.`);
    }

    lines.push('');
    lines.push('### High-Level Summary');
    lines.push('');
    groups.forEach(g => {
      const mediaBit = g.colonies_imaged !== null && g.colonies_imaged !== undefined
        ? ` | ${fmtNum(g.colonies_imaged)} colonies imaged (${fmtNum(g.registered_images)} images)`
        : ` | ${fmtNum(g.source_samples)} source samples, ${fmtNum(g.experimental_samples)} experimental`;
      lines.push(`* **${g.name}:** ${fmtNum(g.unique_strains)} strains${mediaBit}`);
      if (g.projects.length > 0) {
        lines.push(`  - Projects represented: ${g.projects.join(', ')}`);
      }
    });

    groups.forEach(g => {
      lines.push('');
      lines.push(`### ${g.name} (${fmtNum(g.unique_strains)} Strains)`);
      lines.push('');
      lines.push('| Species | Project | Strains |');
      lines.push('|:--------|:--------|--------:|');
      (g.species_breakdown || []).forEach(sp => {
        lines.push(`| ${sp.species} | ${sp.projects.join(', ')} | ${sp.unique_strains} |`);
      });
      lines.push(`| **TOTAL** | | **${g.unique_strains}** |`);
    });

    return lines.join('\n');
  }

  function syncMediaToolDropdown() {
    const tools = new Set();
    (state.data.by_project || []).forEach(p => {
      (p.canonical_runs || []).forEach(r => {
        if (r.images_count > 0) tools.add(r.tool_name);
      });
    });
    if (tools.size >= 2) {
      mediaToolWrap.style.display = 'flex';
      const sorted = [...tools].sort();
      mediaToolEl.innerHTML = '<option value="">Auto (Prefer Raw Imager)</option>' +
        sorted.map(t => `<option value="${UIUtils.escapeHTML(t)}" ${t === state.mediaTool ? 'selected' : ''}>${UIUtils.escapeHTML(t)}</option>`).join('');
    } else if (!state.mediaTool) {
      mediaToolWrap.style.display = 'none';
    }
  }

  function renderAll() {
    if (!state.data) return;
    syncMediaToolDropdown();
    renderKpis();
    renderGroupsChartAndCards();
    renderProjectsTable();
    renderSpeciesSections();
    renderCoverageTab();
  }

  async function fetchAndRender(refreshProjectCatalog) {
    try {
      const data = await ApiUtils.request(`/api/v1/analytics/strains-summary${buildQueryParams()}`);
      state.data = data;
      if (refreshProjectCatalog || state.allKnownProjects.length === 0) {
        state.allKnownProjects = (data.by_project || []).slice();
        syncMetadataFilterControls();
        renderProjectPickerList();
      }
      updateProjectToggleLabel();
      renderAll();
    } catch (e) {
      UIUtils.handleError(e, 'Failed to load analytics summary.');
    }
  }

  // Wire controls
  document.getElementById('anl-tab-overview').addEventListener('click', () => switchTab('overview'));
  document.getElementById('anl-tab-species').addEventListener('click', () => switchTab('species'));
  document.getElementById('anl-tab-coverage').addEventListener('click', () => switchTab('coverage'));

  groupByEl.addEventListener('change', () => {
    state.groupBy = groupByEl.value;
    renderGroupsChartAndCards();
    renderSpeciesSections();
  });

  categoryEl.addEventListener('change', () => {
    state.category = categoryEl.value;
    fetchAndRender(false);
  });

  metaKeyEl.addEventListener('change', () => {
    const hadFilter = Boolean(state.metadataKey && state.metadataValue);
    state.metadataKey = metaKeyEl.value;
    state.metadataValue = '';
    syncMetadataFilterControls();
    renderProjectPickerList();
    if (hadFilter) {
      fetchAndRender(false);
    } else if (state.data) {
      renderProjectsTable();
    }
  });

  metaValEl.addEventListener('change', () => {
    state.metadataValue = metaValEl.value;
    fetchAndRender(false);
  });

  mediaToolEl.addEventListener('change', () => {
    state.mediaTool = mediaToolEl.value;
    fetchAndRender(false);
  });

  includeArchEl.addEventListener('change', () => {
    state.includeArchived = includeArchEl.checked;
    state.selectedProjectIds = null;
    state.metadataValue = '';
    syncMetadataFilterControls();
    fetchAndRender(true);
  });

  projToggleBtn.addEventListener('click', () => {
    const isOpen = projDrawer.style.display !== 'none';
    projDrawer.style.display = isOpen ? 'none' : 'block';
    if (!isOpen) renderProjectPickerList();
  });

  projSearchEl.addEventListener('input', renderProjectPickerList);
  document.getElementById('anl-proj-select-all').addEventListener('click', () => {
    state.selectedProjectIds = null;
    updateProjectToggleLabel();
    renderProjectPickerList();
  });
  document.getElementById('anl-proj-select-with-strains').addEventListener('click', () => {
    const withStrains = state.allKnownProjects
      .filter(p => p.unique_strains > 0)
      .map(p => p.project_short_id);
    state.selectedProjectIds = withStrains.length === state.allKnownProjects.length
      ? null
      : new Set(withStrains);
    updateProjectToggleLabel();
    renderProjectPickerList();
  });
  document.getElementById('anl-proj-clear').addEventListener('click', () => {
    state.selectedProjectIds = new Set();
    updateProjectToggleLabel();
    renderProjectPickerList();
  });
  document.getElementById('anl-proj-apply').addEventListener('click', () => {
    if (state.selectedProjectIds && state.selectedProjectIds.size === 0) {
      UIUtils.showToast('Select at least one project (or click All).', 'warning');
      return;
    }
    projDrawer.style.display = 'none';
    fetchAndRender(false);
  });

  speciesSearchEl.addEventListener('input', renderSpeciesSections);
  speciesGroupEl.addEventListener('change', () => {
    state.speciesGroupFilter = speciesGroupEl.value;
    renderSpeciesSections();
  });
  speciesTopNEl.addEventListener('change', () => {
    state.speciesTopN = parseInt(speciesTopNEl.value, 10) || 0;
    renderSpeciesSections();
  });
  speciesLogEl.addEventListener('change', () => {
    state.speciesLogScale = speciesLogEl.checked;
    renderSpeciesSections();
  });

  document.getElementById('anl-btn-copy-md').addEventListener('click', async () => {
    const md = buildMarkdownReport();
    if (!md) return;
    try {
      await navigator.clipboard.writeText(md);
      UIUtils.showToast('Markdown summary copied to clipboard.', 'success');
    } catch (_err) {
      UIUtils.showToast('Clipboard access failed — check browser permissions.', 'error');
    }
  });

  document.getElementById('anl-btn-export-csv').addEventListener('click', () => {
    window.location.href = `/api/v1/analytics/strains-summary${buildQueryParams('csv')}`;
  });

  try {
    const tmpl = await ApiUtils.request('/api/v1/settings/project_metadata_template');
    if (Array.isArray(tmpl)) state.metadataTemplate = tmpl;
  } catch (_e) {
    state.metadataTemplate = [];
  }

  await fetchAndRender(true);
}

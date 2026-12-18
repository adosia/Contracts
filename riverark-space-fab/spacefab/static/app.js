(function () {
  'use strict';

  var COLORS = [
    { id: 'black', name: 'Matte Black', hex: '#27272a' },
    { id: 'white', name: 'White', hex: '#f4f4f5' },
    { id: 'gray', name: 'Charcoal Gray', hex: '#6b7280' },
    { id: 'red', name: 'Crimson Red', hex: '#dc2626' },
    { id: 'orange', name: 'Safety Orange', hex: '#f97316' },
    { id: 'blue', name: 'Royal Blue', hex: '#2563eb' },
    { id: 'green', name: 'Forest Green', hex: '#2f6f4e' },
    { id: 'tan', name: 'Warm Tan', hex: '#c2a378' },
  ];

  var ALL_MATERIALS = ['PLA', 'PETG', 'ABS', 'ASA', 'TPU'];
  var COLOR_PALETTE_CYCLE = ['#f97316', '#3b82f6', '#65a30d', '#71717a', '#e4e4e7', '#3f3f46'];
  var THUMB_CACHE = {};
  var WEBGL_THUMB_QUEUE = [];
  var WEBGL_THUMB_BUSY = false;
  var PAGE_SIZE = 24;

  var state = {
    mode: 'buyer',           // 'buyer' | 'operator'
    activeTab: 'marketplace',
    items: [],               // Current page items
    stripItems: [],          // Top featured items for Studio horizontal strip
    selectedItemObj: null,   // Full currently-selected item object in Studio
    categories: [],
    categoryCounts: {},
    catalogTotalCount: 0,
    catalogKitsCount: 0,
    catalogSinglesCount: 0,
    filteredTotalCount: 0,
    page: 1,
    totalPages: 1,
    printers: [],
    orders: [],
    attestations: [],
    searchQuery: '',
    categoryFilter: 'all',
    typeFilter: 'all',
    verificationFilter: 'all',
    sortBy: 'featured',
    maxPrice: '',
    maxHours: '',
    selectedKey: null,
    activePartIndex: -1,
    material: 'PETG',
    color: COLORS[0],
    layerHeight: '0.20',
    infillPct: 20,
    supports: false,
    shippingMethod: 'usps_ground',
    buyerRegion: 'US',
    quantity: 1,
    selectedPrinterId: 'auto',
    cart: loadCartFromStorage(),
    activeOrder: null,
    activeOrderResp: null,
    activePayRail: 'card', // Mainstream card first + prominent Bitcoin/riverArk savings callout
    pollTimer: null,
    tickTimer: null,
    quoteEndsAtMs: 0,
    quoteTotalSec: 60,
    designerMode: 'single',  // 'single' | 'kit'
    designerFiles: [],       // [{ file, base64, preflight, name, quantity, role }]
    designerIconUrl: '',
    authUser: null,
    authProviders: { google_live: false, smtp_live: false },
    authIntendedRole: 'buyer',
    operatorPrinters: [],
    sortStrategy: 'best_value', // 'best_value' | 'cheapest' | 'fastest'
    poolOrders: [],
  };

  function loadCartFromStorage() {
    try {
      var raw = localStorage.getItem('adosia_spacefab_cart');
      var parsed = raw ? JSON.parse(raw) : [];
      return Array.isArray(parsed) ? parsed : [];
    } catch (_) {
      return [];
    }
  }

  function saveCart() {
    try { localStorage.setItem('adosia_spacefab_cart', JSON.stringify(state.cart)); } catch (_) {}
    renderCartBadge();
  }

  var viewer = new window.AdosiaSTLViewer(document.getElementById('stlCanvas'));
  viewer.setColor(state.color.hex);
  viewer.onSpinChange = function (isSpinning) {
    document.getElementById('btnSpin').classList.toggle('active', isSpinning);
  };

  function toast(text, kind) {
    var el = document.getElementById('toast');
    el.textContent = text;
    el.className = 'toast show ' + (kind === 'err' ? 'err' : 'ok');
    clearTimeout(el._t);
    el._t = setTimeout(function () { el.className = 'toast'; }, 4800);
  }

  async function api(path, opts) {
    var options = Object.assign({}, opts || {});
    var tok = localStorage.getItem('adosia_operator_token') || '';
    if (tok) {
      options.headers = Object.assign({ 'X-Operator-Token': tok }, options.headers || {});
    }
    var res = await fetch(path, options);
    var json = await res.json().catch(function () { return {}; });
    if (!res.ok) throw new Error(json.error || ('HTTP ' + res.status));
    return json;
  }

  function escapeHtml(s) {
    return String(s || '')
      .replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;').replace(/"/g, '&quot;');
  }

  function itemKey(item) {
    return item.item_type + ':' + item.model_id;
  }

  function round2(n) { return Math.round(n * 100) / 100; }

  function currentItem() {
    var found =
      state.items.find(function (x) { return itemKey(x) === state.selectedKey; }) ||
      state.stripItems.find(function (x) { return itemKey(x) === state.selectedKey; });
    if (found) {
      state.selectedItemObj = found;
      return found;
    }
    if (state.selectedItemObj && itemKey(state.selectedItemObj) === state.selectedKey) {
      return state.selectedItemObj;
    }
    return state.items[0] || state.stripItems[0] || null;
  }

  // ---------------------------------------------------------------------------
  // Mode & Tab Navigation (Buyer Storefront + Designer Studio vs Operator Portal)
  // ---------------------------------------------------------------------------

  function hasAdminToken() {
    try { return Boolean((localStorage.getItem('adosia_operator_token') || '').trim()); } catch (_) { return false; }
  }

  function isOperatorUnlocked() {
    if (hasAdminToken()) return true;
    var u = state.authUser;
    return Boolean(u && Array.isArray(u.roles) && u.roles.indexOf('operator') !== -1);
  }

  function isDesignerUnlocked() {
    if (hasAdminToken()) return true;
    return Boolean(state.authUser);
  }

  function switchTab(tabId) {
    if (tabId === 'custom-stl') {
      switchTab('studio');
      var stlInp = document.getElementById('stlFileInput');
      if (stlInp) stlInp.click();
      return;
    }
    state.activeTab = tabId;
    var isOp = (tabId === 'orders' || tabId === 'fleet');
    var opOpen = isOperatorUnlocked();
    state.mode = isOp ? 'operator' : 'buyer';

    document.getElementById('buyerNav').style.display = isOp ? 'none' : 'flex';
    document.getElementById('operatorNav').style.display = (isOp && opOpen) ? 'flex' : 'none';
    var modeBtn = document.getElementById('btnModeToggle');
    if (modeBtn) {
      modeBtn.textContent = isOp ? '← Back to Marketplace' : 'For Makers';
      modeBtn.classList.toggle('is-operator', isOp);
    }

    // Keep Marketplace highlighted when viewing a product detail page (#tab-studio)
    var navHighlight = tabId === 'studio' ? 'marketplace' : tabId;
    document.querySelectorAll('.tab-btn').forEach(function (b) {
      b.classList.toggle('active', b.dataset.tab === navHighlight);
    });
    document.querySelectorAll('.tab-panel').forEach(function (p) {
      p.classList.toggle('active', p.id === 'tab-' + tabId);
    });

    if (typeof renderPortalAuthGates === 'function') renderPortalAuthGates();

    if (tabId === 'orders' && opOpen) loadOrdersAndAttestations();
    if (tabId === 'fleet' && opOpen) loadPrinters();
    if (tabId === 'designer' && isDesignerUnlocked()) loadDesignerEarnings();
    if (tabId === 'studio') {
      renderCatalogStrip();
      renderSelectedItem(true);
      setTimeout(function () { viewer.render(); }, 30);
    }
  }

  document.querySelectorAll('.tab-btn').forEach(function (btn) {
    btn.addEventListener('click', function () { switchTab(btn.dataset.tab); });
  });
  document.getElementById('btnModeToggle').addEventListener('click', function () {
    switchTab(state.mode === 'buyer' ? 'orders' : 'marketplace');
  });
  var btnFooterOp = document.getElementById('btnFooterOperator');
  if (btnFooterOp) {
    btnFooterOp.addEventListener('click', function () {
      switchTab('orders');
      window.scrollTo({ top: 0, behavior: 'smooth' });
    });
  }
  document.getElementById('brandHome').addEventListener('click', function () { switchTab('marketplace'); });
  document.getElementById('brandHome').addEventListener('keydown', function (e) {
    if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); switchTab('marketplace'); }
  });
  document.getElementById('btnBackToMarket').addEventListener('click', function () { switchTab('marketplace'); });
  document.getElementById('btnRelatedBrowseAll').addEventListener('click', function () {
    switchTab('marketplace');
    window.scrollTo({ top: 0, behavior: 'smooth' });
  });
  var btnHeroSt = document.getElementById('btnHeroStudio');
  if (btnHeroSt) btnHeroSt.addEventListener('click', function () { switchTab('studio'); });
  var btnHeroPub = document.getElementById('btnHeroPublish');
  if (btnHeroPub) btnHeroPub.addEventListener('click', function () { switchTab('designer'); });
  document.getElementById('btnHeroUpload').addEventListener('click', function () {
    document.getElementById('stlFileInput').click();
  });

  function resetAllMarketFilters() {
    state.searchQuery = '';
    state.categoryFilter = 'all';
    state.typeFilter = 'all';
    state.verificationFilter = 'all';
    state.sortBy = 'featured';
    state.maxPrice = '';
    state.maxHours = '';
    state.page = 1;
    document.getElementById('marketSearch').value = '';
    document.getElementById('marketCategorySelect').value = 'all';
    document.getElementById('marketVerification').value = 'all';
    document.getElementById('marketSort').value = 'featured';
    document.getElementById('marketMaxPrice').value = '';
    document.getElementById('marketMaxHours').value = '';
    syncSearchChrome();
    loadCatalog();
  }

  document.getElementById('btnResetFilters').addEventListener('click', resetAllMarketFilters);

  document.getElementById('btnClearSearch').addEventListener('click', function () {
    state.searchQuery = '';
    state.page = 1;
    var inp = document.getElementById('marketSearch');
    inp.value = '';
    inp.focus();
    syncSearchChrome();
    loadCatalog();
  });

  document.getElementById('btnToggleFilters').addEventListener('click', function () {
    var drawer = document.getElementById('filterDrawer');
    var btn = document.getElementById('btnToggleFilters');
    var open = drawer.style.display === 'none';
    drawer.style.display = open ? 'block' : 'none';
    btn.classList.toggle('open', open);
    btn.setAttribute('aria-expanded', open ? 'true' : 'false');
  });

  document.getElementById('btnToggleVerifyInfo').addEventListener('click', function () {
    var panel = document.getElementById('verifyExplainerPanel');
    var btn = document.getElementById('btnToggleVerifyInfo');
    var open = panel.style.display === 'none';
    panel.style.display = open ? 'block' : 'none';
    btn.setAttribute('aria-expanded', open ? 'true' : 'false');
  });
  document.getElementById('btnCloseVerifyInfo').addEventListener('click', function () {
    document.getElementById('verifyExplainerPanel').style.display = 'none';
    document.getElementById('btnToggleVerifyInfo').setAttribute('aria-expanded', 'false');
  });

  function syncBuyerRegion(val) {
    state.buyerRegion = val || 'US';
    var cSel = document.getElementById('cartRegionSelect');
    var coSel = document.getElementById('checkoutRegionSelect');
    if (cSel && cSel.value !== state.buyerRegion) cSel.value = state.buyerRegion;
    if (coSel && coSel.value !== state.buyerRegion) coSel.value = state.buyerRegion;
  }
  document.getElementById('cartRegionSelect').addEventListener('change', function (e) {
    syncBuyerRegion(e.target.value);
    renderCartDrawer();
  });
  document.getElementById('checkoutRegionSelect').addEventListener('change', function (e) {
    syncBuyerRegion(e.target.value);
    renderPrinterSelector();
    refreshShippingStepSummary();
  });

  document.querySelectorAll('#marketTypeSeg .type-seg-btn').forEach(function (btn) {
    btn.addEventListener('click', function () {
      var nextType = btn.dataset.type || 'all';
      if (state.typeFilter !== nextType) {
        state.typeFilter = nextType;
        // Kit and single-part category taxonomies differ; reset category so switching type never lands on 0 items
        state.categoryFilter = 'all';
        var catSel = document.getElementById('marketCategorySelect');
        if (catSel) catSel.value = 'all';
      }
      state.page = 1;
      syncSearchChrome();
      loadCatalog();
    });
  });

  // Below-the-fold Product Detail Tabs
  document.querySelectorAll('.pdp-tab-btn').forEach(function (btn) {
    btn.addEventListener('click', function () {
      var target = btn.dataset.pdptab;
      document.querySelectorAll('.pdp-tab-btn').forEach(function (b) {
        b.classList.toggle('active', b === btn);
      });
      document.querySelectorAll('.pdp-tab-panel').forEach(function (p) {
        p.classList.toggle('active', p.id === 'pdpPanel-' + target);
      });
    });
  });

  function syncSearchChrome() {
    var hasText = Boolean(state.searchQuery.trim());
    var clr = document.getElementById('btnClearSearch');
    var kbd = document.getElementById('searchKbdHint');
    if (clr) clr.style.display = hasText ? 'grid' : 'none';
    if (kbd) kbd.style.display = hasText ? 'none' : 'inline-block';

    document.querySelectorAll('#marketTypeSeg .type-seg-btn').forEach(function (b) {
      b.classList.toggle('active', b.dataset.type === state.typeFilter);
    });

    var advCount = 0;
    if (state.categoryFilter !== 'all') advCount++;
    if (state.verificationFilter !== 'all') advCount++;
    if (state.maxPrice) advCount++;
    if (state.maxHours) advCount++;

    var badge = document.getElementById('filterCountBadge');
    var toggleBtn = document.getElementById('btnToggleFilters');
    if (badge) {
      badge.textContent = String(advCount);
      badge.style.display = advCount > 0 ? 'inline-block' : 'none';
    }
    if (toggleBtn) toggleBtn.classList.toggle('has-active', advCount > 0);

    var tagsWrap = document.getElementById('activeFilterTags');
    if (tagsWrap) {
      var tags = [];
      if (state.categoryFilter !== 'all') tags.push({ key: 'cat', label: state.categoryFilter });
      if (state.verificationFilter !== 'all') {
        var verLabels = {
          tested: 'Print-Tested & Verified',
          verified: 'Verified Fit',
          print_tested: 'Print-Tested',
          beta: 'CAD-Checked Beta',
          quarantined: 'Quarantined',
        };
        tags.push({ key: 'ver', label: verLabels[state.verificationFilter] || state.verificationFilter });
      }
      if (state.maxPrice) tags.push({ key: 'price', label: 'Under $' + state.maxPrice });
      if (state.maxHours) tags.push({ key: 'hours', label: '≤ ' + state.maxHours + ' hrs' });
      tagsWrap.innerHTML = tags.map(function (t) {
        return '<span class="active-tag">' + escapeHtml(t.label) + '<button type="button" data-rmtag="' + t.key + '" aria-label="Remove filter">&times;</button></span>';
      }).join('');
      tagsWrap.querySelectorAll('[data-rmtag]').forEach(function (b) {
        b.addEventListener('click', function () {
          var k = b.dataset.rmtag;
          if (k === 'cat') { state.categoryFilter = 'all'; document.getElementById('marketCategorySelect').value = 'all'; }
          if (k === 'ver') { state.verificationFilter = 'all'; document.getElementById('marketVerification').value = 'all'; }
          if (k === 'price') { state.maxPrice = ''; document.getElementById('marketMaxPrice').value = ''; }
          if (k === 'hours') { state.maxHours = ''; document.getElementById('marketMaxHours').value = ''; }
          state.page = 1;
          syncSearchChrome();
          loadCatalog();
        });
      });
    }
  }

  document.addEventListener('keydown', function (e) {
    var tag = (e.target && e.target.tagName || '').toLowerCase();
    if (e.key === '/' && tag !== 'input' && tag !== 'textarea' && tag !== 'select') {
      e.preventDefault();
      if (state.activeTab !== 'marketplace') switchTab('marketplace');
      var inp = document.getElementById('marketSearch');
      if (inp) { inp.focus(); inp.select(); }
    } else if (e.key === 'Escape') {
      document.getElementById('cartDrawerBackdrop').classList.remove('open');
      if (document.getElementById('checkoutModal').classList.contains('open')) {
        closeCheckoutModal();
      }
    }
  });

  // ---------------------------------------------------------------------------
  // Marketplace Search, Filters, Pagination & Instant PNG / WebGL Thumbnails
  // ---------------------------------------------------------------------------

  var searchTimer = null;
  document.getElementById('marketSearch').addEventListener('input', function (e) {
    state.searchQuery = e.target.value;
    state.page = 1;
    syncSearchChrome();
    clearTimeout(searchTimer);
    searchTimer = setTimeout(loadCatalog, 180);
  });
  document.getElementById('marketCategorySelect').addEventListener('change', function (e) {
    state.categoryFilter = e.target.value || 'all';
    state.page = 1;
    syncSearchChrome();
    loadCatalog();
  });
  document.getElementById('marketVerification').addEventListener('change', function (e) {
    state.verificationFilter = e.target.value;
    state.page = 1;
    syncSearchChrome();
    loadCatalog();
  });
  document.getElementById('marketSort').addEventListener('change', function (e) {
    state.sortBy = e.target.value;
    state.page = 1;
    loadCatalog();
  });
  document.getElementById('marketMaxPrice').addEventListener('change', function (e) {
    state.maxPrice = e.target.value;
    state.page = 1;
    syncSearchChrome();
    loadCatalog();
  });
  document.getElementById('marketMaxHours').addEventListener('change', function (e) {
    state.maxHours = e.target.value;
    state.page = 1;
    syncSearchChrome();
    loadCatalog();
  });

  function renderCategoryChips() {
    var kitsCnt = document.getElementById('typeCountKits');
    var singlesCnt = document.getElementById('typeCountSingles');
    if (kitsCnt) kitsCnt.textContent = String(state.catalogKitsCount);
    if (singlesCnt) singlesCnt.textContent = state.catalogSinglesCount.toLocaleString();

    var sel = document.getElementById('marketCategorySelect');
    if (sel) {
      sel.innerHTML = '<option value="all">All ' + state.categories.length + ' Categories</option>';
      state.categories.forEach(function (cat) {
        var opt = document.createElement('option');
        opt.value = cat;
        opt.textContent = cat + ' (' + (state.categoryCounts[cat] || 0) + ')';
        if (state.categoryFilter === cat) opt.selected = true;
        sel.appendChild(opt);
      });
    }

    var opSel = document.getElementById('opQcDesignSelect');
    if (opSel) {
      var prevOp = opSel.value;
      var pool = state.stripItems.length ? state.stripItems : state.items;
      opSel.innerHTML = '';
      pool.forEach(function (it) {
        var k = itemKey(it);
        var opt = document.createElement('option');
        opt.value = k;
        opt.textContent = it.name + ' [' + (it.item_type === 'kit' ? 'KIT' : 'PART') + ']';
        if (k === prevOp || (!prevOp && k === state.selectedKey)) opt.selected = true;
        opSel.appendChild(opt);
      });
    }

    var wrap = document.getElementById('marketCategoryChips');
    wrap.innerHTML = '';
    var chips = [{ label: 'All Categories', cat: 'all' }];
    // Single scrollable horizontal rail: top 14 categories, plus active category if beyond top 14
    var railCats = state.categories.slice(0, 14);
    if (state.categoryFilter !== 'all' && railCats.indexOf(state.categoryFilter) === -1) {
      railCats.unshift(state.categoryFilter);
    }
    railCats.forEach(function (cat) {
      var cnt = state.categoryCounts[cat] || 0;
      chips.push({ label: cat + (cnt ? ' (' + cnt + ')' : ''), cat: cat });
    });

    chips.forEach(function (c) {
      var isActive = (state.categoryFilter === c.cat);
      var btn = document.createElement('button');
      btn.type = 'button';
      btn.className = 'cat-chip' + (isActive ? ' active' : '');
      btn.textContent = c.label;
      btn.addEventListener('click', function () {
        state.categoryFilter = c.cat;
        if (sel) sel.value = c.cat;
        state.page = 1;
        syncSearchChrome();
        loadCatalog();
      });
      wrap.appendChild(btn);
    });
    syncSearchChrome();
  }

  async function processWebGLThumbQueue() {
    if (WEBGL_THUMB_BUSY) return;
    WEBGL_THUMB_BUSY = true;
    while (WEBGL_THUMB_QUEUE.length) {
      var job = WEBGL_THUMB_QUEUE.shift();
      var key = itemKey(job.item);
      if (THUMB_CACHE[key]) {
        if (job.imgEl && job.imgEl.isConnected) {
          job.imgEl.src = THUMB_CACHE[key];
          job.imgEl.style.display = 'block';
          if (job.imgEl.nextElementSibling) job.imgEl.nextElementSibling.style.display = 'none';
        }
        continue;
      }
      try {
        var urls = job.item.item_type === 'kit'
          ? job.item.parts.slice(0, 6).map(function (p) { return p.stl_url; })
          : ['/api/models/' + encodeURIComponent(job.item.model_id) + '/stl'];
        var bufs = await Promise.all(urls.map(function (u) {
          return fetch(u).then(function (r) { return r.arrayBuffer(); });
        }));
        var accentHex = COLOR_PALETTE_CYCLE[job.idx % COLOR_PALETTE_CYCLE.length];
        var dataUrl = window.AdosiaSTLViewer.renderThumbnail(bufs, accentHex);
        if (dataUrl) {
          THUMB_CACHE[key] = dataUrl;
          if (job.imgEl && job.imgEl.isConnected) {
            job.imgEl.src = dataUrl;
            job.imgEl.style.display = 'block';
            if (job.imgEl.nextElementSibling) job.imgEl.nextElementSibling.style.display = 'none';
          }
        }
      } catch (_) {}
    }
    WEBGL_THUMB_BUSY = false;
  }

  function queueWebGLThumbnail(item, idx, imgEl) {
    WEBGL_THUMB_QUEUE.push({ item: item, idx: idx, imgEl: imgEl });
    processWebGLThumbQueue();
  }

  function renderPagination() {
    var bar = document.getElementById('marketPagination');
    bar.innerHTML = '';
    if (state.totalPages <= 1) return;

    function goPage(p) {
      state.page = Math.max(1, Math.min(state.totalPages, p));
      loadCatalog();
      window.scrollTo({ top: 0, behavior: 'smooth' });
    }

    var prev = document.createElement('button');
    prev.type = 'button';
    prev.className = 'page-btn';
    prev.textContent = '← Prev';
    prev.disabled = state.page <= 1;
    prev.addEventListener('click', function () { goPage(state.page - 1); });
    bar.appendChild(prev);

    var pages = [];
    var cur = state.page, last = state.totalPages;
    pages.push(1);
    if (cur > 3) pages.push('...');
    for (var p = Math.max(2, cur - 1); p <= Math.min(last - 1, cur + 1); p++) pages.push(p);
    if (cur < last - 2) pages.push('...');
    if (last > 1) pages.push(last);

    pages.forEach(function (tok) {
      if (tok === '...') {
        var dots = document.createElement('span');
        dots.className = 'page-meta';
        dots.textContent = '...';
        bar.appendChild(dots);
      } else {
        var b = document.createElement('button');
        b.type = 'button';
        b.className = 'page-btn num' + (tok === cur ? ' active' : '');
        b.textContent = String(tok);
        b.addEventListener('click', function () { goPage(tok); });
        bar.appendChild(b);
      }
    });

    var next = document.createElement('button');
    next.type = 'button';
    next.className = 'page-btn';
    next.textContent = 'Next →';
    next.disabled = state.page >= state.totalPages;
    next.addEventListener('click', function () { goPage(state.page + 1); });
    bar.appendChild(next);
  }

  function verificationBadgeHtml(v) {
    var ver = v || { tier: 'CAD_CHECKED', tier_label: 'CAD-Checked (Beta)' };
    if (ver.tier === 'QUARANTINED') return '<span class="badge danger">QUARANTINED (v2)</span>';
    if (ver.tier === 'VERIFIED') return '<span class="badge green">' + escapeHtml(ver.tier_label) + '</span>';
    if (ver.tier === 'PRINT_TESTED') return '<span class="badge blue">PRINT-TESTED</span>';
    return '<span class="badge">CAD-CHECKED BETA</span>';
  }

  function renderMarketplaceGrid() {
    var grid = document.getElementById('marketGrid');
    grid.innerHTML = '';
    WEBGL_THUMB_QUEUE = [];

    var hasFilters = Boolean(
      state.searchQuery.trim() ||
      state.categoryFilter !== 'all' ||
      state.typeFilter !== 'all' ||
      state.verificationFilter !== 'all' ||
      state.maxPrice ||
      state.maxHours
    );
    var resCountEl = document.getElementById('marketResultCount');
    if (resCountEl) {
      resCountEl.textContent = 'Showing ' + state.items.length + ' of ' + state.filteredTotalCount.toLocaleString() + ' matching (' + state.catalogTotalCount.toLocaleString() + ' total)';
    }
    var resetBtn = document.getElementById('btnResetFilters');
    if (resetBtn) {
      resetBtn.style.display = hasFilters ? 'inline-block' : 'none';
    }

    if (!state.items.length) {
      grid.innerHTML =
        '<div class="panel" style="grid-column:1/-1;text-align:center;padding:42px 24px">' +
          '<strong style="font-size:1rem">No designs match your current filters.</strong>' +
          '<div style="color:var(--text-2);font-size:0.84rem;margin-top:6px">Clear your search or budget filters, or publish a custom .STL in Designer Studio.</div>' +
        '</div>';
      renderPagination();
      return;
    }

    state.items.forEach(function (item, idx) {
      var isKit = item.item_type === 'kit';
      var q = item.quote;
      var key = itemKey(item);
      var preThumb = item.thumb_url || THUMB_CACHE[key] || '';
      if (item.thumb_url) THUMB_CACHE[key] = item.thumb_url;

      var card = document.createElement('article');
      card.className = 'product-card' + (isKit ? ' is-kit' : '');

      var topLeftBadge = isKit
        ? '<span class="badge orange">' + item.total_pieces + '-PC KIT &middot; 10% OFF</span>'
        : '<span class="badge">SINGLE PART</span>';
      var topRightBadge = verificationBadgeHtml(item.verification);

      var descLine = item.tagline || item.description
        ? escapeHtml(item.tagline || item.description)
        : ('Watertight STL mesh &middot; ' + item.size_x_mm + ' &times; ' + item.size_y_mm + ' &times; ' + item.size_z_mm + ' mm (' + item.volume_cm3 + ' cm&sup3;)');

      var matSpec = '<span class="spec-pill">' + escapeHtml(item.recommended_material || state.material) + '</span>';
      var isQuarantined = item.verification && item.verification.quarantined;
      var partThumbs = (isKit && Array.isArray(item.part_thumbs)) ? item.part_thumbs : [];
      var hasCollage = isKit && partThumbs.length >= 2;
      var isPngThumb = hasCollage || Boolean(preThumb && preThumb.indexOf('/api/thumbs/') === 0);

      var mediaHtml = '';
      if (hasCollage) {
        var shown = partThumbs.slice(0, 4);
        var layoutCls = shown.length === 2 ? 'kit-collage-2' : (shown.length === 3 ? 'kit-collage-3' : 'kit-collage-4');
        var extraCount = Math.max(0, (item.part_count || shown.length) - shown.length);
        mediaHtml = '<div class="kit-collage ' + layoutCls + '">' +
          shown.map(function (pt, pIdx) {
            var moreBadge = (extraCount > 0 && pIdx === shown.length - 1)
              ? '<span class="kit-cell-more">+' + extraCount + ' more</span>'
              : '';
            return '<div class="kit-collage-cell" title="' + escapeHtml(pt.name) + '">' +
              '<img loading="lazy" alt="' + escapeHtml(pt.name) + '" src="' + escapeHtml(pt.thumb_url) + '" />' +
              '<span class="kit-cell-cap">' + escapeHtml(pt.name) + '</span>' +
              moreBadge +
            '</div>';
          }).join('') +
        '</div>';
      } else {
        mediaHtml =
          '<img class="' + (isPngThumb ? 'png-thumb' : '') + '" loading="lazy" alt="' + escapeHtml(item.name) + '" style="display:' + (preThumb ? 'block' : 'none') + '" src="' + escapeHtml(preThumb) + '" />' +
          '<div class="thumb-placeholder" style="display:' + (preThumb ? 'none' : 'grid') + '">Rendering 3D preview...</div>';
      }

      var kitIncludesHtml = '';
      if (isKit && Array.isArray(item.parts) && item.parts.length) {
        var names = item.parts.slice(0, 3).map(function (p) { return p.name; });
        var rem = item.parts.length - names.length;
        kitIncludesHtml = '<div class="kit-includes-line"><strong>Includes:</strong> ' +
          escapeHtml(names.join(', ')) + (rem > 0 ? ' +' + rem + ' more' : '') + '</div>';
      }

      var creatorIconHtml = item.designer_icon_url
        ? '<span class="thumb-creator-icon" title="Designed by ' + escapeHtml(item.designer_handle || 'Creator') + '"><img src="' + escapeHtml(item.designer_icon_url) + '" alt="" loading="lazy" /></span>'
        : '';

      card.innerHTML =
        '<div class="thumb-stage' + (isPngThumb ? ' has-png' : '') + (hasCollage ? ' has-collage' : '') + '">' +
          mediaHtml +
          '<div class="thumb-badges">' + topLeftBadge + topRightBadge + '</div>' +
          creatorIconHtml +
          '<div class="thumb-hover-pill">View Part &amp; 3D Preview &rarr;</div>' +
        '</div>' +
        '<div class="product-body">' +
          '<div class="product-cat">' + escapeHtml(item.category) + '</div>' +
          '<div class="product-title">' + escapeHtml(item.name) + '</div>' +
          '<div class="product-tagline">' + descLine + '</div>' +
          kitIncludesHtml +
          '<div class="product-specs num">' +
            matSpec +
            '<span class="spec-pill">' + q.filament_grams + 'g</span>' +
            '<span class="spec-pill">' + q.print_hours + ' hrs</span>' +
            (isKit ? '<span class="spec-pill">' + item.part_count + ' STLs</span>' : '') +
          '</div>' +
          '<div class="product-footer">' +
            '<div class="product-price num">$' + Number(q.item_price_usd != null ? q.item_price_usd : q.subtotal_usd).toFixed(2) + '</div>' +
            '<div class="product-actions">' +
              '<button class="btn btn-secondary btn-sm" data-inspect="' + escapeHtml(key) + '" type="button">View Details</button>' +
              '<button class="btn btn-cta btn-sm" style="width:auto;padding:7px 12px' + (isQuarantined ? ';opacity:0.4' : '') + '" ' + (isQuarantined ? 'disabled ' : '') + 'data-addcart="' + escapeHtml(key) + '" type="button">' + (isQuarantined ? 'Paused' : '+ Cart') + '</button>' +
            '</div>' +
          '</div>' +
        '</div>';

      function openInStudio() {
        state.selectedKey = key;
        state.selectedItemObj = item;
        state.activePartIndex = -1;
        switchTab('studio');
      }
      card.querySelector('.thumb-stage').addEventListener('click', openInStudio);
      card.querySelector('.product-title').addEventListener('click', openInStudio);
      card.querySelector('[data-inspect]').addEventListener('click', openInStudio);
      var addBtn = card.querySelector('[data-addcart]');
      addBtn.addEventListener('click', function () {
        addToCart({
          item_type: item.item_type,
          kit_id: isKit ? item.kit_id : '',
          model_id: item.model_id,
          name: item.name,
          material: item.recommended_material || state.material,
          color: state.color.id,
          color_name: state.color.name,
          layer_height: '0.20',
          infill_pct: 20,
          supports: false,
          quantity: 1,
          unit_print_usd: round2(q.material_usd + q.machine_usd - (q.bundle_discount_usd || 0)),
          unit_grams: q.filament_grams,
          unit_hours: q.print_hours,
          part_count: isKit ? item.part_count : 1,
          thumb_url: preThumb,
        });
        addBtn.textContent = 'Added ✓';
        setTimeout(function () { if (addBtn.isConnected) addBtn.textContent = '+ Cart'; }, 1200);
      });

      grid.appendChild(card);

      if (!preThumb && !hasCollage) {
        queueWebGLThumbnail(item, idx, card.querySelector('.thumb-stage img'));
      }
    });

    renderPagination();
  }

  // ---------------------------------------------------------------------------
  // Multi-Item Procurement Cart with Real Backend Combined Shipping Box Packer
  // ---------------------------------------------------------------------------

  function addToCart(entry) {
    var sig = [entry.item_type, entry.model_id, entry.material, entry.color, entry.layer_height, entry.infill_pct, entry.supports].join('|');
    var existing = state.cart.find(function (c) { return c._sig === sig; });
    if (existing) {
      existing.quantity += entry.quantity;
    } else {
      entry._sig = sig;
      state.cart.push(entry);
    }
    saveCart();
    renderCartDrawer();
    toast('Added ' + entry.quantity + 'x ' + entry.name + ' to Procurement Cart.', 'ok');
  }

  function renderCartBadge() {
    var count = state.cart.reduce(function (acc, c) { return acc + (c.quantity || 1); }, 0);
    document.getElementById('cartBadgeCount').textContent = String(count);
  }

  async function renderCartDrawer() {
    var list = document.getElementById('cartItemsList');
    var cfg = document.getElementById('cartConfigSection');
    var sumBox = document.getElementById('cartSummaryBox');
    var btn = document.getElementById('btnCartCheckout');
    var savBanner = document.getElementById('cartSavingsBanner');
    var freeWrap = document.getElementById('cartFreeShipWrap');

    if (!state.cart.length) {
      list.innerHTML = '<div style="color:var(--text-3);font-size:0.86rem;text-align:center;padding:30px 10px">Your Procurement Cart is empty.<br/>Bundle kits &amp; parts for automatic single-box combined shipping savings.</div>';
      cfg.style.display = 'none';
      savBanner.style.display = 'none';
      freeWrap.style.display = 'none';
      sumBox.innerHTML = '<div class="p-row total"><span>Total</span><span class="num">$0.00 USD</span></div>';
      btn.disabled = true;
      btn.style.opacity = '0.5';
      return;
    }

    cfg.style.display = 'flex';
    btn.disabled = false;
    btn.style.opacity = '1';
    list.innerHTML = '';

    state.cart.forEach(function (c, idx) {
      var lineUsd = round2(c.unit_print_usd * c.quantity);
      var thumbKey = c.item_type + ':' + c.model_id;
      var thumbSrc = c.thumb_url || THUMB_CACHE[thumbKey] || '';
      var isPng = Boolean(thumbSrc && thumbSrc.indexOf('/api/thumbs/') === 0);
      var thumbHtml = thumbSrc
        ? '<img class="cart-thumb' + (isPng ? ' png-thumb' : '') + '" src="' + escapeHtml(thumbSrc) + '" alt="' + escapeHtml(c.name) + '" />'
        : '<img class="cart-thumb" src="/assets/adosia-icon.png" alt="Adosia" style="padding:10px;opacity:0.65" />';

      var row = document.createElement('div');
      row.className = 'cart-item';
      row.innerHTML =
        thumbHtml +
        '<div style="flex:1;min-width:0">' +
          '<div style="font-weight:680;font-size:0.86rem">' + escapeHtml(c.name) + ' ' +
            (c.item_type === 'kit' ? '<span class="badge orange" style="font-size:0.63rem;padding:2px 6px">' + c.part_count + ' STLs</span>' : '') +
          '</div>' +
          '<div style="font-size:0.74rem;color:var(--text-2);margin-top:2px">' +
            escapeHtml(c.material) + ' &middot; ' + escapeHtml(c.color_name || c.color) + ' &middot; ' +
            escapeHtml(c.layer_height) + 'mm &middot; ' + c.infill_pct + '% infill' +
          '</div>' +
          '<div style="margin-top:8px;display:flex;align-items:center;gap:8px">' +
            '<div class="qty-stepper">' +
              '<button type="button" data-dec="' + idx + '">-</button>' +
              '<span class="num" style="font-size:0.8rem">' + c.quantity + '</span>' +
              '<button type="button" data-inc="' + idx + '">+</button>' +
            '</div>' +
            '<button type="button" class="btn btn-secondary btn-sm" style="padding:3px 8px;font-size:0.71rem" data-rm="' + idx + '">Remove</button>' +
          '</div>' +
        '</div>' +
        '<div class="num" style="font-weight:780;font-size:0.92rem;white-space:nowrap">$' + lineUsd.toFixed(2) + '</div>';
      list.appendChild(row);
    });

    list.querySelectorAll('[data-dec]').forEach(function (b) {
      b.addEventListener('click', function () {
        var i = parseInt(b.dataset.dec, 10);
        if (state.cart[i].quantity > 1) state.cart[i].quantity--;
        else state.cart.splice(i, 1);
        saveCart();
        renderCartDrawer();
      });
    });
    list.querySelectorAll('[data-inc]').forEach(function (b) {
      b.addEventListener('click', function () {
        state.cart[parseInt(b.dataset.inc, 10)].quantity++;
        saveCart();
        renderCartDrawer();
      });
    });
    list.querySelectorAll('[data-rm]').forEach(function (b) {
      b.addEventListener('click', function () {
        state.cart.splice(parseInt(b.dataset.rm, 10), 1);
        saveCart();
        renderCartDrawer();
      });
    });

    var shipMethod = document.getElementById('cartShipSelect').value || 'usps_ground';
    var regSel = document.getElementById('cartRegionSelect');
    var buyerRegion = (regSel && regSel.value) || state.buyerRegion || 'US';
    try {
      var q = await api('/api/cart/quote', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({
          cart_items: state.cart,
          shipping_method: shipMethod,
          buyer_region: buyerRegion,
        }),
      });
      var cs = q.combined_shipping;
      var dr = q.dual_rail;

      var splitEl = document.getElementById('cartSplitNotice');
      if (splitEl) {
        if (q.shipment_count && q.shipment_count > 1) {
          splitEl.style.display = 'block';
          splitEl.textContent = 'Auto-split across ' + q.shipment_count + ' bonded regional maker shipments for material & bond capacity coverage.';
        } else {
          splitEl.style.display = 'none';
        }
      }

      if (cs && cs.combined_savings_usd > 0) {
        savBanner.style.display = 'block';
        savBanner.innerHTML =
          'Combined Box Savings: <strong>You save $' + cs.combined_savings_usd.toFixed(2) + '</strong> vs shipping items separately ($' +
          cs.shipping_savings_usd.toFixed(2) + ' carrier + $' + cs.handling_savings_usd.toFixed(2) + ' single-box prep).';
      } else {
        savBanner.style.display = 'none';
      }

      if (cs) {
        freeWrap.style.display = 'block';
        var pct = Math.min(100, Math.round((q.print_subtotal_usd / cs.free_ground_threshold_usd) * 100));
        document.getElementById('cartFreeShipFill').style.width = pct + '%';
        document.getElementById('cartFreeShipText').innerHTML = cs.free_ground_unlocked
          ? '<strong>Free Standard Ground Shipping unlocked!</strong> ($' + cs.free_ground_threshold_usd + '+ threshold reached)'
          : 'Add <strong>$' + cs.free_ground_remaining_usd.toFixed(2) + '</strong> more for <strong>Free Standard Ground</strong> combined box shipping';
        document.getElementById('cartWeightLbl').textContent = cs.parcel_grams + 'g packed';
        document.getElementById('cartBoxTierLabel').textContent = 'Auto-Selected Box: ' + cs.box_label;

        // Refresh shipping select labels with exact live regional prices
        var sel = document.getElementById('cartShipSelect');
        cs.options.forEach(function (opt) {
          var oEl = sel.querySelector('option[value="' + opt.id + '"]');
          if (oEl) {
            oEl.textContent = opt.label + ' (' + opt.eta + ') - ' + (opt.price_usd === 0 ? 'Free' : '$' + opt.price_usd.toFixed(2));
          }
        });
      }

      // Bond + material matched printer selector
      var matchLbl = document.getElementById('cartPrinterMatchLbl');
      var eligible = q.eligible_printers || [];
      if (matchLbl) {
        var reqList = (q.required_materials || []).join('/');
        if (q.shipment_count && q.shipment_count > 1) {
          matchLbl.textContent = 'Auto-Split (' + q.shipment_count + ' regional nodes)';
        } else {
          matchLbl.textContent = eligible.length
            ? ('Auto-Match (' + eligible.length + ' ' + (reqList ? reqList + ' ' : '') + 'ready)')
            : ('No node supports ' + (reqList || 'cart'));
        }
      }
      renderCartPrinterSelect(eligible);

      sumBox.innerHTML =
        '<div class="p-row"><span>Parts &amp; Kits (' + q.total_grams + 'g &middot; ' + q.total_hours + 'h)</span><span class="num">$' + q.print_subtotal_usd.toFixed(2) + '</span></div>' +
        '<div class="p-row"><span>Prep &amp; Packing' + (q.shipment_count > 1 ? ' (' + q.shipment_count + ' boxes)' : ' (1 box)') + '</span><span class="num">$' + q.handling_usd.toFixed(2) + '</span></div>' +
        '<div class="p-row"><span>Shipping (' + escapeHtml(buyerRegion) + ')</span><span class="num">' + (q.shipping_usd === 0 ? 'Free' : '$' + q.shipping_usd.toFixed(2)) + '</span></div>' +
        '<div class="p-row total"><span>Order Total</span><span class="num">$' + q.total_usd.toFixed(2) + ' USD</span></div>' +
        '<div class="p-row" style="font-size:0.74rem;color:var(--text-3)"><span>Card / Apple Pay: $' + dr.card_total_usd.toFixed(2) + '</span><span style="color:#34d399;font-weight:700">Bitcoin / riverArk: $' + dr.riverark_total_usd.toFixed(2) + ' (Save $' + dr.riverark_savings_usd.toFixed(2) + ')</span></div>';

      btn.textContent = 'Checkout - Card or Save $' + dr.riverark_savings_usd.toFixed(2) + ' with Bitcoin';
    } catch (e) {
      sumBox.innerHTML = '<div class="p-row"><span>Unable to quote cart: ' + escapeHtml(e.message) + '</span></div>';
    }
  }

  document.getElementById('btnOpenCart').addEventListener('click', function () {
    renderCartDrawer();
    document.getElementById('cartDrawerBackdrop').classList.add('open');
  });
  document.getElementById('btnCloseCart').addEventListener('click', function () {
    document.getElementById('cartDrawerBackdrop').classList.remove('open');
  });
  document.getElementById('cartDrawerBackdrop').addEventListener('click', function (e) {
    if (e.target === e.currentTarget) e.currentTarget.classList.remove('open');
  });
  document.getElementById('checkoutModal').addEventListener('click', function (e) {
    if (e.target === e.currentTarget) closeCheckoutModal();
  });
  document.getElementById('cartShipSelect').addEventListener('change', renderCartDrawer);

  function validateShippingFields(nameEl, addrEl, zipEl, shipMethod) {
    [nameEl, addrEl, zipEl].forEach(function (el) {
      if (el) el.classList.remove('field-invalid');
    });
    var nameVal = (nameEl && nameEl.value || '').trim();
    var addrVal = (addrEl && addrEl.value || '').trim();
    var zipVal = (zipEl && zipEl.value || '').trim();
    if (nameVal.length < 2) {
      if (nameEl) { nameEl.classList.add('field-invalid'); nameEl.focus(); }
      toast('Please enter your full name for delivery.', 'err');
      return null;
    }
    if (shipMethod !== 'local_pickup') {
      if (addrVal.length < 5) {
        if (addrEl) { addrEl.classList.add('field-invalid'); addrEl.focus(); }
        toast('Please enter a valid street address for shipping.', 'err');
        return null;
      }
      if (zipVal.length < 3) {
        if (zipEl) { zipEl.classList.add('field-invalid'); zipEl.focus(); }
        toast('Please enter your postal / ZIP code.', 'err');
        return null;
      }
    }
    return { buyer_name: nameVal, shipping_address: addrVal, shipping_zip: zipVal };
  }

  document.getElementById('btnCartCheckout').addEventListener('click', async function () {
    if (!state.cart.length) return;
    var printerId = document.getElementById('cartPrinterSelect').value || 'auto';
    var shipMethod = document.getElementById('cartShipSelect').value || 'usps_ground';
    var validated = validateShippingFields(
      document.getElementById('cartBuyerName'),
      document.getElementById('cartShippingAddress'),
      document.getElementById('cartShippingZip'),
      shipMethod
    );
    if (!validated) return;
    try {
      var res = await api('/api/orders', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({
          cart_items: state.cart.map(function (c) {
            return {
              item_type: c.item_type,
              kit_id: c.kit_id,
              model_id: c.model_id,
              material: c.material,
              color: c.color,
              layer_height: c.layer_height,
              infill_pct: c.infill_pct,
              supports: c.supports,
              quantity: c.quantity,
            };
          }),
          shipping_method: shipMethod,
          buyer_region: document.getElementById('cartRegionSelect').value || state.buyerRegion || 'US',
          machine_id: printerId,
          buyer_name: validated.buyer_name,
          shipping_address: validated.shipping_address,
          shipping_zip: validated.shipping_zip,
        }),
      });
      document.getElementById('cartDrawerBackdrop').classList.remove('open');
      state.cart = [];
      saveCart();
      renderCartDrawer();
      if (res.split_orders && res.split_orders.length > 1) {
        toast('Cart auto-split into ' + res.split_orders.length + ' regional maker shipments. Completing Shipment 1 now.', 'ok');
      }
      openCheckoutModal(res, false);
    } catch (e) {
      toast(e.message, 'err');
    }
  });

  // ---------------------------------------------------------------------------
  // 3D Print Studio Controls & Configurator
  // ---------------------------------------------------------------------------

  document.getElementById('btnSpin').addEventListener('click', function () {
    viewer.setSpinning(!viewer.spinning);
  });
  document.getElementById('btnWire').addEventListener('click', function (e) {
    var next = !viewer.wireframe;
    viewer.setWireframe(next);
    e.target.classList.toggle('active', next);
  });
  document.getElementById('btnResetCam').addEventListener('click', function () {
    viewer.resetCamera();
  });

  function renderSwatches() {
    var row = document.getElementById('swatchRow');
    row.innerHTML = '';
    COLORS.forEach(function (c) {
      var btn = document.createElement('button');
      btn.type = 'button';
      btn.className = 'swatch' + (c.id === state.color.id ? ' active' : '');
      btn.style.background = c.hex;
      btn.title = c.name;
      btn.addEventListener('click', function () {
        state.color = c;
        document.getElementById('colorLabel').textContent = c.name;
        viewer.setColor(c.hex);
        renderSwatches();
      });
      row.appendChild(btn);
    });
    document.getElementById('colorLabel').textContent = state.color.name;
  }

  function syncMaterialButtons() {
    document.querySelectorAll('#materialSeg .seg-btn').forEach(function (b) {
      b.classList.toggle('active', b.dataset.mat === state.material);
    });
  }

  document.querySelectorAll('#materialSeg .seg-btn').forEach(function (btn) {
    btn.addEventListener('click', function () {
      if (btn.classList.contains('locked')) {
        toast('Material locked for heat/durability safety on this design.', 'err');
        return;
      }
      state.material = btn.dataset.mat;
      syncMaterialButtons();
      renderPrinterSelector();
      loadCatalog();
    });
  });

  function renderIntegrityWarning() {
    var box = document.getElementById('integrityAlert');
    if (!box) return;
    var item = currentItem();
    var hay = item ? ((item.name || '') + ' ' + (item.category || '') + ' ' + (item.description || '') + ' ' + (item.tagline || '')).toLowerCase() : '';
    var isStructural = /(mount|bracket|clamp|conduit|emt|tool|adapter|rack|holder|hanger|wrench|hitch|pipe|coupler|clip|handle|hook|riser)/.test(hay);
    var isPrecision = /(thread|cap|lid|screw|nut|valve|nozzle|gear|bearing|latch|case|capsule|funnel|gland|connector)/.test(hay);

    var level = '';
    var title = '';
    var msg = '';
    var recInfill = isStructural ? 30 : 20;
    var recLh = '0.20';

    if (state.infillPct < 15) {
      level = 'danger';
      title = 'Low Structural Integrity (' + state.infillPct + '% Infill)';
      msg = 'Very hollow internal structure can crack or flex under light clamping or load. Raise infill to at least ' + recInfill + '% for reliable strength.';
    } else if (isStructural && state.infillPct < 20) {
      level = 'danger';
      title = 'Weak Load-Bearing Infill (' + state.infillPct + '%)';
      msg = 'This functional hardware part handles mechanical stress. Recommend at least 25-30% infill so mounting ears and walls stay rigid.';
    } else if (isPrecision && state.layerHeight === '0.28') {
      level = 'warn';
      title = 'Draft Resolution Warning (Good · 0.28mm)';
      msg = 'Thicker 0.28mm draft layers can make threads, latches, or snug snap-fits feel rough. Switch to Better (0.20mm) or Best (0.12mm) for clean tolerances.';
    } else if (state.infillPct < 20) {
      level = 'warn';
      title = 'Reduced Part Strength (' + state.infillPct + '% Infill)';
      msg = 'Below standard 20% infill reduces wall support and impact durability.';
    }

    if (!level) {
      box.style.display = 'none';
      box.innerHTML = '';
      return;
    }

    box.className = 'integrity-alert ' + level;
    box.style.display = 'flex';
    box.innerHTML =
      '<div class="integrity-alert-head">' +
        '<span>' + (level === 'danger' ? '&#9888; ' : '&#9432; ') + escapeHtml(title) + '</span>' +
      '</div>' +
      '<div>' + escapeHtml(msg) + '</div>' +
      '<button type="button" class="integrity-fix-btn" id="btnFixIntegrity">Restore Recommended (' + (recLh === '0.20' ? 'Better' : 'Best') + ' · ' + recInfill + '% Infill)</button>';
    var fixBtn = document.getElementById('btnFixIntegrity');
    if (fixBtn) {
      fixBtn.addEventListener('click', function () {
        state.infillPct = recInfill;
        state.layerHeight = recLh;
        var rng = document.getElementById('infillRange');
        if (rng) rng.value = String(recInfill);
        document.getElementById('infillLabel').textContent = recInfill + '% Infill';
        document.querySelectorAll('#layerSeg .seg-btn').forEach(function (b) {
          b.classList.toggle('active', b.dataset.lh === recLh);
        });
        updateSlicerSummary();
        loadCatalog();
      });
    }
  }

  function updateSlicerSummary() {
    var el = document.getElementById('pdpSlicerSummary');
    var qLbl = document.getElementById('qualLabel');
    var tierName = state.layerHeight === '0.12' ? 'Best · Fine Detail' : (state.layerHeight === '0.28' ? 'Good · Fast' : 'Better · Balanced');
    if (qLbl) qLbl.textContent = tierName;
    if (el) {
      el.textContent = state.layerHeight + 'mm · ' + state.infillPct + '% Infill' + (state.supports ? ' · Supports' : '');
    }
    renderIntegrityWarning();
  }

  document.querySelectorAll('#layerSeg .seg-btn').forEach(function (btn) {
    btn.addEventListener('click', function () {
      state.layerHeight = btn.dataset.lh;
      document.querySelectorAll('#layerSeg .seg-btn').forEach(function (b) { b.classList.toggle('active', b === btn); });
      updateSlicerSummary();
      loadCatalog();
    });
  });

  document.getElementById('infillRange').addEventListener('input', function (e) {
    state.infillPct = parseInt(e.target.value, 10) || 20;
    document.getElementById('infillLabel').textContent = state.infillPct + '% Infill';
    updateSlicerSummary();
  });
  document.getElementById('infillRange').addEventListener('change', loadCatalog);

  document.getElementById('btnSupports').addEventListener('click', function (e) {
    state.supports = !state.supports;
    e.target.classList.toggle('active', state.supports);
    e.target.textContent = 'Supports: ' + (state.supports ? 'On' : 'Off');
    updateSlicerSummary();
    loadCatalog();
  });

  document.getElementById('qtyInput').addEventListener('change', function (e) {
    state.quantity = Math.max(1, Math.min(20, parseInt(e.target.value, 10) || 1));
    e.target.value = String(state.quantity);
    loadCatalog();
  });
  document.getElementById('btnQtyDec').addEventListener('click', function () {
    if (state.quantity > 1) {
      state.quantity--;
      document.getElementById('qtyInput').value = String(state.quantity);
      loadCatalog();
    }
  });
  document.getElementById('btnQtyInc').addEventListener('click', function () {
    if (state.quantity < 20) {
      state.quantity++;
      document.getElementById('qtyInput').value = String(state.quantity);
      loadCatalog();
    }
  });

  document.getElementById('btnAddStudioToCart').addEventListener('click', function () {
    var item = currentItem();
    if (!item) return;
    var isKit = item.item_type === 'kit';
    var q = item.quote;
    var perUnitPrint = round2((q.material_usd + q.machine_usd - (q.bundle_discount_usd || 0)) / Math.max(1, state.quantity));
    addToCart({
      item_type: item.item_type,
      kit_id: isKit ? item.kit_id : '',
      model_id: item.model_id,
      name: item.name,
      material: state.material,
      color: state.color.id,
      color_name: state.color.name,
      layer_height: state.layerHeight,
      infill_pct: state.infillPct,
      supports: state.supports,
      quantity: state.quantity,
      unit_print_usd: perUnitPrint,
      unit_grams: round2(q.filament_grams / Math.max(1, state.quantity)),
      unit_hours: round2(q.print_hours / Math.max(1, state.quantity)),
      part_count: isKit ? item.part_count : 1,
      thumb_url: item.thumb_url || THUMB_CACHE[itemKey(item)] || '',
    });
    document.getElementById('cartDrawerBackdrop').classList.add('open');
  });

  // Load Paginated Catalog (Fast single request, handles 3,000+ designs smoothly!)
  async function loadCatalog() {
    var params = {
      material: state.material,
      layer_height: state.layerHeight,
      infill_pct: String(state.infillPct),
      supports: state.supports ? '1' : '0',
      quantity: String(state.quantity),
      shipping_method: state.shippingMethod,
      sort: state.sortBy,
      q: state.searchQuery,
      category: state.categoryFilter === 'all' ? '' : state.categoryFilter,
      type: state.typeFilter,
      verification: state.verificationFilter,
      max_price: state.maxPrice,
      max_hours: state.maxHours,
      page: String(state.page),
      page_size: String(PAGE_SIZE),
    };

    try {
      var data = await api('/api/catalog?' + new URLSearchParams(params).toString());
      state.items = data.items || [];
      state.categories = data.categories || [];
      state.categoryCounts = data.category_counts || {};
      state.catalogTotalCount = data.catalog_total_count || state.items.length;
      state.catalogKitsCount = data.catalog_kits_count || 0;
      state.catalogSinglesCount = data.catalog_singles_count || 0;
      state.filteredTotalCount = data.total_count || state.items.length;
      state.page = data.page || 1;
      state.totalPages = data.total_pages || 1;

      if (!state.stripItems.length || (!state.searchQuery && state.categoryFilter === 'all' && state.page === 1)) {
        state.stripItems = state.items.slice(0, 16);
      }
      // Refresh currently selected studio item quote if present on this page
      var refreshed = state.items.find(function (x) { return itemKey(x) === state.selectedKey; });
      if (refreshed) {
        state.selectedItemObj = refreshed;
      } else if (!state.selectedKey && state.items.length) {
        state.selectedKey = itemKey(state.items[0]);
        state.selectedItemObj = state.items[0];
        state.activePartIndex = -1;
      }

      renderCategoryChips();
      renderMarketplaceGrid();
      renderCatalogStrip();
      if (state.activeTab === 'studio') {
        renderSelectedItem();
      }
    } catch (err) {
      toast('Catalog load error: ' + err.message, 'err');
    }
  }

  var lastRendered3DKey = null;
  async function loadItem3D(item, partIndex) {
    var renderKey = itemKey(item) + '#' + partIndex;
    lastRendered3DKey = renderKey;
    try {
      if (item.item_type === 'kit') {
        if (partIndex >= 0 && item.parts[partIndex]) {
          var r = await fetch(item.parts[partIndex].stl_url);
          if (r.ok) viewer.loadBuffer(await r.arrayBuffer());
        } else {
          var bufs = await Promise.all(
            item.parts.map(function (p) {
              return fetch(p.stl_url).then(function (resp) { return resp.arrayBuffer(); });
            })
          );
          viewer.loadMultipleBuffers(bufs);
        }
      } else {
        var resp = await fetch('/api/models/' + encodeURIComponent(item.model_id) + '/stl');
        if (resp.ok) viewer.loadBuffer(await resp.arrayBuffer());
      }
    } catch (_) {}
  }

  function renderCatalogStrip() {
    var strip = document.getElementById('modelStrip');
    strip.innerHTML = '';
    var src = state.stripItems.length ? state.stripItems : state.items;
    var list = src.filter(function (x) { return itemKey(x) !== state.selectedKey; }).slice(0, 8);
    if (!list.length) list = src.slice(0, 8);
    list.forEach(function (item) {
      var isKit = item.item_type === 'kit';
      var card = document.createElement('article');
      card.className = 'rel-card' + (itemKey(item) === state.selectedKey ? ' selected' : '');
      var badgeHtml = isKit
        ? '<span class="rel-badge-pos is-kit">' + item.total_pieces + '-PC KIT</span>'
        : '<span class="rel-badge-pos">PART</span>';

      var pThumbs = (isKit && Array.isArray(item.part_thumbs)) ? item.part_thumbs : [];
      var mediaHtml = '';
      if (isKit && pThumbs.length >= 2) {
        mediaHtml = '<div class="rel-media is-duo">' +
          pThumbs.slice(0, 2).map(function (pt) {
            return '<div class="rel-duo-cell"><img loading="lazy" alt="' + escapeHtml(pt.name) + '" src="' + escapeHtml(pt.thumb_url) + '" /></div>';
          }).join('') +
          badgeHtml +
        '</div>';
      } else if (item.thumb_url) {
        mediaHtml = '<div class="rel-media"><img loading="lazy" alt="' + escapeHtml(item.name) + '" src="' + escapeHtml(item.thumb_url) + '" />' + badgeHtml + '</div>';
      } else {
        mediaHtml = '<div class="rel-media is-fallback"><img src="/assets/adosia-icon.png" alt="Adosia" />' + badgeHtml + '</div>';
      }

      card.innerHTML =
        mediaHtml +
        '<div class="rel-body">' +
          '<div class="rel-cat">' + escapeHtml(item.category) + '</div>' +
          '<div class="rel-title">' + escapeHtml(item.name) + '</div>' +
          '<div class="rel-foot">' +
            '<span class="rel-price num">$' + Number(item.quote.item_price_usd != null ? item.quote.item_price_usd : item.quote.subtotal_usd).toFixed(2) + '</span>' +
            '<span class="rel-meta num">' + item.quote.filament_grams + 'g &middot; ' + item.quote.print_hours + 'h</span>' +
          '</div>' +
        '</div>';
      card.addEventListener('click', function () {
        if (state.selectedKey !== itemKey(item)) {
          state.selectedKey = itemKey(item);
          state.selectedItemObj = item;
          state.activePartIndex = -1;
          renderCatalogStrip();
          renderSelectedItem(true);
          window.scrollTo({ top: 0, behavior: 'smooth' });
        }
      });
      strip.appendChild(card);
    });
  }

  function renderSelectedItem(force3D) {
    var item = currentItem();
    var insp = document.getElementById('kitInspector');
    if (!item) {
      insp.classList.remove('show');
      return;
    }

    var isKit = item.item_type === 'kit';
    var q = item.quote;
    var ver = item.verification || { tier: 'CAD_CHECKED', tier_label: 'CAD-Checked (Beta)', quarantined: false };
    document.getElementById('stageModelName').textContent = item.name;
    var crumbCat = document.getElementById('pdpCategoryCrumb');
    if (crumbCat) {
      crumbCat.textContent = item.category + ' · ' + (isKit ? (item.total_pieces + '-Piece Kit') : 'Single Part');
    }
    var shortDescEl = document.getElementById('pdpShortDesc');
    if (shortDescEl) {
      shortDescEl.textContent = item.tagline || item.description || ('Watertight ' + item.size_x_mm + ' x ' + item.size_y_mm + ' x ' + item.size_z_mm + ' mm 3D printable hardware.');
    }
    var priceSubEl = document.getElementById('pdpPriceSub');
    if (priceSubEl) {
      priceSubEl.textContent = q.material + ' · ' + q.filament_grams + 'g · ~' + q.print_hours + 'h print · + shipping at checkout (Free $50+)';
    }
    updateSlicerSummary();

    var verBadgeEl = document.getElementById('stageVerBadge');
    if (verBadgeEl) {
      verBadgeEl.className = 'badge' + (ver.tier === 'VERIFIED' ? ' green' : (ver.tier === 'PRINT_TESTED' ? ' blue' : (ver.tier === 'QUARANTINED' ? ' danger' : '')));
      verBadgeEl.textContent = ver.tier_label || 'CAD-Checked (Beta)';
    }

    // Material Safety Locks (auto-disable unsafe materials like PLA on dishwasher/high-heat parts)
    var reqMats = item.required_materials || [];
    var safetyNote = document.getElementById('materialSafetyNote');
    if (reqMats.length) {
      if (reqMats.indexOf(state.material) === -1) {
        state.material = reqMats[0];
        loadCatalog();
      }
      document.querySelectorAll('#materialSeg .seg-btn').forEach(function (b) {
        var locked = reqMats.indexOf(b.dataset.mat) === -1;
        b.classList.toggle('locked', locked);
        b.classList.toggle('active', b.dataset.mat === state.material);
      });
      if (safetyNote) {
        safetyNote.style.display = 'block';
        safetyNote.textContent = 'Material Safety Lock: This design requires ' + reqMats.join(' or ') + ' for heat/outdoor durability.';
      }
    } else {
      document.querySelectorAll('#materialSeg .seg-btn').forEach(function (b) {
        b.classList.remove('locked');
        b.classList.toggle('active', b.dataset.mat === state.material);
      });
      if (safetyNote) safetyNote.style.display = 'none';
    }

    // Quarantine & Mandatory Fit-Check Confirmation
    var qAlert = document.getElementById('quarantineAlert');
    var betaPill = document.getElementById('betaNoticePill');
    var fitWrap = document.getElementById('fitCheckWrap');
    var fitLbl = document.getElementById('fitCheckLabel');
    var fitInp = document.getElementById('fitCheckInput');
    var coBtn = document.getElementById('checkoutBtn');
    var addCartBtn = document.getElementById('btnAddStudioToCart');

    var itemPrice = Number(q.item_price_usd != null ? q.item_price_usd : q.subtotal_usd);
    var livePriceEl = document.getElementById('configLivePrice');
    if (livePriceEl) {
      livePriceEl.innerHTML = '$' + itemPrice.toFixed(2) + ' <small>USD</small>';
    }

    if (ver.quarantined) {
      qAlert.style.display = 'block';
      qAlert.innerHTML = '<strong>Quarantined for CAD Revision (v' + (ver.revision_version || 1) + '):</strong> ' +
        escapeHtml(ver.quarantine_reason || 'Tolerance/fit defect flagged.') +
        ' Ordering is paused until a fixed v2 STL is verified (operator bonds unaffected).';
      if (betaPill) betaPill.style.display = 'none';
      coBtn.disabled = true; coBtn.style.opacity = '0.45';
      addCartBtn.disabled = true; addCartBtn.style.opacity = '0.45';
    } else {
      qAlert.style.display = 'none';
      if (betaPill) betaPill.style.display = (ver.tier === 'CAD_CHECKED') ? 'block' : 'none';
      coBtn.disabled = false; coBtn.style.opacity = '1';
      addCartBtn.disabled = false; addCartBtn.style.opacity = '1';
    }

    var promptMsg = item.fit_check_prompt || '';
    var fitTipBtn = document.getElementById('fitCheckTip');
    if (promptMsg && !ver.quarantined) {
      fitWrap.style.display = 'flex';
      fitLbl.textContent = promptMsg;
      if (fitInp) fitInp.checked = false;
      if (fitTipBtn) {
        var low = promptMsg.toLowerCase();
        var tipText = 'Measure across the outside of your hardware with calipers or a ruler before ordering to guarantee a clean fit.';
        if (low.indexOf('emt') !== -1 || low.indexOf('conduit') !== -1) {
          tipText = 'EMT (Electrical Metallic Tubing) is thin-wall galvanized steel conduit. Trade sizes like "3/4 in" refer to the inside bore, not the outside width: 3/4" EMT measures 23.4 mm (0.922 in) outside, whereas 3/4" PVC pipe is wider at 26.7 mm (1.05 in) and will not fit.';
        } else if (low.indexOf('pvc') !== -1 || low.indexOf('pipe') !== -1) {
          tipText = 'Plumbing pipe trade sizes (1/2", 3/4", 1") name the inside bore, not the outer diameter. Measure straight across the outside edge of your pipe to confirm it matches.';
        } else if (low.indexOf('jar') !== -1 || low.indexOf('bottle') !== -1 || low.indexOf('neck') !== -1) {
          tipText = 'Bottle and jar threads vary by brand. Measure across the outer lip of the threads (outside-to-outside) before ordering so the cap screws on smoothly.';
        } else if (low.indexOf('rail') !== -1 || low.indexOf('rack') !== -1 || low.indexOf('extrusion') !== -1) {
          tipText = 'Confirm your rail or profile width (for example 2020 = 20x20 mm aluminum extrusion) so clips and mounts seat cleanly without play.';
        }
        fitTipBtn.setAttribute('data-tip', tipText);
      }
    } else {
      fitWrap.style.display = 'none';
      if (fitInp) fitInp.checked = true;
    }

    loadStudioVerification(item);

    var typeTag = document.getElementById('stageTypeTag');
    if (isKit) {
      typeTag.style.display = 'inline-flex';
      typeTag.textContent = item.total_pieces + '-PC KIT · 10% OFF';
    } else {
      typeTag.style.display = 'none';
    }

    var royTag = document.getElementById('stageRoyaltyTag');
    if (item.royalty_ada && item.royalty_ada > 0) {
      royTag.style.display = 'inline-flex';
      royTag.textContent = item.royalty_ada + ' ADA Royalty';
    } else {
      royTag.style.display = 'none';
    }

    var stEng = document.getElementById('stageEngineTag');
    if (stEng) {
      stEng.textContent = q.slicer_engine === 'analytical' ? 'Analytical Slicer' : (q.slicer_engine + ' CLI');
    }
    var sBadge = document.getElementById('slicerBadge');
    if (sBadge) {
      sBadge.innerHTML = '<span class="dot"></span> ' + (q.slicer_engine === 'analytical' ? 'Slicer Ready' : (q.slicer_engine + ' Live'));
    }
    document.getElementById('matLabel').textContent = q.material_label || state.material;

    var inspectPill = document.getElementById('stageInspectPill');
    if (isKit && state.activePartIndex >= 0 && item.parts[state.activePartIndex]) {
      var fp = item.parts[state.activePartIndex];
      document.getElementById('hudDims').textContent = fp.size_x_mm + ' x ' + fp.size_y_mm + ' x ' + fp.size_z_mm;
      document.getElementById('hudVol').textContent = fp.volume_cm3;
      if (inspectPill) inspectPill.textContent = 'Part ' + (state.activePartIndex + 1) + ' of ' + item.part_count + ': ' + fp.name;
    } else {
      document.getElementById('hudDims').textContent = item.size_x_mm + ' x ' + item.size_y_mm + ' x ' + item.size_z_mm;
      document.getElementById('hudVol').textContent = item.volume_cm3;
      if (inspectPill) inspectPill.textContent = isKit ? ('Full Build Plate (' + item.part_count + ' unique STLs)') : 'Interactive 3D Print Bed';
    }
    document.getElementById('hudGrams').textContent = q.filament_grams;
    document.getElementById('hudHours').textContent = q.print_hours;

    // Visual Kit Component Gallery Strip directly beneath 3D canvas
    if (isKit) {
      insp.classList.add('show');
      var row = document.getElementById('kitPartsRow');
      row.innerHTML = '';

      var allTile = document.createElement('button');
      allTile.type = 'button';
      allTile.className = 'kit-thumb-tile' + (state.activePartIndex === -1 ? ' active' : '');
      allTile.innerHTML =
        '<div class="kit-thumb-media is-all">ALL ' + item.part_count + '<br/>PARTS</div>' +
        '<div class="kit-thumb-name">Full Build Plate</div>';
      allTile.addEventListener('click', function () {
        state.activePartIndex = -1;
        renderSelectedItem(true);
      });
      row.appendChild(allTile);

      item.parts.forEach(function (p, idx) {
        var tile = document.createElement('button');
        tile.type = 'button';
        tile.className = 'kit-thumb-tile' + (state.activePartIndex === idx ? ' active' : '');
        var mediaInner = p.thumb_url
          ? '<img loading="lazy" alt="' + escapeHtml(p.name) + '" src="' + escapeHtml(p.thumb_url) + '" />'
          : '<span style="font-size:0.7rem;font-weight:750;color:#475569">3D STL</span>';
        tile.innerHTML =
          '<div class="kit-thumb-media">' + mediaInner + '<span class="kit-thumb-qty num">' + p.quantity + 'x</span></div>' +
          '<div class="kit-thumb-name" title="' + escapeHtml(p.name) + '">' + escapeHtml(p.name) + '</div>';
        tile.addEventListener('click', function () {
          state.activePartIndex = idx;
          renderSelectedItem(true);
        });
        row.appendChild(tile);
      });

      var descEl = document.getElementById('kitDesc');
      if (state.activePartIndex >= 0 && item.parts[state.activePartIndex]) {
        var ap = item.parts[state.activePartIndex];
        descEl.innerHTML = '<strong>' + ap.quantity + 'x ' + escapeHtml(ap.name) + ':</strong> ' +
          escapeHtml(ap.role || 'Interlocking kit component') +
          ' <span class="mono" style="color:var(--text-3)">(' + ap.size_x_mm + ' x ' + ap.size_y_mm + ' x ' + ap.size_z_mm + ' mm · ' + ap.volume_cm3 + ' cm3)</span>';
      } else {
        descEl.innerHTML = '<strong>Full Kit (' + item.total_pieces + ' pieces):</strong> ' +
          escapeHtml(item.tagline || item.description || 'All kit components laid out together on the 3D print bed.');
      }
    } else {
      insp.classList.remove('show');
    }

    // Populate Below-the-Fold Overview, Full Kit BOM & Technical Specs tabs
    var ovBody = document.getElementById('pdpOverviewBody');
    if (ovBody) {
      var cards = [];
      cards.push(
        '<div class="pdp-info-card"><h4>Design Description</h4><p>' +
        escapeHtml(item.description || item.tagline || 'Watertight functional 3D printable hardware verified for desktop FDM printing.') +
        '</p></div>'
      );
      if (item.assembly_notes || item.print_notes) {
        cards.push(
          '<div class="pdp-info-card"><h4>Assembly &amp; Print Notes</h4><p>' +
          escapeHtml(item.assembly_notes || item.print_notes) +
          '</p></div>'
        );
      }
      if (item.hardware_needed && item.hardware_needed.length) {
        cards.push(
          '<div class="pdp-info-card"><h4>Off-the-Shelf Hardware Needed</h4><p>' +
          escapeHtml(item.hardware_needed.join(' · ')) +
          '</p></div>'
        );
      }
      ovBody.innerHTML = cards.join('');
    }

    var bomSec = document.getElementById('pdpBomSection');
    var bomGrid = document.getElementById('pdpBomGrid');
    if (bomSec && bomGrid) {
      if (isKit && Array.isArray(item.parts) && item.parts.length) {
        bomSec.style.display = 'block';
        var bomMeta = document.getElementById('pdpBomMeta');
        if (bomMeta) bomMeta.textContent = item.part_count + ' unique STLs · ' + item.total_pieces + ' total printed pieces';
        bomGrid.innerHTML = '';
        item.parts.forEach(function (p, idx) {
          var card = document.createElement('div');
          card.className = 'pdp-bom-card';
          card.innerHTML =
            '<div class="pdp-bom-thumb">' +
              (p.thumb_url
                ? '<img loading="lazy" alt="' + escapeHtml(p.name) + '" src="' + escapeHtml(p.thumb_url) + '" />'
                : '<span style="font-size:0.7rem;font-weight:750;color:#475569">STL</span>') +
            '</div>' +
            '<div class="pdp-bom-info">' +
              '<div class="pdp-bom-name">' + p.quantity + 'x ' + escapeHtml(p.name) + '</div>' +
              '<div class="pdp-bom-meta num">' + p.size_x_mm + ' x ' + p.size_y_mm + ' x ' + p.size_z_mm + ' mm · ' + p.volume_cm3 + ' cm3</div>' +
              (p.role ? '<div class="pdp-bom-role">' + escapeHtml(p.role) + '</div>' : '') +
            '</div>';
          card.addEventListener('click', function () {
            state.activePartIndex = idx;
            renderSelectedItem(true);
            window.scrollTo({ top: 0, behavior: 'smooth' });
          });
          bomGrid.appendChild(card);
        });
      } else {
        bomSec.style.display = 'none';
      }
    }

    var specsGrid = document.getElementById('pdpSpecsGrid');
    if (specsGrid) {
      var specRows = [
        ['Bounding Envelope', item.size_x_mm + ' x ' + item.size_y_mm + ' x ' + item.size_z_mm + ' mm'],
        ['Mesh Volume', item.volume_cm3 + ' cm3'],
        ['Mesh Triangles', Number(item.triangles || 0).toLocaleString()],
        ['Recommended Material', item.recommended_material || 'PETG'],
        ['Designer', item.designer_handle || 'RiverArk Official'],
        ['Open Hardware License', item.license || 'MIT Open Hardware'],
        ['Cardano Designer Royalty', (item.royalty_ada || 0) + ' ADA (Operator-Paid P2P)'],
        ['Manifold Geometry', 'Watertight (0 open edges)'],
      ];
      specsGrid.innerHTML = specRows.map(function (pair) {
        return '<div class="pdp-spec-tile"><div class="pdp-spec-k">' + escapeHtml(pair[0]) + '</div><div class="pdp-spec-v num">' + escapeHtml(pair[1]) + '</div></div>';
      }).join('');
    }

    var desired3DKey = itemKey(item) + '#' + state.activePartIndex;
    if (force3D || lastRendered3DKey !== desired3DKey) {
      loadItem3D(item, state.activePartIndex);
    }

    var shipGrid = document.getElementById('shipGrid');
    shipGrid.innerHTML = '';
    var opts = q.shipping_options || [];
    if (opts.length) {
      document.getElementById('parcelWeight').textContent = opts[0].parcel_grams + 'g parcel';
    }
    opts.forEach(function (opt) {
      var el = document.createElement('div');
      el.className = 'ship-card' + (opt.id === state.shippingMethod ? ' selected' : '');
      el.innerHTML =
        '<div class="s-top"><span>' + escapeHtml(opt.label.replace('USPS ', '').replace('Local Maker ', 'Local ')) + '</span>' +
          '<span class="num">' + (opt.price_usd === 0 ? 'Free' : '$' + opt.price_usd.toFixed(2)) + '</span></div>' +
        '<div class="s-eta">' + escapeHtml(opt.eta) + '</div>';
      el.addEventListener('click', function () {
        state.shippingMethod = opt.id;
        loadCatalog();
      });
      shipGrid.appendChild(el);
    });

    var discountRow = (isKit && q.bundle_discount_usd > 0)
      ? '<div class="p-row" style="color:#34d399"><span>Multi-Part Kit Discount (10%)</span><span class="num">-$' + q.bundle_discount_usd.toFixed(2) + '</span></div>'
      : '';

    var itemPriceFinal = Number(q.item_price_usd != null ? q.item_price_usd : q.subtotal_usd);
    var designerFeeUsd = Number(q.designer_fee_usd || 0);
    var designerFeeRow = designerFeeUsd > 0
      ? '<div class="p-row"><span>Creator License Fee (' + escapeHtml(item.designer_handle || 'Designer') + ')</span><span class="num">$' + designerFeeUsd.toFixed(2) + '</span></div>'
      : '';
    document.getElementById('priceSummary').innerHTML =
      '<div class="p-row"><span>Filament (' + escapeHtml(q.material) + ' &middot; ' + q.filament_grams + 'g)</span><span class="num">$' + q.material_usd.toFixed(2) + '</span></div>' +
      '<div class="p-row"><span>Print Time (' + q.layer_height + 'mm &middot; ' + q.print_hours + 'h)</span><span class="num">$' + q.machine_usd.toFixed(2) + '</span></div>' +
      discountRow +
      designerFeeRow +
      '<div class="p-row total"><span>Item Price</span><span class="num">$' + itemPriceFinal.toFixed(2) + ' USD</span></div>' +
      '<div class="p-row" style="font-size:0.72rem;color:var(--text-3);margin-top:6px"><span>Packing &amp; shipping calculated once per box at checkout</span><span>Free Ground $50+</span></div>';

    document.getElementById('checkoutBtn').textContent =
      (isKit ? 'Buy Kit - $' : 'Buy Now - $') + itemPriceFinal.toFixed(2) + ' USD';

    renderPrinterSelector();
    refreshShippingStepSummary();
  }

  async function loadStudioVerification(item) {
    var dkey = itemKey(item);
    try {
      var data = await api('/api/designs/reviews?design_key=' + encodeURIComponent(dkey));
      var v = data.verification;
      var reviews = data.reviews || [];
      var tabCnt = document.getElementById('pdpReviewTabCount');
      if (tabCnt) tabCnt.textContent = String(reviews.length);

      var summaryText = v.quarantined
        ? 'Temporarily paused for CAD revision (v' + v.revision_version + ').'
        : (v.tier === 'VERIFIED'
          ? ('Verified Fit · ' + v.avg_fit_score + '/5 average across ' + v.buyer_reviews + ' verified customer deliveries (' + v.worked_pct + '% worked).')
          : (v.tier === 'PRINT_TESTED'
            ? ('Physically test-printed and verified by ' + v.operator_passed + ' certified maker(s). ' + v.buyer_reviews + ' customer review(s).')
            : 'Watertight 3D geometry verified · Awaiting first physical print test.'));
      document.getElementById('svSummaryLine').textContent = summaryText;

      var cl = document.getElementById('svChecklist');
      cl.innerHTML =
        '<div class="sv-step pass">' +
          '<span class="sv-step-icon">&#10003;</span>' +
          '<div><strong>1. Watertight CAD Passed</strong>0 open edges &amp; build-plate fit verified</div>' +
        '</div>' +
        '<div class="sv-step ' + (v.quarantined ? 'fail' : (v.operator_passed >= 1 ? 'pass' : 'pending')) + '">' +
          '<span class="sv-step-icon">' + (v.quarantined ? '!' : (v.operator_passed >= 1 ? '&#10003;' : '2')) + '</span>' +
          '<div><strong>2. Physical Bench Test</strong>' +
            (v.quarantined ? 'Paused for v2 CAD revision' : (v.operator_passed >= 1 ? v.operator_passed + ' certified maker bench test(s) passed' : 'Pending first certified maker bench test')) +
          '</div>' +
        '</div>' +
        '<div class="sv-step ' + (v.tier === 'VERIFIED' ? 'pass' : 'pending') + '">' +
          '<span class="sv-step-icon">' + (v.tier === 'VERIFIED' ? '&#10003;' : '3') + '</span>' +
          '<div><strong>3. Community Fit Verified</strong>' +
            (v.tier === 'VERIFIED' ? v.buyer_reviews + ' deliveries (' + v.avg_fit_score + '/5 fit)' : v.buyer_reviews + ' of 3 verified customer reviews') +
          '</div>' +
        '</div>';

      var extra = document.getElementById('svExtraNotes');
      var lines = [];
      if (item.hardware_needed && item.hardware_needed.length) {
        lines.push('<strong>Additional hardware needed:</strong> ' + escapeHtml(item.hardware_needed.join(', ')));
      }
      if (item.print_notes) {
        lines.push('<strong>Recommended print notes:</strong> ' + escapeHtml(item.print_notes));
      }
      if (lines.length) {
        extra.style.display = 'block';
        extra.innerHTML = lines.join('<br/>');
      } else {
        extra.style.display = 'none';
      }

      var rWrap = document.getElementById('svReviewsList');
      if (!reviews.length) {
        rWrap.innerHTML =
          '<div class="sv-empty-box">' +
            '<span>No customer reviews for this design yet. Reviews unlock automatically on your tracking page after delivery.</span>' +
            '<span class="badge green">Free Replacement Guarantee</span>' +
          '</div>';
      } else {
        rWrap.innerHTML = reviews.slice(0, 5).map(function (r) {
          return (
            '<div class="review-item">' +
              '<div class="review-top">' +
                '<div>' +
                  '<span class="badge ' + (r.reviewer_role === 'operator' ? 'blue' : 'green') + '" style="margin-right:6px">' +
                    (r.reviewer_role === 'operator' ? 'OPERATOR BENCH TEST' : 'VERIFIED BUYER') +
                  '</span>' +
                  '<strong>' + escapeHtml(r.reviewer_name) + '</strong>' +
                '</div>' +
                '<span class="num" style="font-size:0.74rem;color:var(--text-2)">Print ' + r.print_score + '/5 &middot; Fit ' + r.fit_score + '/5 &middot; ' + escapeHtml(r.material_used) + '</span>' +
              '</div>' +
              (r.notes ? '<div style="margin-top:5px;color:var(--text-2)">' + escapeHtml(r.notes) + '</div>' : '') +
              (r.bounty_ada > 0 ? '<div style="margin-top:4px;font-size:0.72rem;color:#6ee7b7">Verified physical print test passed</div>' : '') +
            '</div>'
          );
        }).join('');
      }
    } catch (_) {}
  }

  function getOperatorQcTargetKey() {
    var opSel = document.getElementById('opQcDesignSelect');
    if (opSel && opSel.value) return opSel.value;
    var item = currentItem();
    return item ? itemKey(item) : '';
  }

  document.getElementById('btnLogBenchTest').addEventListener('click', function () {
    document.getElementById('cadDefectForm').style.display = 'none';
    var f = document.getElementById('benchTestForm');
    f.style.display = f.style.display === 'none' ? 'block' : 'none';
    if (f.style.display === 'block') {
      document.getElementById('btNotes').value = 'Printed cleanly in ' + state.material + ' at ' + state.layerHeight + 'mm, fit & clearances verified on bench.';
    }
  });
  document.getElementById('btnCancelBenchTest').addEventListener('click', function () {
    document.getElementById('benchTestForm').style.display = 'none';
  });
  document.getElementById('benchTestForm').addEventListener('submit', async function (ev) {
    ev.preventDefault();
    var targetKey = getOperatorQcTargetKey();
    if (!targetKey) return;
    var activeOp = state.printers.find(function (p) { return p.status === 'Active'; });
    try {
      var res = await api('/api/designs/reviews', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({
          design_key: targetKey,
          reviewer_role: 'operator',
          reviewer_name: (activeOp && activeOp.machine_id) || 'Bonded Operator',
          print_score: parseInt(document.getElementById('btPrintScore').value, 10) || 5,
          fit_score: parseInt(document.getElementById('btFitScore').value, 10) || 5,
          worked: parseInt(document.getElementById('btFitScore').value, 10) >= 4,
          material_used: state.material,
          layer_height: state.layerHeight,
          notes: document.getElementById('btNotes').value.trim(),
        }),
      });
      document.getElementById('benchTestForm').style.display = 'none';
      toast(
        'Promoted to ' + res.verification.tier_label +
        (res.first_print_bounty_awarded_ada ? ' (+' + res.first_print_bounty_awarded_ada + ' ADA First-Print Bounty!)' : ''),
        'ok'
      );
      await loadCatalog();
    } catch (e) { toast(e.message, 'err'); }
  });

  document.getElementById('btnFlagCadDefect').addEventListener('click', function () {
    document.getElementById('benchTestForm').style.display = 'none';
    var f = document.getElementById('cadDefectForm');
    f.style.display = f.style.display === 'none' ? 'block' : 'none';
  });
  document.getElementById('btnCancelCadDefect').addEventListener('click', function () {
    document.getElementById('cadDefectForm').style.display = 'none';
  });
  document.getElementById('cadDefectForm').addEventListener('submit', async function (ev) {
    ev.preventDefault();
    var targetKey = getOperatorQcTargetKey();
    if (!targetKey) return;
    var reason = document.getElementById('cdReason').value.trim();
    if (!reason) return;
    var activeOp = state.printers.find(function (p) { return p.status === 'Active'; });
    try {
      await api('/api/designs/quarantine', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({
          design_key: targetKey,
          reason: reason,
          flagged_by: (activeOp && activeOp.machine_id) || 'Operator Bench QC',
        }),
      });
      document.getElementById('cadDefectForm').style.display = 'none';
      document.getElementById('cdReason').value = '';
      toast('Design quarantined for v2 CAD revision (Operator ADA bond protected - zero slash).', 'ok');
      await loadCatalog();
    } catch (e) { toast(e.message, 'err'); }
  });

  // Drag & Drop .STL quick upload
  var stageDz = document.getElementById('stageDropzone');
  var uploadBtn = document.getElementById('btnUploadSTL');
  var fileInput = document.getElementById('stlFileInput');
  uploadBtn.addEventListener('click', function () { fileInput.click(); });
  stageDz.addEventListener('dragover', function (e) { e.preventDefault(); uploadBtn.classList.add('dragover'); });
  stageDz.addEventListener('dragleave', function () { uploadBtn.classList.remove('dragover'); });
  stageDz.addEventListener('drop', function (e) {
    e.preventDefault();
    uploadBtn.classList.remove('dragover');
    if (e.dataTransfer.files && e.dataTransfer.files[0]) uploadSTL(e.dataTransfer.files[0]);
  });
  fileInput.addEventListener('change', function () {
    if (fileInput.files && fileInput.files[0]) uploadSTL(fileInput.files[0]);
  });

  async function uploadSTL(file) {
    try {
      var buf = await file.arrayBuffer();
      var res = await api('/api/models/upload?filename=' + encodeURIComponent(file.name), {
        method: 'POST',
        headers: { 'Content-Type': 'application/octet-stream', 'X-Filename': file.name },
        body: buf,
      });
      state.selectedKey = 'single:' + res.model.model_id;
      state.selectedItemObj = res.model;
      state.activePartIndex = -1;
      lastRendered3DKey = null;
      toast('Loaded ' + res.model.name + ' (' + res.model.volume_cm3 + ' cm3) - ready for USD checkout!', 'ok');
      await loadCatalog();
      switchTab('studio');
    } catch (e) {
      toast('STL upload failed: ' + e.message, 'err');
    }
  }

  // ---------------------------------------------------------------------------
  // Designer Publishing Studio (Single Part & Multi-Part Kit + Pre-Flight)
  // ---------------------------------------------------------------------------

  document.querySelectorAll('#designerModeSeg .seg-btn').forEach(function (btn) {
    btn.addEventListener('click', function () {
      state.designerMode = btn.dataset.dmode;
      document.querySelectorAll('#designerModeSeg .seg-btn').forEach(function (b) {
        b.classList.toggle('active', b === btn);
      });
      document.getElementById('btnDesPublish').textContent =
        state.designerMode === 'kit' ? 'Publish Multi-Part Kit to Marketplace' : 'Publish Verified Design to Marketplace';
    });
  });

  function arrayBufferToBase64(buf) {
    var bytes = new Uint8Array(buf);
    var chunks = [];
    var step = 0x8000;
    for (var i = 0; i < bytes.length; i += step) {
      chunks.push(String.fromCharCode.apply(null, bytes.subarray(i, i + step)));
    }
    return btoa(chunks.join(''));
  }

  function renderDesignerPreflightList() {
    var wrap = document.getElementById('desPreflightList');
    document.getElementById('desFileCount').textContent = state.designerFiles.length + ' file(s) verified';
    wrap.innerHTML = '';
    state.designerFiles.forEach(function (entry, idx) {
      var pf = entry.preflight;
      var ok = pf.watertight && pf.fits_bed;
      var div = document.createElement('div');
      div.className = 'preflight-card ' + (ok ? 'ok' : 'warn');
      div.innerHTML =
        '<div style="display:flex;justify-content:space-between;align-items:center;gap:8px">' +
          '<strong>' + escapeHtml(pf.filename) + '</strong>' +
          '<span class="badge ' + (ok ? 'green' : 'orange') + '">' +
            (pf.watertight ? 'Watertight OK' : pf.open_edges + ' Open Edges') + ' &middot; ' +
            (pf.fits_bed ? 'Fits 220mm Bed' : 'Oversized') +
          '</span>' +
        '</div>' +
        '<div class="num" style="color:var(--text-2);font-size:0.74rem;margin-top:4px">' +
          pf.size_x_mm + ' x ' + pf.size_y_mm + ' x ' + pf.size_z_mm + ' mm &middot; ' +
          pf.volume_cm3 + ' cm3 &middot; ' + pf.triangles.toLocaleString() + ' tris &middot; Est. print $' + pf.estimated_print_usd.toFixed(2) +
        '</div>' +
        (state.designerMode === 'kit'
          ? '<div class="field-grid" style="margin-top:8px">' +
              '<input type="text" data-dpart-name="' + idx + '" value="' + escapeHtml(entry.name) + '" placeholder="Part Name" />' +
              '<input type="number" min="1" max="20" data-dpart-qty="' + idx + '" value="' + entry.quantity + '" placeholder="Qty" />' +
              '<input type="text" class="field-full" data-dpart-role="' + idx + '" value="' + escapeHtml(entry.role) + '" placeholder="Part role in kit (e.g. Threaded waterproof lid)" />' +
            '</div>'
          : '') +
        (pf.warnings && pf.warnings.length
          ? '<div style="color:#fdba74;font-size:0.73rem;margin-top:5px">' + pf.warnings.map(escapeHtml).join(' | ') + '</div>'
          : '');
      wrap.appendChild(div);
    });

    wrap.querySelectorAll('[data-dpart-name]').forEach(function (inp) {
      inp.addEventListener('input', function () { state.designerFiles[parseInt(inp.dataset.dpartName, 10)].name = inp.value; });
    });
    wrap.querySelectorAll('[data-dpart-qty]').forEach(function (inp) {
      inp.addEventListener('input', function () { state.designerFiles[parseInt(inp.dataset.dpartQty, 10)].quantity = Math.max(1, parseInt(inp.value, 10) || 1); });
    });
    wrap.querySelectorAll('[data-dpart-role]').forEach(function (inp) {
      inp.addEventListener('input', function () { state.designerFiles[parseInt(inp.dataset.dpartRole, 10)].role = inp.value; });
    });
  }

  async function handleDesignerFiles(fileList) {
    var files = Array.from(fileList || []).filter(function (f) { return f && /\.stl$/i.test(f.name); });
    if (!files.length) return;
    if (files.length > 1 && state.designerMode === 'single') {
      state.designerMode = 'kit';
      document.querySelectorAll('#designerModeSeg .seg-btn').forEach(function (b) {
        b.classList.toggle('active', b.dataset.dmode === 'kit');
      });
    }
    for (var i = 0; i < files.length; i++) {
      var f = files[i];
      try {
        var buf = await f.arrayBuffer();
        var pf = await api('/api/designer/preflight?filename=' + encodeURIComponent(f.name), {
          method: 'POST',
          headers: { 'Content-Type': 'application/octet-stream', 'X-Filename': f.name },
          body: buf,
        });
        state.designerFiles.push({
          file: f,
          filename: f.name,
          base64: arrayBufferToBase64(buf),
          preflight: pf,
          name: f.name.replace(/\.stl$/i, '').replace(/[-_]+/g, ' '),
          quantity: 1,
          role: '',
        });
      } catch (err) {
        toast('Pre-flight failed for ' + f.name + ': ' + err.message, 'err');
      }
    }
    renderDesignerPreflightList();
  }

  document.getElementById('btnDesPickFiles').addEventListener('click', function () {
    document.getElementById('desFileInput').click();
  });
  var desDz = document.getElementById('desDropzone');
  if (desDz) {
    desDz.addEventListener('click', function () { document.getElementById('desFileInput').click(); });
    desDz.addEventListener('dragover', function (e) { e.preventDefault(); desDz.classList.add('dragover'); });
    desDz.addEventListener('dragleave', function () { desDz.classList.remove('dragover'); });
    desDz.addEventListener('drop', function (e) {
      e.preventDefault();
      desDz.classList.remove('dragover');
      handleDesignerFiles(e.dataTransfer.files);
    });
  }
  document.getElementById('btnDesClearFiles').addEventListener('click', function () {
    state.designerFiles = [];
    document.getElementById('desFileInput').value = '';
    renderDesignerPreflightList();
  });
  document.getElementById('desFileInput').addEventListener('change', function (e) {
    handleDesignerFiles(e.target.files);
  });

  document.getElementById('designerForm').addEventListener('submit', async function (e) {
    e.preventDefault();
    if (!state.designerFiles.length) {
      toast('Attach at least one .STL file first.', 'err');
      return;
    }
    var payload = {
      publish_type: state.designerMode,
      name: document.getElementById('desName').value.trim(),
      category: document.getElementById('desCategory').value,
      recommended_material: document.getElementById('desMaterial').value,
      tagline: document.getElementById('desTagline').value.trim(),
      description: document.getElementById('desDescription').value.trim(),
      assembly_notes: document.getElementById('desDescription').value.trim(),
      designer_handle: document.getElementById('desHandle').value.trim(),
      license: document.getElementById('desLicense').value,
      designer_address: document.getElementById('desAddress').value.trim(),
      royalty_ada: parseFloat(document.getElementById('desRoyalty').value) || 0,
      tags: document.getElementById('desTags').value.trim(),
      designer_icon_url: state.designerIconUrl || (state.authUser && state.authUser.badge_icon_url) || '',
    };
    if (state.designerMode === 'kit') {
      payload.parts = state.designerFiles.map(function (entry) {
        return {
          name: entry.name,
          filename: entry.filename,
          quantity: entry.quantity,
          role: entry.role,
          stl_base64: entry.base64,
        };
      });
    } else {
      payload.filename = state.designerFiles[0].filename;
      payload.stl_base64 = state.designerFiles[0].base64;
    }
    try {
      var res = await api('/api/designer/publish', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify(payload),
      });
      toast('Published "' + res.item.name + '" to Marketplace with ' + res.item.royalty_ada + ' ADA royalty!', 'ok');
      state.designerFiles = [];
      document.getElementById('designerForm').reset();
      renderDesignerPreflightList();
      state.selectedKey = itemKey(res.item);
      state.selectedItemObj = res.item;
      await loadCatalog();
      switchTab('studio');
    } catch (err) {
      toast('Publish failed: ' + err.message, 'err');
    }
  });

  async function loadDesignerEarnings() {
    try {
      var data = await api('/api/designer/earnings');
      document.getElementById('desKpiTxs').textContent = String(data.total_cardano_txs || 0);
      document.getElementById('desKpiAda').textContent = (data.total_royalties_ada || 0).toFixed(1) + ' ADA';
      var wrap = document.getElementById('designerEarningsList');
      var list = data.earnings || [];
      if (!list.length) {
        wrap.innerHTML = '<div style="color:var(--text-3);font-size:0.83rem">No completed shipments yet. Once shoppers order your published designs, every settled ADA payout appears here automatically.</div>';
        return;
      }
      wrap.innerHTML = list.map(function (row) {
        return (
          '<div class="order-card" style="padding:12px 14px">' +
            '<div style="display:flex;justify-content:space-between;align-items:center">' +
              '<div>' +
                '<strong>' + escapeHtml(row.designer_handle) + '</strong>' +
                '<div class="mono" style="font-size:0.71rem;color:var(--text-3)">' + escapeHtml(row.designer_address || 'Cardano Payout Verified') + '</div>' +
              '</div>' +
              '<div style="text-align:right">' +
                '<span class="badge green num">' + row.total_royalty_ada.toFixed(2) + ' ADA</span>' +
                '<div class="num" style="font-size:0.72rem;color:var(--text-2);margin-top:3px">' + row.shipped_orders + ' shipped tx(s)</div>' +
              '</div>' +
            '</div>' +
          '</div>'
        );
      }).join('');
    } catch (_) {}
  }

  // ---------------------------------------------------------------------------
  // Printers, Fleet & Operator Separate Royalty/Gas Wallet (Wallet B + MoonPay)
  // ---------------------------------------------------------------------------

  async function loadPrinters() {
    var data = await api('/api/printers');
    state.printers = data.printers || [];
    if (state.authUser) {
      try {
        var mine = await api('/api/printers?scope=mine');
        state.operatorPrinters = mine.printers || [];
      } catch (_) {
        state.operatorPrinters = state.printers;
      }
    } else {
      state.operatorPrinters = state.printers;
    }
    document.getElementById('oracleVkey').textContent = data.oracle_vkey || '';
    var activePrinters = state.printers.filter(function (p) { return p.status === 'Active'; });
    var totalBond = activePrinters.reduce(function (acc, p) { return acc + (p.bond_ada || 0); }, 0);
    var kpiBonded = document.getElementById('opKpiBonded');
    if (kpiBonded) kpiBonded.textContent = Math.round(totalBond).toLocaleString() + ' ADA';

    if (!state.selectedPrinterId) {
      state.selectedPrinterId = 'auto';
    }
    renderPrinterSelector();
    renderCartPrinterSelect();
    if (isOperatorUnlocked()) {
      renderFleetList();
      if (typeof renderOperatorReadiness === 'function') renderOperatorReadiness();
    }
  }

  function renderCartPrinterSelect(overrideList) {
    var sel = document.getElementById('cartPrinterSelect');
    var currentVal = sel.value || 'auto';
    sel.innerHTML = '';
    var list = overrideList !== undefined && overrideList !== null
      ? overrideList
      : state.printers.filter(function (p) { return p.status === 'Active'; });

    var autoOpt = document.createElement('option');
    autoOpt.value = 'auto';
    autoOpt.textContent = list.length
      ? ('Auto-Match Best Certified Node (' + list.length + ' eligible)')
      : 'No eligible node for selected materials/cap';
    if (currentVal === 'auto' || !list.some(function (x) { return x.machine_id === currentVal; })) {
      autoOpt.selected = true;
    }
    sel.appendChild(autoOpt);

    list.forEach(function (p) {
      var opt = document.createElement('option');
      opt.value = p.machine_id;
      var mats = (p.supported_materials || ALL_MATERIALS).join('/');
      opt.textContent = p.display_name + ' (' + p.region_code + ' · ' + mats + ' · ' + p.bond_ada + ' ADA)';
      if (p.machine_id === currentVal) opt.selected = true;
      sel.appendChild(opt);
    });
  }

  function getCompatiblePrintersForMaterial(mat) {
    var m = String(mat || 'PETG').toUpperCase();
    return state.printers.filter(function (p) {
      var mats = p.supported_materials || ALL_MATERIALS;
      return p.status === 'Active' && mats.indexOf(m) !== -1;
    });
  }

  function renderPrinterSelector() {
    var wrap = document.getElementById('printerSelector');
    if (!wrap) return;
    wrap.innerHTML = '';

    var mat = String(state.material || 'PETG').toUpperCase();
    var compat = getCompatiblePrintersForMaterial(mat);

    // If manually chosen printer does not support the newly selected material, revert gracefully to Auto-Match
    if (state.selectedPrinterId && state.selectedPrinterId !== 'auto' && state.selectedPrinterId !== 'POOL') {
      var picked = state.printers.find(function (x) { return x.machine_id === state.selectedPrinterId; });
      var pickedMats = (picked && picked.supported_materials) || ALL_MATERIALS;
      if (!picked || picked.status !== 'Active' || pickedMats.indexOf(mat) === -1) {
        state.selectedPrinterId = 'auto';
      }
    }

    var isAuto = !state.selectedPrinterId || state.selectedPrinterId === 'auto';
    var isPool = state.selectedPrinterId === 'POOL';
    var chosen = (!isAuto && !isPool)
      ? state.printers.find(function (x) { return x.machine_id === state.selectedPrinterId; })
      : null;

    var pSum = document.getElementById('pdpPrinterSummary');
    if (pSum) {
      var stratLbl = state.sortStrategy === 'cheapest' ? 'Lowest Price' : (state.sortStrategy === 'fastest' ? 'Fastest' : 'Best Value');
      pSum.textContent = isPool
        ? 'Uber Maker Pool (First Available)'
        : (isAuto
          ? ('Auto-Match ' + stratLbl + ' (' + compat.length + ' ready)')
          : (chosen ? chosen.display_name : state.selectedPrinterId));
    }
    updateSlicerSummary();

    // Option 0: Auto-Match by Price + Delivery Time (Default)
    var autoCard = document.createElement('div');
    autoCard.className = 'printer-opt' + (isAuto ? ' selected' : '');
    autoCard.innerHTML =
      '<div class="printer-opt-top">' +
        '<span class="printer-opt-name">Auto-Match Best Local Maker</span>' +
        '<span class="badge green">Instant</span>' +
      '</div>' +
      '<div class="printer-opt-sub">' +
        '<span>Automatically ranks active makers by <strong>price &amp; delivery speed</strong> for ' + escapeHtml(mat) + '</span>' +
      '</div>';
    autoCard.addEventListener('click', function () {
      state.selectedPrinterId = 'auto';
      renderPrinterSelector();
      refreshShippingStepSummary();
    });
    wrap.appendChild(autoCard);

    // Option 1: Uber-Style Open Maker Pool Broadcast
    var poolCard = document.createElement('div');
    poolCard.className = 'printer-opt' + (isPool ? ' selected' : '');
    poolCard.innerHTML =
      '<div class="printer-opt-top">' +
        '<span class="printer-opt-name">Broadcast to Open Maker Pool</span>' +
        '<span class="badge orange">Uber Dispatch</span>' +
      '</div>' +
      '<div class="printer-opt-sub">' +
        '<span>Posts your job live - first available bonded maker accepts &amp; locks in their rate</span>' +
      '</div>';
    poolCard.addEventListener('click', function () {
      state.selectedPrinterId = 'POOL';
      renderPrinterSelector();
      refreshShippingStepSummary();
    });
    wrap.appendChild(poolCard);

    var sortedPrinters = state.printers.slice().sort(function (a, b) {
      var aRate = Number(a.price_multiplier || 1.0);
      var bRate = Number(b.price_multiplier || 1.0);
      var aEta = Number(a.turnaround_hours || 48) + Number(a.active_queue_hours || 0);
      var bEta = Number(b.turnaround_hours || 48) + Number(b.active_queue_hours || 0);
      if (state.sortStrategy === 'cheapest') return (aRate - bRate) || (aEta - bEta);
      if (state.sortStrategy === 'fastest') return (aEta - bEta) || (aRate - bRate);
      return (aRate * 25 + aEta / 12) - (bRate * 25 + bEta / 12);
    });

    sortedPrinters.forEach(function (p) {
      var pMats = p.supported_materials || ALL_MATERIALS;
      var supportsMat = pMats.indexOf(mat) !== -1;
      var isCompat = p.status === 'Active' && supportsMat;
      var utilPct = p.max_active_usd > 0 ? Math.min(100, Math.round((p.available_cap_usd / p.max_active_usd) * 100)) : 0;
      var pm = Number(p.price_multiplier || 1.0);
      var pctDiff = Math.round((pm - 1.0) * 100);
      var rateBadge = pctDiff < 0
        ? '<span class="badge green">' + pctDiff + '% Rate</span>'
        : (pctDiff > 0 ? '<span class="badge">+' + pctDiff + '% Rate</span>' : '<span class="badge blue">Std Rate</span>');
      var ta = Number(p.turnaround_hours || 48);

      var matTagsHtml = pMats.map(function (m) {
        return '<span class="mat-tag' + (m === mat ? ' active-mat' : '') + '">' + escapeHtml(m) + '</span>';
      }).join('') + (!supportsMat ? '<span class="mat-tag missing-mat">No ' + escapeHtml(mat) + '</span>' : '');

      var el = document.createElement('div');
      el.className = 'printer-opt' + (p.machine_id === state.selectedPrinterId ? ' selected' : '') + (!isCompat ? ' incompatible' : '');
      el.innerHTML =
        '<div class="printer-opt-top">' +
          '<span class="printer-opt-name">' + escapeHtml(p.display_name) + '</span>' +
          '<div style="display:flex;gap:5px;align-items:center">' + rateBadge + '<span class="badge">' + ta + 'h ship</span></div>' +
        '</div>' +
        '<div class="printer-opt-sub num">' +
          '<span>' + escapeHtml(p.region_code) + (p.postal_code ? ' (' + escapeHtml(p.postal_code) + ')' : '') + ' &middot; ' + escapeHtml(p.printer_model || p.printer_driver.toUpperCase()) + '</span>' +
          '<span>Queue: ' + Number(p.active_queue_hours || 0).toFixed(1) + 'h &middot; ' + p.jobs_completed + ' ships</span>' +
        '</div>' +
        '<div class="printer-mat-pills">' + matTagsHtml + '</div>' +
        '<div class="cap-bar"><span style="width:' + utilPct + '%"></span></div>';
      el.addEventListener('click', function () {
        if (!isCompat) {
          toast(p.display_name + ' does not support ' + mat + ' (supports: ' + pMats.join(', ') + ').', 'err');
          return;
        }
        state.selectedPrinterId = p.machine_id;
        renderPrinterSelector();
        refreshShippingStepSummary();
      });
      wrap.appendChild(el);
    });
  }

  function renderFleetList() {
    var wrap = document.getElementById('fleetList');
    if (!wrap) return;
    wrap.innerHTML = '';
    if (!isOperatorUnlocked()) return;
    var fleetNodes = state.authUser ? state.operatorPrinters : state.printers;
    fleetNodes.forEach(function (p) {
      var pMats = p.supported_materials || ALL_MATERIALS;
      var matToggleBtns = ALL_MATERIALS.map(function (m) {
        var on = pMats.indexOf(m) !== -1;
        return '<button type="button" class="mat-toggle-btn' + (on ? ' on' : '') + '" data-mat-node="' + escapeHtml(p.machine_id) + '" data-mat-code="' + m + '">' +
          (on ? '✓ ' : '+ ') + m +
        '</button>';
      }).join('');

      var el = document.createElement('div');
      el.className = 'fleet-node-card';
      var slashRisk = Number(p.slash_multiplier || 2.0);
      el.innerHTML =
        '<div class="order-head" style="margin-bottom:0">' +
          '<div>' +
            '<strong style="font-size:0.96rem">' + escapeHtml(p.display_name) + '</strong> ' +
            '<span class="mono" style="font-size:0.72rem;color:var(--text-3)">' + escapeHtml(p.machine_id) + '</span>' +
            '<div style="font-size:0.76rem;color:var(--text-3);margin-top:2px">' +
              escapeHtml(p.printer_model || '3D Printer') + ' &middot; ' + escapeHtml(p.region_code) +
              (p.postal_code ? ' (' + escapeHtml(p.postal_code) + ')' : '') + ' &middot; ' + escapeHtml(p.printer_driver.toUpperCase()) +
            '</div>' +
          '</div>' +
          '<div style="display:flex;gap:6px;align-items:center">' +
            '<span class="badge ' + (p.status === 'Active' ? 'green' : 'orange') + '">' + escapeHtml(p.status) + '</span>' +
            '<span class="badge blue num">' + p.bond_ada + ' ADA</span>' +
          '</div>' +
        '</div>' +
        '<div class="fleet-metrics-bar num">' +
          '<div class="fm-cell"><span>Bid Rate</span><strong>' + Number(p.price_multiplier || 1.0).toFixed(2) + 'x</strong></div>' +
          '<div class="fm-cell"><span>Ship SLA</span><strong>' + (p.turnaround_hours || 48) + 'h</strong></div>' +
          '<div class="fm-cell"><span>Bond Risk</span><strong class="' + (slashRisk >= 2.4 ? 'risk-hi' : '') + '">' + slashRisk.toFixed(2) + 'x</strong></div>' +
          '<div class="fm-cell"><span>Avail Cap</span><strong class="blue">$' + p.available_cap_usd + '</strong></div>' +
        '</div>' +
        '<div class="fleet-mats-row">' + matToggleBtns + '</div>' +
        '<details class="pdp-drawer">' +
          '<summary class="pdp-drawer-sum">' +
            '<span class="pdp-drawer-title">Configure Bid, Wallets &amp; Hardware</span>' +
            '<span class="pdp-drawer-val num">' + p.jobs_completed + ' ships &middot; Gas ' + (p.royalty_wallet_ada || 0).toFixed(0) + ' ADA</span>' +
          '</summary>' +
          '<div class="pdp-drawer-body">' +
            '<div class="fleet-bid-controls" style="margin-bottom:12px">' +
              '<select data-bid-rate="' + escapeHtml(p.machine_id) + '">' +
                '<option value="0.75"' + (Math.abs((p.price_multiplier || 1) - 0.75) < 0.03 ? ' selected' : '') + '>0.75x (-25%)</option>' +
                '<option value="0.85"' + (Math.abs((p.price_multiplier || 1) - 0.85) < 0.03 ? ' selected' : '') + '>0.85x (-15%)</option>' +
                '<option value="0.92"' + (Math.abs((p.price_multiplier || 1) - 0.92) < 0.03 ? ' selected' : '') + '>0.92x (-8%)</option>' +
                '<option value="0.95"' + (Math.abs((p.price_multiplier || 1) - 0.95) < 0.02 ? ' selected' : '') + '>0.95x (-5%)</option>' +
                '<option value="1.00"' + (Math.abs((p.price_multiplier || 1) - 1.00) < 0.03 ? ' selected' : '') + '>1.00x (Std)</option>' +
                '<option value="1.05"' + (Math.abs((p.price_multiplier || 1) - 1.05) < 0.03 ? ' selected' : '') + '>1.05x (+5%)</option>' +
                '<option value="1.15"' + (Math.abs((p.price_multiplier || 1) - 1.15) < 0.04 ? ' selected' : '') + '>1.15x (+15%)</option>' +
                '<option value="1.25"' + (Math.abs((p.price_multiplier || 1) - 1.25) < 0.05 ? ' selected' : '') + '>1.25x (+25%)</option>' +
              '</select>' +
              '<select data-bid-sla="' + escapeHtml(p.machine_id) + '">' +
                '<option value="24"' + ((p.turnaround_hours || 48) <= 24 ? ' selected' : '') + '>24h SLA</option>' +
                '<option value="48"' + ((p.turnaround_hours || 48) === 48 ? ' selected' : '') + '>48h SLA</option>' +
                '<option value="72"' + ((p.turnaround_hours || 48) >= 72 ? ' selected' : '') + '>72h SLA</option>' +
              '</select>' +
              '<input type="text" data-bid-zip="' + escapeHtml(p.machine_id) + '" value="' + escapeHtml(p.postal_code || '') + '" placeholder="ZIP" />' +
              '<button class="btn btn-cta btn-sm" style="width:auto;padding:7px 12px" type="button" data-save-bid="' + escapeHtml(p.machine_id) + '">Save</button>' +
            '</div>' +
            '<div style="font-size:0.74rem;color:var(--text-3);margin-bottom:10px">' +
              'Settlement: <strong style="color:var(--text-2)">' + escapeHtml(p.settlement_rail) + '</strong> &middot; ' +
              'Royalty Wallet B: <strong class="num" style="color:#93c5fd">' + (p.royalty_wallet_ada || 0).toFixed(2) + ' ADA</strong>' +
            '</div>' +
            '<div style="display:flex;gap:7px;flex-wrap:wrap">' +
              '<button class="btn btn-secondary btn-sm" data-probe="' + escapeHtml(p.machine_id) + '">Test Printer</button>' +
              '<button class="btn btn-secondary btn-sm" data-topup="' + escapeHtml(p.machine_id) + '">+200 ADA Bond</button>' +
              '<button class="btn btn-secondary btn-sm" data-rtopup="' + escapeHtml(p.machine_id) + '">+50 ADA Gas</button>' +
              '<a class="btn btn-secondary btn-sm" href="' + escapeHtml(p.moonpay_topup_url || 'https://buy.moonpay.com/?currencyCode=ada') + '" target="_blank" rel="noopener">MoonPay ADA</a>' +
              (p.status === 'Active' ? '<button class="btn btn-danger btn-sm" data-cooldown="' + escapeHtml(p.machine_id) + '">Cooldown</button>' : '') +
            '</div>' +
          '</div>' +
        '</details>';
      wrap.appendChild(el);
    });

    wrap.querySelectorAll('[data-mat-node]').forEach(function (btn) {
      btn.addEventListener('click', async function () {
        var mid = btn.dataset.matNode;
        var code = btn.dataset.matCode;
        var printer = state.printers.find(function (x) { return x.machine_id === mid; });
        if (!printer) return;
        var cur = (printer.supported_materials || ALL_MATERIALS).slice();
        var idx = cur.indexOf(code);
        if (idx !== -1) {
          if (cur.length <= 1) {
            toast('A printer must support at least one filament material.', 'err');
            return;
          }
          cur.splice(idx, 1);
        } else {
          cur.push(code);
        }
        try {
          var res = await api('/api/printers/' + encodeURIComponent(mid) + '/materials', {
            method: 'POST',
            headers: { 'Content-Type': 'application/json' },
            body: JSON.stringify({ supported_materials: cur }),
          });
          toast(mid + ' now supports: ' + res.printer.supported_materials.join(', '), 'ok');
          loadPrinters();
        } catch (e) { toast(e.message, 'err'); }
      });
    });

    wrap.querySelectorAll('[data-save-bid]').forEach(function (btn) {
      btn.addEventListener('click', async function () {
        var mid = btn.dataset.saveBid;
        var rate = parseFloat(wrap.querySelector('[data-bid-rate="' + mid + '"]').value);
        var sla = parseInt(wrap.querySelector('[data-bid-sla="' + mid + '"]').value, 10);
        var zip = wrap.querySelector('[data-bid-zip="' + mid + '"]').value.trim();
        try {
          var res = await api('/api/printers/' + encodeURIComponent(mid) + '/pricing', {
            method: 'POST',
            headers: { 'Content-Type': 'application/json' },
            body: JSON.stringify({ price_multiplier: rate, turnaround_hours: sla, postal_code: zip }),
          });
          toast(
            mid + ' updated: ' + res.printer.price_multiplier.toFixed(2) + 'x rate, ' +
            res.printer.turnaround_hours + 'h SLA (Bond Slash Risk: ' + res.printer.slash_multiplier.toFixed(2) + 'x)',
            'ok'
          );
          loadPrinters();
        } catch (e) { toast(e.message, 'err'); }
      });
    });

    wrap.querySelectorAll('[data-probe]').forEach(function (btn) {
      btn.addEventListener('click', async function () {
        try {
          var res = await api('/api/printers/' + encodeURIComponent(btn.dataset.probe) + '/test-connection', { method: 'POST' });
          toast(btn.dataset.probe + ': ' + (res.details || res.state), 'ok');
        } catch (e) { toast(btn.dataset.probe + ': ' + e.message, 'err'); }
      });
    });

    wrap.querySelectorAll('[data-topup]').forEach(function (btn) {
      btn.addEventListener('click', async function () {
        try {
          await api('/api/printers/' + encodeURIComponent(btn.dataset.topup) + '/topup', {
            method: 'POST',
            headers: { 'Content-Type': 'application/json' },
            body: JSON.stringify({ added_ada: 200 }),
          });
          toast('Added +200 ADA bond to ' + btn.dataset.topup, 'ok');
          loadPrinters();
        } catch (e) { toast(e.message, 'err'); }
      });
    });

    wrap.querySelectorAll('[data-rtopup]').forEach(function (btn) {
      btn.addEventListener('click', async function () {
        try {
          await api('/api/printers/' + encodeURIComponent(btn.dataset.rtopup) + '/royalty-topup', {
            method: 'POST',
            headers: { 'Content-Type': 'application/json' },
            body: JSON.stringify({ added_ada: 50 }),
          });
          toast('Topped up +50 ADA into Royalty & Gas Wallet for ' + btn.dataset.rtopup, 'ok');
          loadPrinters();
        } catch (e) { toast(e.message, 'err'); }
      });
    });

    wrap.querySelectorAll('[data-cooldown]').forEach(function (btn) {
      btn.addEventListener('click', async function () {
        try {
          await api('/api/printers/' + encodeURIComponent(btn.dataset.cooldown) + '/cooldown', { method: 'POST' });
          toast(btn.dataset.cooldown + ' entered 7-day Cooldown.', 'ok');
          loadPrinters();
        } catch (e) { toast(e.message, 'err'); }
      });
    });
  }

  var driverSel = document.getElementById('driverSelect');
  function syncHardwareFields() {
    var drv = driverSel.value;
    document.getElementById('hwFieldsBambu').style.display = (drv === 'bambu' || drv === 'anycubic_lan') ? 'grid' : 'none';
    document.getElementById('hwFieldsRest').style.display = (drv === 'octoprint' || drv === 'moonraker' || drv === 'prusalink') ? 'grid' : 'none';
    var manEl = document.getElementById('hwFieldsManual');
    if (manEl) manEl.style.display = (drv === 'manual' || drv === 'sim') ? 'block' : 'none';
    document.getElementById('hwTestStatus').className = 'hw-status';
  }
  driverSel.addEventListener('change', syncHardwareFields);
  syncHardwareFields();

  function collectPrinterFormBody() {
    var form = document.getElementById('printerForm');
    var fd = new FormData(form);
    var body = {};
    var mats = [];
    fd.forEach(function (v, k) {
      if (k === 'mat_opt') mats.push(v);
      else body[k] = v;
    });
    body.bond_ada = parseFloat(body.bond_ada);
    if (body.price_multiplier) body.price_multiplier = parseFloat(body.price_multiplier);
    if (body.turnaround_hours) body.turnaround_hours = parseInt(body.turnaround_hours, 10);
    body.supported_materials = mats;
    if (body.printer_driver === 'octoprint' || body.printer_driver === 'moonraker' || body.printer_driver === 'prusalink') {
      body.printer_endpoint = document.getElementById('restEndpointInput').value.trim();
    }
    return body;
  }

  document.getElementById('btnTestConn').addEventListener('click', async function () {
    var box = document.getElementById('hwTestStatus');
    box.className = 'hw-status show';
    box.textContent = 'Probing printer hardware...';
    try {
      var res = await api('/api/printers/test-connection', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify(collectPrinterFormBody()),
      });
      box.className = 'hw-status show ok';
      box.textContent = 'Connected: ' + (res.details || res.state);
    } catch (e) {
      box.className = 'hw-status show err';
      box.textContent = e.message;
    }
  });

  document.getElementById('printerForm').addEventListener('submit', async function (e) {
    e.preventDefault();
    try {
      var res = await api('/api/printers', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify(collectPrinterFormBody()),
      });
      toast('Registered ' + res.printer.display_name + ' (' + res.printer.bond_ada + ' ADA bonded)', 'ok');
      e.target.reset();
      syncHardwareFields();
      var addP = document.getElementById('addPrinterPanel');
      if (addP) addP.style.display = 'none';
      loadPrinters();
    } catch (err) {
      toast(err.message, 'err');
    }
  });

  // ---------------------------------------------------------------------------
  // Coherent 2-Step Checkout Modal: 1. Shipping -> 2. Dual-Rail USD Payment -> 3. Confirmed
  // ---------------------------------------------------------------------------

  var checkoutFromSingle = false;

  function setCheckoutStep(stepNum) {
    var s1 = document.getElementById('coStep1');
    var s2 = document.getElementById('coStep2');
    var s3 = document.getElementById('coStep3');
    if (s1) s1.className = 'co-step ' + (stepNum === 1 ? 'active' : 'done');
    if (s2) s2.className = 'co-step ' + ((stepNum === 2 || stepNum === 1.5) ? 'active' : (stepNum > 2 ? 'done' : ''));
    if (s3) s3.className = 'co-step ' + (stepNum === 3 ? 'active' : '');
    document.getElementById('checkoutShippingView').style.display = stepNum === 1 ? 'block' : 'none';
    document.getElementById('checkoutPoolWaitView').style.display = stepNum === 1.5 ? 'block' : 'none';
    document.getElementById('checkoutActiveView').style.display = stepNum === 2 ? 'block' : 'none';
    document.getElementById('checkoutReceiptView').style.display = stepNum === 3 ? 'block' : 'none';
  }

  document.querySelectorAll('#coSortSeg .co-sort-btn').forEach(function (btn) {
    btn.addEventListener('click', function () {
      state.sortStrategy = btn.dataset.sort || 'best_value';
      document.querySelectorAll('#coSortSeg .co-sort-btn').forEach(function (b) {
        b.classList.toggle('active', b === btn);
      });
      renderPrinterSelector();
      refreshShippingStepSummary();
    });
  });
  document.getElementById('btnPoolCancelWait').addEventListener('click', closeCheckoutModal);

  function refreshShippingStepSummary() {
    var item = currentItem();
    var sumEl = document.getElementById('coShipSummary');
    var nextBtn = document.getElementById('btnProceedToPay');
    if (!item || !sumEl) return;
    var q = item.quote;
    var isPool = state.selectedPrinterId === 'POOL';
    var nodeTxt = isPool
      ? 'Open Maker Pool (Uber Dispatch)'
      : ((!state.selectedPrinterId || state.selectedPrinterId === 'auto')
        ? ('Auto-Match (' + (state.sortStrategy === 'cheapest' ? 'Lowest Price' : (state.sortStrategy === 'fastest' ? 'Fastest Delivery' : 'Best Value')) + ')')
        : state.selectedPrinterId);
    sumEl.innerHTML =
      '<div>' +
        '<div class="co-sum-title">' + state.quantity + 'x ' + escapeHtml(item.name) + '</div>' +
        '<div class="co-sum-meta">' + escapeHtml(state.material) + ' &middot; ' + escapeHtml(state.color.name) + ' &middot; ' + escapeHtml(nodeTxt) + '</div>' +
      '</div>' +
      '<div class="co-sum-price num">$' + q.total_usd.toFixed(2) + '</div>';
    if (nextBtn) {
      nextBtn.textContent = isPool
        ? ('Broadcast to Open Maker Pool - Est. $' + q.total_usd.toFixed(2))
        : ('Continue to Payment - $' + q.total_usd.toFixed(2) + ' USD');
    }
  }

  document.getElementById('checkoutBtn').addEventListener('click', function () {
    var item = currentItem();
    if (!item) {
      toast('Select a kit or design first.', 'err');
      return;
    }
    var compat = getCompatiblePrintersForMaterial(state.material);
    if (!compat.length) {
      toast('No active bonded printer currently supports ' + state.material + '. Choose another material.', 'err');
      return;
    }
    var fitWrap = document.getElementById('fitCheckWrap');
    var fitInp = document.getElementById('fitCheckInput');
    if (fitWrap && fitWrap.style.display !== 'none' && fitInp && !fitInp.checked) {
      toast('Please confirm the sizing verification checkbox first.', 'err');
      return;
    }
    checkoutFromSingle = true;
    refreshShippingStepSummary();
    setCheckoutStep(1);
    document.getElementById('checkoutModal').classList.add('open');
  });

  document.getElementById('btnCancelShipping').addEventListener('click', closeCheckoutModal);
  document.getElementById('btnBackToShipping').addEventListener('click', function () {
    clearInterval(state.pollTimer);
    clearInterval(state.tickTimer);
    refreshShippingStepSummary();
    setCheckoutStep(1);
  });

  document.getElementById('btnProceedToPay').addEventListener('click', async function () {
    var item = currentItem();
    if (!item) return;
    var validated = validateShippingFields(
      document.getElementById('buyerName'),
      document.getElementById('shippingAddress'),
      document.getElementById('shippingZip'),
      state.shippingMethod
    );
    if (!validated) return;
    var btn = document.getElementById('btnProceedToPay');
    btn.disabled = true;
    try {
      var payload = {
        item_type: item.item_type,
        kit_id: item.item_type === 'kit' ? item.kit_id : '',
        model_id: item.model_id,
        material: state.material,
        color: state.color.id,
        layer_height: state.layerHeight,
        infill_pct: state.infillPct,
        supports: state.supports,
        shipping_method: state.shippingMethod,
        buyer_region: document.getElementById('checkoutRegionSelect').value || state.buyerRegion || 'US',
        quantity: state.quantity,
        machine_id: state.selectedPrinterId || 'auto',
        sort_strategy: state.sortStrategy || 'best_value',
        buyer_name: validated.buyer_name,
        shipping_address: validated.shipping_address,
        shipping_zip: validated.shipping_zip,
      };
      var res = await api('/api/orders', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify(payload),
      });
      openCheckoutModal(res, true);
    } catch (e) {
      toast(e.message, 'err');
    } finally {
      btn.disabled = false;
    }
  });

  function setCheckoutRail(rail) {
    state.activePayRail = rail;
    document.getElementById('tabRailCard').classList.toggle('active', rail === 'card');
    document.getElementById('tabRailRiverark').classList.toggle('active', rail === 'riverark');
    document.getElementById('panelRailCard').classList.toggle('active', rail === 'card');
    document.getElementById('panelRailRiverark').classList.toggle('active', rail === 'riverark');

    if (state.activeOrderResp && state.activeOrderResp.payment && state.activeOrderResp.payment.dual_rail) {
      var dr = state.activeOrderResp.payment.dual_rail;
      var shown = rail === 'card' ? dr.card_total_usd : dr.riverark_total_usd;
      document.getElementById('modalPayAmt').textContent = '$' + shown.toFixed(2) + ' USD';
    }
  }

  document.getElementById('tabRailCard').addEventListener('click', function () { setCheckoutRail('card'); });
  document.getElementById('tabRailRiverark').addEventListener('click', function () { setCheckoutRail('riverark'); });
  document.getElementById('btnSwitchToRiverark').addEventListener('click', function () { setCheckoutRail('riverark'); });

  async function uploadCornerBadgeIcon(file) {
    if (!file) return;
    try {
      var buf = await file.arrayBuffer();
      var res = await api('/api/icons/upload?filename=' + encodeURIComponent(file.name), {
        method: 'POST',
        headers: { 'Content-Type': 'application/octet-stream', 'X-Filename': file.name },
        body: buf,
      });
      state.designerIconUrl = res.icon_url;
      var prev = document.getElementById('desIconPreview');
      if (prev) prev.innerHTML = '<img src="' + escapeHtml(res.icon_url) + '" alt="Badge Icon" />';
      var st = document.getElementById('desIconStatus');
      if (st) st.textContent = 'Uploaded: ' + res.filename;
      if (state.authUser) state.authUser.badge_icon_url = res.icon_url;
      toast('Corner badge icon saved! It will appear in the lower-right corner of your published thumbnails.', 'ok');
    } catch (err) {
      toast('Icon upload failed: ' + err.message, 'err');
    }
  }

  document.getElementById('btnDesPickIcon').addEventListener('click', function () {
    document.getElementById('desIconInput').click();
  });
  document.getElementById('desIconInput').addEventListener('change', function (e) {
    if (e.target.files && e.target.files[0]) uploadCornerBadgeIcon(e.target.files[0]);
  });
  document.getElementById('btnUploadOpIcon').addEventListener('click', function () {
    document.getElementById('opIconInput').click();
  });
  document.getElementById('opIconInput').addEventListener('change', function (e) {
    if (e.target.files && e.target.files[0]) uploadCornerBadgeIcon(e.target.files[0]);
  });

  function persistActiveCheckoutOrder(orderId) {
    try {
      if (orderId) localStorage.setItem('adosia_active_checkout_order_id', String(orderId));
      else localStorage.removeItem('adosia_active_checkout_order_id');
    } catch (_) {}
  }

  function showOrderReceipt(order) {
    clearInterval(state.pollTimer);
    clearInterval(state.tickTimer);
    persistActiveCheckoutOrder('');
    setCheckoutStep(3);
    document.getElementById('receiptMeta').textContent =
      order.model_name + ' · Paid via ' + (order.payment_rail === 'stripe_card' ? 'Visa / Apple Pay' : 'Bitcoin / riverArk USD');
    document.getElementById('receiptDetails').innerHTML =
      '<div><span>Order ID</span><strong class="mono">' + escapeHtml(order.order_id) + '</strong></div>' +
      '<div><span>Total Paid</span><strong class="num">$' + Number(order.total_usd || 0).toFixed(2) + ' USD</strong></div>' +
      '<div><span>Assigned Maker</span><strong>' + escapeHtml(order.machine_id) + '</strong></div>' +
      '<div><span>Order Status</span><strong>' + escapeHtml(order.print_job_id || order.fulfillment_status || 'Queued') + '</strong></div>';
    document.getElementById('btnReceiptTrack').href = '/track/' + encodeURIComponent(order.order_id);
    document.getElementById('btnReceiptSlip').href = '/api/orders/' + encodeURIComponent(order.order_id) + '/packing-slip';
  }
  document.getElementById('btnReceiptDone').addEventListener('click', closeCheckoutModal);

  function openCheckoutModal(resp, allowBackToShipping) {
    checkoutFromSingle = Boolean(allowBackToShipping);
    var backBtn = document.getElementById('btnBackToShipping');
    if (backBtn) backBtn.style.display = checkoutFromSingle ? 'inline-flex' : 'none';
    state.activeOrder = resp.order;
    state.activeOrderResp = resp;
    if (resp.order && resp.order.order_id && resp.order.payment_status !== 'paid') {
      persistActiveCheckoutOrder(resp.order.order_id);
    }

    // Uber-style Open Maker Pool Broadcast: wait live for first bonded operator to accept
    if (resp.awaiting_operator_claim || (resp.order && resp.order.fulfillment_status === 'open_for_claim')) {
      setCheckoutStep(1.5);
      var wMeta = document.getElementById('poolWaitMeta');
      if (wMeta) {
        wMeta.innerHTML =
          'Order <strong class="mono">' + escapeHtml(resp.order.order_id) + '</strong> (' + escapeHtml(resp.order.model_name) +
          ' &middot; ' + escapeHtml(resp.order.material) + ') is live in the <strong>Open Maker Pool</strong>. ' +
          'Payment opens immediately as soon as a qualified local operator claims your job.';
      }
      document.getElementById('checkoutModal').classList.add('open');
      startPolling();
      return;
    }

    setCheckoutStep(2);
    var pay = resp.payment;
    var dr = pay.dual_rail || {
      base_usd: resp.order.total_usd,
      card_processing_usd: 0,
      card_total_usd: resp.order.total_usd,
      riverark_rail_fee_usd: 0,
      riverark_total_usd: resp.order.total_usd,
      riverark_savings_usd: 0,
    };

    var waiver = Number(dr.ra_creator_fee_waiver_usd || 0);
    document.getElementById('railCardPrice').textContent = '$' + dr.card_total_usd.toFixed(2);
    document.getElementById('railRaPrice').textContent = '$' + dr.riverark_total_usd.toFixed(2) + (dr.riverark_savings_usd > 0 ? ' (Save $' + dr.riverark_savings_usd.toFixed(2) + ')' : '');
    var promoEl = document.getElementById('cardSavePromoText');
    if (promoEl) {
      promoEl.textContent =
        'Save $' + dr.riverark_savings_usd.toFixed(2) + ' when you buy with Bitcoin via riverArk (you can use Verified Cash App or Strike)' +
        (waiver > 0 ? ' - includes $0 Creator Fee (-$' + waiver.toFixed(2) + ') on RiverArk designs!' : '!');
    }
    document.getElementById('cardRailBreakdown').textContent =
      'Order $' + dr.base_usd.toFixed(2) + ' + $' + dr.card_processing_usd.toFixed(2) + ' ($1.00 + 2% card & chargeback protection fee).';
    document.getElementById('riverarkSavingsNote').textContent =
      'Save $' + dr.riverark_savings_usd.toFixed(2) + ' vs Card: 2% off (-$' + (dr.riverark_discount_usd || 0).toFixed(2) + ')' +
      (waiver > 0 ? ' + $0 RiverArk Creator Fee (-$' + waiver.toFixed(2) + ')' : '') +
      ' + $0 card fee - works with Verified Cash App, Strike & Bitcoin Lightning';

    document.getElementById('modalOrderMeta').textContent =
      resp.order.model_name + ' -> ' + resp.order.machine_id;

    window.riverarkQR.draw(document.getElementById('qrCanvas'), pay.bolt11_qr);
    document.getElementById('btnCashApp').href = pay.cash_app_url;
    document.getElementById('btnStrike').href = pay.strike_url;
    document.getElementById('btnLightning').href = pay.lightning_url;
    document.getElementById('btnCopyInv').onclick = function () {
      navigator.clipboard && navigator.clipboard.writeText(pay.bolt11);
      toast('Copied Bitcoin Lightning BOLT11 invoice to clipboard.', 'ok');
    };

    document.getElementById('btnSimPay').style.display = pay.sandbox ? 'inline-flex' : 'none';
    document.getElementById('btnRenewInv').style.display = 'none';

    var cardEnabled = pay.card_enabled !== false;
    document.getElementById('tabRailCard').style.display = cardEnabled ? 'flex' : 'none';
    setCheckoutRail(cardEnabled ? 'card' : 'riverark');

    state.quoteTotalSec = Math.max(15, pay.remaining_seconds || 60);
    state.quoteEndsAtMs = Date.now() + state.quoteTotalSec * 1000;
    document.getElementById('checkoutModal').classList.add('open');
    startPolling();
  }

  function closeCheckoutModal() {
    document.getElementById('checkoutModal').classList.remove('open');
    clearInterval(state.pollTimer);
    clearInterval(state.tickTimer);
    persistActiveCheckoutOrder('');
    state.activeOrder = null;
    state.activeOrderResp = null;
  }

  async function submitCardPayment(method) {
    if (!state.activeOrder) return;
    try {
      var res = await api('/api/orders/' + encodeURIComponent(state.activeOrder.order_id) + '/pay-card', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({ card_method: method }),
      });
      showOrderReceipt(res.order);
      toast(method.toUpperCase() + ' payment settled! Order ' + res.order.order_id + ' dispatched.', 'ok');
      loadPrinters();
      loadOrdersAndAttestations();
    } catch (e) {
      toast('Card payment failed: ' + e.message, 'err');
    }
  }

  document.getElementById('btnPayVisa').addEventListener('click', function () { submitCardPayment('visa'); });
  document.getElementById('btnPayApple').addEventListener('click', function () { submitCardPayment('apple_pay'); });

  function startPolling() {
    clearInterval(state.pollTimer);
    clearInterval(state.tickTimer);

    function tick() {
      var left = Math.max(0, Math.ceil((state.quoteEndsAtMs - Date.now()) / 1000));
      var pct = Math.max(0, Math.min(100, (left / state.quoteTotalSec) * 100));
      document.getElementById('modalPayBar').style.width = pct + '%';
      var el = document.getElementById('modalCountdown');
      if (left > 0) {
        el.textContent = 'Quote locked for ' + left + 's · Verified Cash App / Strike USD settlement';
      } else {
        el.textContent = 'Quote expired';
        document.getElementById('btnRenewInv').style.display = 'inline-flex';
        clearInterval(state.tickTimer);
      }
    }
    if (state.activeOrder && state.activeOrder.fulfillment_status !== 'open_for_claim') {
      tick();
      state.tickTimer = setInterval(tick, 1000);
    }

    state.pollTimer = setInterval(async function () {
      if (!state.activeOrder) return;
      try {
        var st = await api('/api/orders/' + encodeURIComponent(state.activeOrder.order_id) + '/status');
        if (state.activeOrder.fulfillment_status === 'open_for_claim' && st.order && st.order.fulfillment_status !== 'open_for_claim' && st.order.payment_status === 'pending') {
          toast('Maker ' + st.order.machine_id + ' claimed your job! Ready to pay.', 'ok');
          openCheckoutModal(st, checkoutFromSingle);
          return;
        }
        if (st.order.payment_status === 'paid') {
          var oid = st.order.order_id;
          showOrderReceipt(st.order);
          toast('USD settled via riverArk! Order ' + oid + ' dispatched to ' + st.order.machine_id + '.', 'ok');
          loadPrinters();
          loadOrdersAndAttestations();
        } else if (st.order.payment_status === 'timed_out' || st.order.payment_status === 'cancelled') {
          document.getElementById('btnRenewInv').style.display = 'inline-flex';
        }
      } catch (_) {}
    }, 2500);
  }

  document.getElementById('btnCloseModal').addEventListener('click', closeCheckoutModal);
  document.getElementById('btnSimPay').addEventListener('click', async function () {
    if (!state.activeOrder) return;
    try {
      var st = await api('/api/orders/' + encodeURIComponent(state.activeOrder.order_id) + '/simulate-pay', { method: 'POST' });
      showOrderReceipt(st.order);
      toast('Payment settled! Order ' + st.order.order_id + ' queued & printing (' + st.order.print_job_id + ').', 'ok');
      loadPrinters();
      loadOrdersAndAttestations();
    } catch (e) { toast(e.message, 'err'); }
  });
  document.getElementById('btnRenewInv').addEventListener('click', async function () {
    if (!state.activeOrder) return;
    try {
      var st = await api('/api/orders/' + encodeURIComponent(state.activeOrder.order_id) + '/renew', { method: 'POST' });
      openCheckoutModal(st);
    } catch (e) { toast(e.message, 'err'); }
  });

  // ---------------------------------------------------------------------------
  // Fulfillment Orders & Plutus V3 Royalty Attestations (Operator Portal)
  // ---------------------------------------------------------------------------

  async function loadOrdersAndAttestations() {
    if (!isOperatorUnlocked()) {
      state.orders = [];
      state.attestations = [];
      state.poolOrders = [];
      return;
    }
    var ordersUrl = state.authUser ? '/api/orders?scope=mine' : '/api/orders';
    var [ordData, attData, poolData] = await Promise.all([
      api(ordersUrl),
      api('/api/attestations'),
      api('/api/orders/pool').catch(function () { return { orders: [] }; }),
    ]);
    state.orders = ordData.orders || [];
    state.attestations = attData.attestations || [];
    state.poolOrders = poolData.orders || [];
    document.getElementById('oracleVkey').textContent = attData.oracle_vkey || '';
    var kpiOrd = document.getElementById('opKpiOrders');
    var kpiAct = document.getElementById('opKpiActive');
    var kpiShp = document.getElementById('opKpiShipped');
    if (kpiOrd) kpiOrd.textContent = String(state.orders.length);
    if (kpiAct) {
      kpiAct.textContent = String(state.orders.filter(function (o) {
        return o.payment_status === 'paid' && o.fulfillment_status !== 'shipped' &&
          o.fulfillment_status !== 'slashed_missed_deadline' && o.fulfillment_status !== 'refunded_by_operator';
      }).length);
    }
    if (kpiShp) {
      kpiShp.textContent = String(state.orders.filter(function (o) {
        return o.fulfillment_status === 'shipped';
      }).length);
    }
    renderOpenPool();
    renderOrders();
    renderAttestations();
  }

  function renderOpenPool() {
    var wrap = document.getElementById('openPoolList');
    var badge = document.getElementById('openPoolCountBadge');
    if (!wrap) return;
    if (badge) badge.textContent = String(state.poolOrders.length);
    if (!state.poolOrders.length) {
      wrap.innerHTML = '<div style="color:var(--text-3);font-size:0.83rem;padding:8px 0">No open jobs waiting right now. Orders broadcast to the Uber Maker Pool or released by another operator appear here in real time.</div>';
      return;
    }
    var myNodes = (state.authUser ? state.operatorPrinters : state.printers).filter(function (p) {
      return p.status === 'Active';
    });
    wrap.innerHTML = '';
    state.poolOrders.forEach(function (o) {
      var mat = String(o.material || 'PETG').toUpperCase();
      var elig = myNodes.filter(function (p) {
        return (p.supported_materials || ALL_MATERIALS).indexOf(mat) !== -1;
      });
      var opts = elig.map(function (p) {
        return '<option value="' + escapeHtml(p.machine_id) + '">' +
          escapeHtml(p.display_name) + ' (' + Number(p.price_multiplier || 1).toFixed(2) + 'x · ' + (p.turnaround_hours || 48) + 'h SLA · ' + Number(p.slash_multiplier || 2).toFixed(2) + 'x risk)' +
        '</option>';
      }).join('');
      var card = document.createElement('div');
      card.className = 'pool-job-card';
      card.innerHTML =
        '<div class="pool-job-top">' +
          '<div>' +
            '<strong style="font-size:0.93rem">' + escapeHtml(o.model_name) + '</strong> ' +
            '<span class="mono" style="font-size:0.74rem;color:var(--text-3)">' + escapeHtml(o.order_id) + '</span> ' +
            (o.released_from ? '<span class="badge blue">RELEASED FROM ' + escapeHtml(o.released_from) + '</span>' : '<span class="badge orange">LIVE BROADCAST</span>') +
            '<div style="font-size:0.77rem;color:var(--text-2);margin-top:3px">' +
              escapeHtml(mat) + ' (' + escapeHtml(o.color || 'obsidian') + ') &middot; ' + o.filament_grams + 'g &middot; ' + o.print_hours + 'h print &middot; Ship to: <strong>' +
              escapeHtml(o.buyer_region || 'US') + ' ' + escapeHtml(o.shipping_zip || '') + '</strong>' +
            '</div>' +
          '</div>' +
          '<div style="text-align:right">' +
            '<div class="num" style="font-size:1.05rem;font-weight:800;color:#6ee7b7">Est. $' + Number(o.total_usd || 0).toFixed(2) + '</div>' +
            '<div style="font-size:0.71rem;color:var(--text-3)">' + (o.payment_status === 'paid' ? 'Pre-Paid Handoff' : 'Direct USD on Claim') + '</div>' +
          '</div>' +
        '</div>' +
        '<div class="pool-job-actions">' +
          (elig.length
            ? '<select data-claim-node="' + escapeHtml(o.order_id) + '">' + opts + '</select>' +
              '<button class="btn btn-cta btn-sm" style="width:auto;padding:7px 14px" type="button" data-claim-order="' + escapeHtml(o.order_id) + '">Accept &amp; Claim Job</button>'
            : '<span style="font-size:0.76rem;color:#fca5a5">None of your active printers currently support ' + escapeHtml(mat) + '. Enable ' + escapeHtml(mat) + ' in Fleet to claim.</span>') +
        '</div>';
      wrap.appendChild(card);
    });

    wrap.querySelectorAll('[data-claim-order]').forEach(function (btn) {
      btn.addEventListener('click', async function () {
        var oid = btn.dataset.claimOrder;
        var sel = wrap.querySelector('[data-claim-node="' + oid + '"]');
        var mid = sel ? sel.value : '';
        if (!mid) return;
        try {
          var res = await api('/api/orders/' + encodeURIComponent(oid) + '/claim', {
            method: 'POST',
            headers: { 'Content-Type': 'application/json' },
            body: JSON.stringify({ machine_id: mid }),
          });
          toast('Claimed ' + oid + ' onto ' + mid + ' ($' + Number(res.order.total_usd || 0).toFixed(2) + ', ' + res.order.turnaround_hours + 'h SLA, ' + res.order.slash_multiplier + 'x bond risk)!', 'ok');
          loadOrdersAndAttestations();
          loadPrinters();
        } catch (e) { toast(e.message, 'err'); }
      });
    });
  }

  document.getElementById('btnRefreshPool').addEventListener('click', loadOrdersAndAttestations);

  document.querySelectorAll('#opOrdersSubTabs .seg-btn').forEach(function (btn) {
    btn.addEventListener('click', function () {
      var target = btn.dataset.opsub;
      document.querySelectorAll('#opOrdersSubTabs .seg-btn').forEach(function (b) {
        b.classList.toggle('active', b === btn);
      });
      document.querySelectorAll('#tab-orders .op-subpanel').forEach(function (p) {
        p.classList.toggle('active', p.id === 'opSub-' + target);
      });
    });
  });

  document.getElementById('btnToggleAddPrinter').addEventListener('click', function () {
    var panel = document.getElementById('addPrinterPanel');
    if (!panel) return;
    var show = panel.style.display === 'none';
    panel.style.display = show ? 'block' : 'none';
    if (show) panel.scrollIntoView({ behavior: 'smooth', block: 'nearest' });
  });
  document.getElementById('btnCloseAddPrinter').addEventListener('click', function () {
    var panel = document.getElementById('addPrinterPanel');
    if (panel) panel.style.display = 'none';
  });

  function renderOrders() {
    var wrap = document.getElementById('ordersList');
    if (!state.orders.length) {
      wrap.innerHTML = '<div style="color:var(--text-3);font-size:0.85rem;padding:20px 0">No print orders yet - create one from the Marketplace or 3D Print Studio.</div>';
      return;
    }
    wrap.innerHTML = '';
    state.orders.forEach(function (o) {
      var paid = o.payment_status === 'paid';
      var printing = o.fulfillment_status === 'printing' || o.fulfillment_status === 'shipped';
      var shipped = o.fulfillment_status === 'shipped';
      var slashed = o.fulfillment_status === 'slashed_missed_deadline';
      var refunded = o.fulfillment_status === 'refunded_by_operator';
      var parts = [];
      try { parts = JSON.parse(o.parts_json || '[]'); } catch (_) {}

      var partsSummary = ((o.item_type === 'kit' || o.item_type === 'bundle') && parts.length)
        ? '<div style="font-size:0.74rem;color:#fdba74;margin-top:3px">BOM: ' +
            parts.map(function (p) { return p.quantity + 'x ' + escapeHtml(p.name); }).join(' · ') + '</div>'
        : '';
      var rescueTag = o.rescued_from
        ? '<span class="badge green" style="margin-left:4px">RESCUED FROM ' + escapeHtml(o.rescued_from) + '</span>'
        : '';
      var railBadge = o.payment_rail === 'stripe_card'
        ? '<span class="badge blue" style="margin-left:4px">VISA / CARD</span>'
        : '<span class="badge orange" style="margin-left:4px">RIVERARK USD</span>';
      var defectBadge = o.dispute_status === 'open_48h_cure'
        ? '<span class="badge danger" style="margin-left:4px">48H DISPUTE: ' + escapeHtml((o.dispute_kind || '').toUpperCase()) + '</span>'
        : (o.swap_credit_code
          ? '<span class="badge green" style="margin-left:4px">SWAP ' + escapeHtml(o.swap_credit_code) + '</span>'
          : (o.defect_status ? '<span class="badge orange" style="margin-left:4px">' + escapeHtml(o.defect_status.toUpperCase()) + '</span>' : ''));
      var orderDesignKey = (o.item_type === 'kit' ? 'kit' : 'single') + ':' + o.model_id;

      var card = document.createElement('div');
      card.className = 'order-card';
      card.innerHTML =
        '<div class="order-head">' +
          '<div>' +
            '<strong style="font-size:0.95rem">' + escapeHtml(o.model_name) + '</strong> ' +
            (o.item_type === 'kit' ? '<span class="badge orange" style="margin-right:4px">KIT</span>' : '') +
            (o.item_type === 'bundle' ? '<span class="badge blue" style="margin-right:4px">CART BOM</span>' : '') +
            '<span class="mono" style="font-size:0.75rem;color:var(--text-3)">' + escapeHtml(o.order_id) + '</span>' +
            railBadge + rescueTag + defectBadge +
            '<div style="font-size:0.78rem;color:var(--text-2);margin-top:2px">' +
              escapeHtml(o.material) + ' (' + escapeHtml(o.color || 'obsidian') + ') &middot; ' +
              escapeHtml(o.layer_height || '0.20') + 'mm &middot; ' + (o.infill_pct || 20) + '% infill &middot; ' + o.filament_grams + 'g' +
              ' &middot; <span style="color:#93c5fd">Cardano Royalty: ' + (o.royalty_ada || 0) + ' ADA -> ' + escapeHtml(o.designer_handle || 'RiverArk Official') + '</span>' +
            '</div>' +
            partsSummary +
            (o.dispute_status === 'open_48h_cure'
              ? '<div style="margin-top:6px;padding:7px 9px;border-radius:8px;background:rgba(239,68,68,0.12);border:1px solid rgba(239,68,68,0.35);font-size:0.75rem;color:#fecaca">' +
                  '<strong>Buyer Claim (' + escapeHtml(o.dispute_kind) + '):</strong> ' + escapeHtml(o.dispute_reason) +
                  (o.dispute_evidence ? ' &middot; Evidence: ' + escapeHtml(o.dispute_evidence) : '') +
                  '<div style="margin-top:6px;display:flex;gap:6px;flex-wrap:wrap">' +
                    '<button class="btn btn-green btn-sm" data-dresolve="' + escapeHtml(o.order_id) + '" data-dact="free_reprint">Approve 0%-Fee Free Reprint</button>' +
                    '<button class="btn btn-secondary btn-sm" data-dresolve="' + escapeHtml(o.order_id) + '" data-dact="quarantine_cad">Confirm CAD Defect (No Slash -> v2)</button>' +
                    '<button class="btn btn-secondary btn-sm" data-dresolve="' + escapeHtml(o.order_id) + '" data-dact="kit_swap">Issue Equal-Value Kit Swap</button>' +
                  '</div>' +
                '</div>'
              : '') +
          '</div>' +
          '<div style="text-align:right">' +
            '<div class="num" style="font-weight:750;font-size:1rem">$' + o.total_usd.toFixed(2) + ' USD</div>' +
            '<div class="mono" style="font-size:0.74rem;color:var(--text-3)">' + escapeHtml(o.machine_id) + '</div>' +
          '</div>' +
        '</div>' +

        '<div class="stepper">' +
          '<div class="step ' + (paid ? 'done' : 'active') + '">1. USD Paid</div>' +
          '<div class="step ' + (slashed ? 'err' : (shipped ? 'done' : (printing ? 'active' : ''))) + '">2. Slicing &amp; Print</div>' +
          '<div class="step ' + (slashed ? 'err' : (shipped ? 'done' : '')) + '">3. Carrier Ship</div>' +
          '<div class="step ' + (slashed ? 'err' : (shipped ? 'done' : '')) + '">4. CIP-68 + ADA Royalty</div>' +
        '</div>' +

        '<div class="order-body-grid">' +
          '<div class="ship-box">' +
            '<div class="ship-box-title">Ship To (' + escapeHtml((o.shipping_method || 'usps_ground').replace('_', ' ').toUpperCase()) + ')</div>' +
            '<div><strong>' + escapeHtml(o.buyer_name) + '</strong></div>' +
            '<div style="color:var(--text-2)">' + escapeHtml(o.shipping_address || 'Address on file') + ' ' + escapeHtml(o.shipping_zip) + '</div>' +
            (o.print_job_id ? '<div class="mono" style="font-size:0.72rem;color:var(--text-3);margin-top:4px">Job: ' + escapeHtml(o.print_job_id) + '</div>' : '') +
          '</div>' +
          '<div class="ship-box">' +
            '<div class="ship-box-title">eBay-Grade Shipping Label, Tracking &amp; Protection</div>' +
            (shipped
              ? '<div style="color:#34d399;font-weight:600">' + escapeHtml(o.carrier) + ': ' +
                  (o.tracking_url
                    ? '<a href="' + escapeHtml(o.tracking_url) + '" target="_blank" rel="noopener" style="color:#6ee7b7">' + escapeHtml(o.tracking_number) + '</a>'
                    : escapeHtml(o.tracking_number)) +
                  ' <span class="badge ' + (o.carrier_status === 'delivered' ? 'green' : 'blue') + '" style="margin-left:4px">' + escapeHtml((o.carrier_status || 'in_transit').toUpperCase()) + '</span>' +
                '</div>' +
                '<div style="font-size:0.75rem;color:var(--text-2);margin-top:3px">CIP-68 + ' + (o.royalty_ada || 0) + ' ADA Royalty Signed</div>' +
                '<div style="margin-top:8px;display:flex;gap:6px;flex-wrap:wrap">' +
                  '<a class="btn btn-secondary btn-sm" href="/api/orders/' + encodeURIComponent(o.order_id) + '/shipping-label" target="_blank" rel="noopener">4x6 Label</a>' +
                  '<a class="btn btn-secondary btn-sm" href="/track/' + encodeURIComponent(o.order_id) + '" target="_blank" rel="noopener">Track &amp; Review</a>' +
                  (o.carrier_status !== 'delivered' ? '<button class="btn btn-green btn-sm" data-delivered="' + escapeHtml(o.order_id) + '">Confirm Carrier Delivered</button>' : '') +
                '</div>'
              : refunded
                ? '<div style="color:#60a5fa;font-weight:600">Operator Self-Refunded via Strike</div><div class="mono" style="font-size:0.74rem;color:var(--text-2);margin-top:2px">' + escapeHtml(o.refund_reference) + ' (No ADA slash)</div>'
              : slashed
                ? '<div style="color:#f87171;font-weight:600">Missed deadline - ADA bond donated to Cardano Treasury</div>'
                : paid
                  ? '<div style="display:flex;gap:6px;margin-bottom:8px">' +
                      '<select data-carrier="' + escapeHtml(o.order_id) + '" style="width:104px;padding:6px"><option>USPS</option><option>UPS</option><option>FEDEX</option><option>DHL</option><option>ROYAL MAIL</option><option>CANADA POST</option><option>LOCAL POST</option></select>' +
                      '<input data-track="' + escapeHtml(o.order_id) + '" type="text" placeholder="Tracking #" style="padding:6px 8px" />' +
                    '</div>' +
                    '<div style="display:flex;gap:6px;flex-wrap:wrap">' +
                      '<a class="btn btn-cta btn-sm" style="width:auto;padding:7px 11px" href="/api/orders/' + encodeURIComponent(o.order_id) + '/stl-bundle" download>Download STL (.zip)</a>' +
                      '<button class="btn btn-green btn-sm" data-ship="' + escapeHtml(o.order_id) + '">Mark Shipped</button>' +
                      '<a class="btn btn-secondary btn-sm" href="/api/orders/' + encodeURIComponent(o.order_id) + '/shipping-label" target="_blank" rel="noopener">4x6 Label</a>' +
                    '</div>' +
                    '<details class="op-more-menu">' +
                      '<summary>More Actions &#9662;</summary>' +
                      '<div class="op-more-actions">' +
                        '<a class="btn btn-secondary btn-sm" href="/api/orders/' + encodeURIComponent(o.order_id) + '/packing-slip" target="_blank" rel="noopener">Packing Slip</a>' +
                        '<a class="btn btn-secondary btn-sm" href="/track/' + encodeURIComponent(o.order_id) + '" target="_blank" rel="noopener">Track Page</a>' +
                        '<button class="btn btn-secondary btn-sm" data-release-pool="' + escapeHtml(o.order_id) + '">Release to Pool</button>' +
                        '<button class="btn btn-secondary btn-sm" data-flagcad="' + escapeHtml(orderDesignKey) + '" data-flagord="' + escapeHtml(o.order_id) + '">Flag CAD Defect</button>' +
                        '<button class="btn btn-secondary btn-sm" data-kitswap="' + escapeHtml(o.order_id) + '">Kit Swap</button>' +
                        '<button class="btn btn-danger btn-sm" data-rescue="' + escapeHtml(o.order_id) + '">Rescue -> Backup</button>' +
                      '</div>' +
                    '</details>'
                  : '<div style="color:var(--text-3)">Awaiting USD payment (Visa / Apple Pay or riverArk).</div>'
            ) +
          '</div>' +
        '</div>';
      wrap.appendChild(card);
    });

    wrap.querySelectorAll('[data-delivered]').forEach(function (btn) {
      btn.addEventListener('click', async function () {
        try {
          await api('/api/orders/' + encodeURIComponent(btn.dataset.delivered) + '/carrier-status', {
            method: 'POST',
            headers: { 'Content-Type': 'application/json' },
            body: JSON.stringify({ carrier_status: 'delivered' }),
          });
          toast('Carrier delivery scan recorded - Operator ADA bond protected against INR claims.', 'ok');
          loadOrdersAndAttestations();
        } catch (e) { toast(e.message, 'err'); }
      });
    });

    wrap.querySelectorAll('[data-flagcad]').forEach(function (btn) {
      btn.addEventListener('click', async function () {
        var reason = window.prompt('Describe the CAD/fit defect caught on the print bed (Operator bond is NOT slashed):', 'Tight fit / geometry issue - needs v2 revision.');
        if (!reason) return;
        try {
          await api('/api/designs/quarantine', {
            method: 'POST',
            headers: { 'Content-Type': 'application/json' },
            body: JSON.stringify({
              design_key: btn.dataset.flagcad,
              order_id: btn.dataset.flagord,
              reason: reason,
              flagged_by: 'Operator Fulfillment QC',
            }),
          });
          toast('Design quarantined for v2 revision (Operator ADA bond 100% protected).', 'ok');
          loadOrdersAndAttestations();
          loadCatalog();
        } catch (e) { toast(e.message, 'err'); }
      });
    });

    wrap.querySelectorAll('[data-kitswap]').forEach(function (btn) {
      btn.addEventListener('click', async function () {
        try {
          var res = await api('/api/orders/' + encodeURIComponent(btn.dataset.kitswap) + '/kit-swap', { method: 'POST' });
          toast('Issued 0%-fee Same-Operator Kit Swap voucher: ' + res.swap_credit_code + ' ($' + res.credit_usd.toFixed(2) + ')', 'ok');
          loadOrdersAndAttestations();
        } catch (e) { toast(e.message, 'err'); }
      });
    });

    wrap.querySelectorAll('[data-dresolve]').forEach(function (btn) {
      btn.addEventListener('click', async function () {
        try {
          await api('/api/orders/' + encodeURIComponent(btn.dataset.dresolve) + '/dispute/resolve', {
            method: 'POST',
            headers: { 'Content-Type': 'application/json' },
            body: JSON.stringify({ action: btn.dataset.dact }),
          });
          toast('Resolved dispute via ' + btn.dataset.dact + ' (0% fiat refund fee lost, zero bond slash).', 'ok');
          loadOrdersAndAttestations();
          loadCatalog();
        } catch (e) { toast(e.message, 'err'); }
      });
    });

    wrap.querySelectorAll('[data-ship]').forEach(function (btn) {
      btn.addEventListener('click', async function () {
        var oid = btn.dataset.ship;
        var carrier = wrap.querySelector('[data-carrier="' + oid + '"]').value;
        var inp = wrap.querySelector('[data-track="' + oid + '"]');
        var tracking = (inp && inp.value.trim()) || ('940011189922' + Math.floor(100000 + Math.random() * 900000));
        try {
          await api('/api/orders/' + encodeURIComponent(oid) + '/ship', {
            method: 'POST',
            headers: { 'Content-Type': 'application/json' },
            body: JSON.stringify({ carrier: carrier, tracking_number: tracking }),
          });
          toast('Shipped ' + oid + ' & signed atomic Plutus V3 CIP-68 + Designer ADA Royalty proof!', 'ok');
          loadOrdersAndAttestations();
          loadPrinters();
        } catch (e) { toast(e.message, 'err'); }
      });
    });

    wrap.querySelectorAll('[data-refund]').forEach(function (btn) {
      btn.addEventListener('click', async function () {
        var ref = window.prompt('Enter Strike / Lightning refund receipt ID (avoids 2x ADA slash):', 'strike-refund-' + Date.now());
        if (!ref) return;
        try {
          await api('/api/orders/' + encodeURIComponent(btn.dataset.refund) + '/self-refund', {
            method: 'POST',
            headers: { 'Content-Type': 'application/json' },
            body: JSON.stringify({ refund_reference: ref }),
          });
          toast('Recorded direct Strike self-refund - bond spared.', 'ok');
          loadOrdersAndAttestations();
          loadPrinters();
        } catch (e) { toast(e.message, 'err'); }
      });
    });

    wrap.querySelectorAll('[data-release-pool]').forEach(function (btn) {
      btn.addEventListener('click', async function () {
        try {
          await api('/api/orders/' + encodeURIComponent(btn.dataset.releasePool) + '/release', { method: 'POST' });
          toast('Released ' + btn.dataset.releasePool + ' to the Open Job Pool for another bonded maker to claim.', 'ok');
          loadOrdersAndAttestations();
          loadPrinters();
        } catch (e) { toast(e.message, 'err'); }
      });
    });

    wrap.querySelectorAll('[data-rescue]').forEach(function (btn) {
      btn.addEventListener('click', async function () {
        try {
          var res = await api('/api/orders/' + encodeURIComponent(btn.dataset.rescue) + '/rescue', {
            method: 'POST',
            headers: { 'Content-Type': 'application/json' },
            body: JSON.stringify({}),
          });
          toast(
            'Rescued! Reassigned to ' + res.backup_printer.display_name +
            ' (+' + res.bounty_ada + ' ADA bounty) & donated ' + res.treasury_ada + ' ADA to Cardano Treasury.',
            'ok'
          );
          loadOrdersAndAttestations();
          loadPrinters();
        } catch (e) { toast(e.message, 'err'); }
      });
    });
  }

  function renderAttestations() {
    var wrap = document.getElementById('attestationsList');
    if (!state.attestations.length) {
      wrap.innerHTML = '<div style="color:var(--text-3);font-size:0.83rem">Ship an order to generate your first Plutus V3 Ed25519 Royalty &amp; CIP-68 attestation.</div>';
      return;
    }
    wrap.innerHTML = '';
    state.attestations.forEach(function (a) {
      var det = document.createElement('details');
      det.className = 'proof-drawer';
      det.innerHTML =
        '<summary>' +
          '<span class="badge ' + (a.kind.indexOf('Slash') >= 0 ? 'danger' : 'green') + '" style="margin-right:8px">' + escapeHtml(a.kind) + '</span>' +
          '<strong>' + escapeHtml(a.machine_id) + '</strong> &middot; ' + escapeHtml(a.order_id) + ' (nonce #' + a.nonce + ')' +
        '</summary>' +
        '<pre class="proof-code">' + escapeHtml(JSON.stringify(a.payload, null, 2)) + '</pre>';
      wrap.appendChild(det);
    });
  }

  var btnAdmTok = document.getElementById('btnAdminToken');
  if (btnAdmTok) {
    btnAdmTok.addEventListener('click', function () {
      var current = localStorage.getItem('adosia_operator_token') || '';
      var next = window.prompt('Enter ADOSIA_ADMIN_TOKEN (leave blank to clear):', current);
      if (next === null) return;
      if (next.trim()) {
        localStorage.setItem('adosia_operator_token', next.trim());
        toast('Operator token saved in browser storage.', 'ok');
      } else {
        localStorage.removeItem('adosia_operator_token');
        toast('Operator token cleared.', 'ok');
      }
      renderAuthUI();
      if (isOperatorUnlocked()) {
        loadPrinters();
        if (state.activeTab === 'orders') loadOrdersAndAttestations();
      }
    });
  }

  document.getElementById('btnSyncCardano').addEventListener('click', async function () {
    var addr = document.getElementById('syncScriptAddr').value.trim();
    if (!addr) {
      toast('Enter your deployed printer_bond script address first.', 'err');
      return;
    }
    try {
      var res = await api('/api/cardano/sync', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({
          provider: document.getElementById('syncProvider').value,
          network: document.getElementById('syncNetwork').value,
          script_address: addr,
          endpoint_url: document.getElementById('syncEndpoint').value.trim(),
        }),
      });
      toast('Synced ' + res.synced_count + ' on-chain printer bond(s) via ' + res.provider.toUpperCase() + '.', 'ok');
      loadPrinters();
    } catch (e) {
      toast('Cardano sync failed: ' + e.message, 'err');
    }
  });

  // ---------------------------------------------------------------------------
  // Unified Authentication, Account Menu, Role Banners & CIP-30 Wallet Binding
  // ---------------------------------------------------------------------------

  function openAuthModal(intendedRole) {
    state.authIntendedRole = intendedRole || 'buyer';
    document.getElementById('magicResultBox').style.display = 'none';
    document.getElementById('devGoogleBox').style.display = 'none';
    var showGoogle = Boolean(state.authProviders && (state.authProviders.google_live || state.authProviders.dev_auth_enabled));
    var gBtn = document.getElementById('btnGoogleSignIn');
    var orDiv = document.querySelector('#authModal .auth-or');
    if (gBtn) gBtn.style.display = showGoogle ? 'flex' : 'none';
    if (orDiv) orDiv.style.display = showGoogle ? 'flex' : 'none';
    document.getElementById('authModal').classList.add('open');
  }

  function closeAuthModal() {
    document.getElementById('authModal').classList.remove('open');
  }

  function closeAccountDropdown() {
    var dd = document.getElementById('accountDropdown');
    var btn = document.getElementById('btnAccountMenu');
    if (dd) dd.style.display = 'none';
    if (btn) btn.setAttribute('aria-expanded', 'false');
  }

  function prefillFormsFromUser(u) {
    if (!u) return;
    var bName = document.getElementById('buyerName');
    if (bName && !bName.value.trim() && u.display_name) bName.value = u.display_name;
    var cbName = document.getElementById('cartBuyerName');
    if (cbName && !cbName.value.trim() && u.display_name) cbName.value = u.display_name;
    var dHandle = document.getElementById('desHandle');
    if (dHandle && (!dHandle.value.trim() || dHandle.value.trim() === 'Community Designer') && u.default_designer_handle) {
      dHandle.value = u.default_designer_handle;
    }
    var dAddr = document.getElementById('desAddress');
    if (dAddr && !dAddr.value.trim() && u.cardano_address) dAddr.value = u.cardano_address;
    var pForm = document.getElementById('printerForm');
    if (pForm && u.cardano_address) {
      var pRoy = pForm.querySelector('input[name="royalty_wallet_address"]');
      if (pRoy && !pRoy.value.trim()) pRoy.value = u.cardano_address;
    }
  }

  function renderAuthUI() {
    var u = state.authUser;
    var btnOpen = document.getElementById('btnOpenAuth');
    var acctWrap = document.getElementById('accountMenuWrap');
    var gLbl = document.getElementById('btnGoogleSignInLbl');
    if (gLbl) {
      gLbl.textContent = 'Continue with Google';
    }

    if (u) {
      if (btnOpen) btnOpen.style.display = 'none';
      if (acctWrap) acctWrap.style.display = 'block';
      var av = document.getElementById('acctAvatar');
      if (av) {
        if (u.avatar_url) {
          av.innerHTML = '<img src="' + escapeHtml(u.avatar_url) + '" alt="" />';
        } else {
          av.textContent = (u.display_name || u.email || 'A').charAt(0).toUpperCase();
        }
      }
      var lbl = document.getElementById('acctLabel');
      if (lbl) lbl.textContent = (u.display_name || u.email || 'Account').split(' ')[0];
      var ddName = document.getElementById('acctDdName');
      if (ddName) ddName.textContent = u.display_name || 'Adosia Member';
      var ddEmail = document.getElementById('acctDdEmail');
      if (ddEmail) ddEmail.textContent = u.email || '';
      var ddRoles = document.getElementById('acctDdRoles');
      if (ddRoles) {
        ddRoles.innerHTML = (u.roles || ['buyer']).map(function (r) {
          return '<span class="acct-role-chip">' + escapeHtml(r) + '</span>';
        }).join('');
      }
      prefillFormsFromUser(u);
    } else {
      if (btnOpen) btnOpen.style.display = 'inline-flex';
      if (acctWrap) acctWrap.style.display = 'none';
      closeAccountDropdown();
    }

    // Designer Studio Auth Banner
    var desBanner = document.getElementById('designerAuthBanner');
    if (desBanner) {
      if (u) {
        desBanner.className = 'role-auth-banner signed-in';
        desBanner.innerHTML =
          '<div>Signed in as <strong>' + escapeHtml(u.display_name || u.email) + '</strong> (' +
            escapeHtml(u.default_designer_handle || '@creator') + ')' +
            (u.cardano_address
              ? ' &middot; Payout wallet <code class="mono">' + escapeHtml(u.cardano_address.slice(0, 14)) + '...</code>'
              : ' &middot; No Cardano payout address linked yet') +
          '</div>' +
          '<div class="rab-actions">' +
            '<button class="btn btn-secondary btn-sm" type="button" id="btnDesLinkWallet">' +
              (u.cardano_address ? 'Update Cardano Wallet' : 'Link Cardano Wallet') +
            '</button>' +
          '</div>';
        var bDesW = document.getElementById('btnDesLinkWallet');
        if (bDesW) bDesW.addEventListener('click', openWalletModal);
      } else {
        desBanner.className = 'role-auth-banner';
        desBanner.innerHTML =
          '<div><strong>Sign in to claim your Creator Profile</strong> - auto-fill your handle &amp; Cardano ADA royalty address across sessions.</div>' +
          '<div class="rab-actions"><button class="btn btn-cta btn-sm" type="button" id="btnDesSignIn">Sign In with Google / Email</button></div>';
        var bDesS = document.getElementById('btnDesSignIn');
        if (bDesS) bDesS.addEventListener('click', function () { openAuthModal('designer'); });
      }
    }

    // Operator Portal Auth Banner
    var opBanner = document.getElementById('operatorAuthBanner');
    if (opBanner) {
      if (u) {
        var hasOp = (u.roles || []).indexOf('operator') !== -1;
        opBanner.className = 'role-auth-banner signed-in';
        opBanner.innerHTML =
          '<div><strong>Operator Account:</strong> ' + escapeHtml(u.display_name || u.email) +
            (hasOp ? ' &middot; Multi-tenant isolation active (showing your fleet &amp; orders)' : ' &middot; Enable Operator role to register &amp; manage your printers') +
            (u.cardano_address ? ' &middot; CIP-30 <code class="mono">' + escapeHtml(u.cardano_address.slice(0, 14)) + '...</code>' : '') +
          '</div>' +
          '<div class="rab-actions">' +
            (!hasOp ? '<button class="btn btn-cta btn-sm" type="button" id="btnEnableOpRole">Enable Operator Access</button>' : '') +
            '<button class="btn btn-secondary btn-sm" type="button" id="btnOpLinkWallet">' +
              (u.cardano_address ? 'Cardano Wallet Linked' : 'Connect Cardano Wallet') +
            '</button>' +
          '</div>';
        var bEnOp = document.getElementById('btnEnableOpRole');
        if (bEnOp) {
          bEnOp.addEventListener('click', async function () {
            try {
              var res = await api('/api/auth/enable-role', {
                method: 'POST',
                headers: { 'Content-Type': 'application/json' },
                body: JSON.stringify({ role: 'operator' }),
              });
              state.authUser = res.user;
              renderAuthUI();
              loadPrinters();
              loadOrdersAndAttestations();
              toast('Operator access enabled for your account.', 'ok');
            } catch (err) { toast(err.message, 'err'); }
          });
        }
        var bOpW = document.getElementById('btnOpLinkWallet');
        if (bOpW) bOpW.addEventListener('click', openWalletModal);
      } else {
        opBanner.className = 'role-auth-banner';
        opBanner.innerHTML =
          '<div><strong>Operator Sign-In:</strong> Sign in with Google or Email to isolate your printers &amp; bind your Cardano ADA Bond wallet.</div>' +
          '<div class="rab-actions"><button class="btn btn-cta btn-sm" type="button" id="btnOpSignIn">Operator Sign In</button></div>';
        var bOpS = document.getElementById('btnOpSignIn');
        if (bOpS) bOpS.addEventListener('click', function () { openAuthModal('operator'); });
      }
    }

    renderPortalAuthGates();
    renderOperatorReadiness();
  }

  function renderOperatorReadiness() {
    var strip = document.getElementById('opReadinessStrip');
    if (!strip || !isOperatorUnlocked()) return;
    var u = state.authUser;
    var myNodes = state.authUser ? state.operatorPrinters : state.printers;
    var activeNodes = (myNodes || []).filter(function (p) { return p.status === 'Active'; });
    var hasWallet = Boolean((u && u.cardano_address) || activeNodes.some(function (p) { return p.operator_pkh && p.operator_pkh !== '0'.repeat(56); }));
    var minRoyalty = activeNodes.length
      ? Math.min.apply(null, activeNodes.map(function (p) { return Number(p.available_royalty_ada != null ? p.available_royalty_ada : (p.royalty_wallet_ada || 0)); }))
      : 0;
    var royaltyOk = activeNodes.length > 0 && minRoyalty >= 5.0;
    var onchainCount = activeNodes.filter(function (p) { return p.onchain_verified; }).length;

    strip.innerHTML =
      '<div class="op-ready-card ' + (hasWallet ? 'ok' : 'warn') + '">' +
        '<div>' +
          '<div class="op-ready-title">' + (hasWallet ? '✓ 1. Cardano Wallet Linked' : '1. Link Cardano Wallet') + '</div>' +
          '<div class="op-ready-sub">' + (u && u.cardano_address ? escapeHtml(u.cardano_address.slice(0, 16)) + '...' : 'Connect Lace/Eternl or address for ADA bonds') + '</div>' +
        '</div>' +
        (!hasWallet ? '<button type="button" class="btn btn-secondary btn-sm" id="btnReadyWallet">Connect</button>' : '') +
      '</div>' +
      '<div class="op-ready-card ' + (activeNodes.length ? 'ok' : 'warn') + '">' +
        '<div>' +
          '<div class="op-ready-title">' + (activeNodes.length ? ('✓ 2. ' + activeNodes.length + ' Active Bonded Printer' + (activeNodes.length > 1 ? 's' : '')) : '2. Register a Printer Node') + '</div>' +
          '<div class="op-ready-sub">' + (activeNodes.length ? (onchainCount ? (onchainCount + ' synced on-chain via Koios/Kupo') : 'Active in local/staging fleet') : 'Add your printer & lock min 200 ADA bond') + '</div>' +
        '</div>' +
        (!activeNodes.length ? '<button type="button" class="btn btn-secondary btn-sm" id="btnReadyFleet">Add Node</button>' : '') +
      '</div>' +
      '<div class="op-ready-card ' + (royaltyOk ? 'ok' : 'warn') + '">' +
        '<div>' +
          '<div class="op-ready-title">' + (royaltyOk ? '✓ 3. Wallet B Royalty ADA Ready' : '3. Fund Wallet B (Royalties & Gas)') + '</div>' +
          '<div class="op-ready-sub">' + (activeNodes.length ? (minRoyalty.toFixed(1) + ' ADA available for creator payouts') : 'Required before claiming paid jobs') + '</div>' +
        '</div>' +
        (!royaltyOk ? '<button type="button" class="btn btn-secondary btn-sm" id="btnReadyGas">Top Up</button>' : '') +
      '</div>';

    var bW = document.getElementById('btnReadyWallet');
    if (bW) bW.addEventListener('click', openWalletModal);
    var bF = document.getElementById('btnReadyFleet');
    if (bF) bF.addEventListener('click', function () {
      switchTab('fleet');
      var p = document.getElementById('addPrinterPanel');
      if (p) p.style.display = 'block';
    });
    var bG = document.getElementById('btnReadyGas');
    if (bG) bG.addEventListener('click', function () { switchTab('fleet'); });
  }

  function renderPortalAuthGates() {
    var u = state.authUser;
    var opOpen = isOperatorUnlocked();
    var desOpen = isDesignerUnlocked();

    // Update Operator Nav visibility strictly based on unlocked status
    var opNav = document.getElementById('operatorNav');
    if (opNav) {
      opNav.style.display = (state.mode === 'operator' && opOpen) ? 'flex' : 'none';
    }

    // 1. Operator Portal Auth Gates (#tab-orders & #tab-fleet)
    var opGateHtml = '';
    if (!u && !hasAdminToken()) {
      opGateHtml =
        '<div class="portal-gate-icon"><img src="/assets/adosia-icon.png" alt="Adosia" /></div>' +
        '<h2>Operator Portal</h2>' +
        '<p>Sign in with your maker account to view your assigned print queue, claim local jobs, manage your bonded 3D printers, and generate shipping labels.</p>' +
        '<div class="portal-gate-points">' +
          '<div>&bull; <strong>Private Fulfillment Queue:</strong> Buyer shipping details &amp; STL bundles are isolated to your signed-in operator account.</div>' +
          '<div>&bull; <strong>Direct USD Payouts:</strong> Receive 100% direct USD via Stripe Connect &amp; riverArk (Verified Cash App / Strike).</div>' +
          '<div>&bull; <strong>Refundable Cardano Bond:</strong> Stake min 200 ADA to earn print orders and keep 100% of your staking rewards.</div>' +
        '</div>' +
        '<div class="portal-gate-actions">' +
          '<button type="button" class="btn btn-cta" data-gate-signin="operator">Sign In to Operator Portal</button>' +
          '<button type="button" class="btn-link-muted" data-gate-back="marketplace">&larr; Back to Marketplace</button>' +
        '</div>';
    } else if (u && !opOpen) {
      opGateHtml =
        '<div class="portal-gate-icon"><img src="/assets/adosia-icon.png" alt="Adosia" /></div>' +
        '<h2>Activate Operator Access</h2>' +
        '<p>You are signed in as <strong>' + escapeHtml(u.display_name || u.email) + '</strong>. Enable the Operator role to register 3D printers, claim open jobs, and manage local fulfillment.</p>' +
        '<div class="portal-gate-actions">' +
          '<button type="button" class="btn btn-cta" data-gate-enable-op="1">Enable Operator Access</button>' +
          '<button type="button" class="btn-link-muted" data-gate-back="marketplace">&larr; Back to Marketplace</button>' +
        '</div>';
    }

    ['opOrders', 'opFleet'].forEach(function (prefix) {
      var gate = document.getElementById(prefix + 'AuthGate');
      var ws = document.getElementById(prefix + 'Workspace');
      if (gate) {
        gate.style.display = opOpen ? 'none' : 'block';
        if (!opOpen) gate.innerHTML = opGateHtml;
      }
      if (ws) ws.style.display = opOpen ? 'block' : 'none';
    });

    // 2. Designer Studio Auth Gate (#tab-designer)
    var desGate = document.getElementById('designerAuthGate');
    var desWs = document.getElementById('designerWorkspace');
    if (desGate) {
      desGate.style.display = desOpen ? 'none' : 'block';
      if (!desOpen) {
        desGate.innerHTML =
          '<div class="portal-gate-icon"><img src="/assets/adosia-icon.png" alt="Adosia" /></div>' +
          '<h2>Sell 3D Designs on Adosia</h2>' +
          '<p>Sign in to upload watertight .STL parts or multi-part kits, set your creator badge icon, and earn automatic Cardano ADA royalties every time a print ships.</p>' +
          '<div class="portal-gate-points">' +
            '<div>&bull; <strong>Instant Manifold Check:</strong> Automated watertight &amp; build-plate validation before publishing.</div>' +
            '<div>&bull; <strong>Automatic ADA Royalties:</strong> Paid directly to your Cardano wallet on every shipped order.</div>' +
            '<div>&bull; <strong>Brand Your Listings:</strong> Upload a custom corner icon displayed on all your Marketplace cards.</div>' +
          '</div>' +
          '<div class="portal-gate-actions">' +
            '<button type="button" class="btn btn-cta" data-gate-signin="designer">Sign In to Publish Designs</button>' +
            '<button type="button" class="btn-link-muted" data-gate-back="marketplace">&larr; Back to Marketplace</button>' +
          '</div>';
      }
    }
    if (desWs) desWs.style.display = desOpen ? 'block' : 'none';

    // Bind gate buttons
    document.querySelectorAll('[data-gate-signin]').forEach(function (btn) {
      btn.addEventListener('click', function () { openAuthModal(btn.dataset.gateSignin || 'operator'); });
    });
    document.querySelectorAll('[data-gate-back]').forEach(function (btn) {
      btn.addEventListener('click', function () { switchTab('marketplace'); });
    });
    document.querySelectorAll('[data-gate-enable-op]').forEach(function (btn) {
      btn.addEventListener('click', async function () {
        try {
          var res = await api('/api/auth/enable-role', {
            method: 'POST',
            headers: { 'Content-Type': 'application/json' },
            body: JSON.stringify({ role: 'operator' }),
          });
          state.authUser = res.user;
          renderAuthUI();
          loadPrinters();
          loadOrdersAndAttestations();
          toast('Operator Portal unlocked for your account.', 'ok');
        } catch (err) { toast(err.message, 'err'); }
      });
    });
  }

  async function loadAuthSession() {
    try {
      var res = await api('/api/auth/me');
      state.authUser = res.authenticated ? res.user : null;
      state.authProviders = res.providers || { google_live: false, smtp_live: false };
    } catch (_) {
      state.authUser = null;
    }
    renderAuthUI();
  }

  async function openMyOrdersModal() {
    closeAccountDropdown();
    var modal = document.getElementById('myOrdersModal');
    var list = document.getElementById('myOrdersList');
    modal.classList.add('open');
    list.innerHTML = '<div style="padding:18px 0;color:#71717a;font-size:0.84rem">Loading your orders...</div>';
    try {
      var res = await api('/api/my-orders');
      var orders = res.orders || [];
      if (!orders.length) {
        list.innerHTML = '<div style="padding:18px 0;color:#71717a;font-size:0.84rem">No orders placed under this account yet. Any order you place while signed in appears here automatically.</div>';
        return;
      }
      list.innerHTML = orders.map(function (o) {
        return '<div class="my-order-row">' +
          '<div class="my-order-top">' +
            '<span>' + escapeHtml(o.model_name) + ' (&times;' + o.quantity + ')</span>' +
            '<span class="num">$' + Number(o.total_usd || 0).toFixed(2) + '</span>' +
          '</div>' +
          '<div class="my-order-meta">' +
            '<span class="mono">' + escapeHtml(o.order_id) + '</span> &middot; ' +
            escapeHtml(o.material) + ' &middot; ' +
            escapeHtml(o.payment_status) + ' / ' + escapeHtml(o.fulfillment_status) +
            ' &middot; <a href="/track/' + encodeURIComponent(o.order_id) + '" target="_blank" rel="noopener" style="color:#ea580c;font-weight:700">Track Order &rarr;</a>' +
          '</div>' +
        '</div>';
      }).join('');
    } catch (err) {
      list.innerHTML = '<div style="padding:14px;color:#b91c1c;font-size:0.84rem">' + escapeHtml(err.message) + '</div>';
    }
  }

  function openWalletModal() {
    closeAccountDropdown();
    if (!state.authUser) {
      toast('Sign in first to link a Cardano wallet to your account.', 'err');
      openAuthModal('operator');
      return;
    }
    var modal = document.getElementById('walletModal');
    var wrap = document.getElementById('cip30DetectedWrap');
    var addrInp = document.getElementById('walletAddrInput');
    var handleInp = document.getElementById('walletHandleInput');
    if (addrInp) addrInp.value = state.authUser.cardano_address || '';
    if (handleInp) handleInp.value = state.authUser.default_designer_handle || '';

    var known = ['lace', 'eternl', 'vespr', 'yoroi', 'nami', 'flint'];
    var found = [];
    if (window.cardano) {
      known.forEach(function (k) {
        if (window.cardano[k] && typeof window.cardano[k].enable === 'function') {
          found.push({ id: k, name: (window.cardano[k].name || k).toUpperCase() });
        }
      });
    }
    if (found.length) {
      wrap.innerHTML = found.map(function (w) {
        return '<button class="cip30-btn" type="button" data-cip30="' + escapeHtml(w.id) + '">Connect ' + escapeHtml(w.name) + '</button>';
      }).join('');
      wrap.querySelectorAll('[data-cip30]').forEach(function (btn) {
        btn.addEventListener('click', function () { connectCip30Wallet(btn.dataset.cip30); });
      });
    } else {
      wrap.innerHTML = '<div style="grid-column:1/-1;font-size:0.78rem;color:#52525b;padding:8px 10px;background:#f4f4f5;border-radius:10px">No browser CIP-30 extension (Lace, Eternl, Vespr, Yoroi) detected in this window. Paste your Cardano address below to bind it now.</div>';
    }
    modal.classList.add('open');
  }

  async function connectCip30Wallet(walletKey) {
    try {
      var walletApi = await window.cardano[walletKey].enable();
      var ch = await api('/api/auth/wallet-challenge', { method: 'POST' });
      var changeAddr = '';
      try {
        var used = await walletApi.getUsedAddresses();
        changeAddr = (used && used[0]) || (await walletApi.getChangeAddress()) || '';
      } catch (_) {}
      // CIP-30 returns CBOR hex address; if user also enters bech32 addr1..., prefer bech32
      var existing = document.getElementById('walletAddrInput').value.trim();
      var bech32Addr = existing && (existing.indexOf('addr1') === 0 || existing.indexOf('addr_test1') === 0)
        ? existing
        : '';
      if (!bech32Addr) {
        toast(walletKey.toUpperCase() + ' connected! Paste your bech32 addr1... address below to complete binding.', 'ok');
        document.getElementById('walletAddrInput').focus();
        return;
      }
      var res = await api('/api/auth/wallet-link', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({
          cardano_address: bech32Addr,
          challenge_token: ch.challenge_token,
          default_designer_handle: document.getElementById('walletHandleInput').value.trim(),
          grant_operator: true,
        }),
      });
      state.authUser = res.user;
      renderAuthUI();
      document.getElementById('walletModal').classList.remove('open');
      toast('Linked ' + walletKey.toUpperCase() + ' Cardano wallet to your account!', 'ok');
      loadPrinters();
    } catch (err) {
      toast('Wallet connect failed: ' + err.message, 'err');
    }
  }

  document.getElementById('btnOpenAuth').addEventListener('click', function () { openAuthModal('buyer'); });
  document.getElementById('btnCloseAuthModal').addEventListener('click', closeAuthModal);
  document.getElementById('authModal').addEventListener('click', function (e) {
    if (e.target === e.currentTarget) closeAuthModal();
  });

  document.getElementById('btnGoogleSignIn').addEventListener('click', function () {
    var role = state.authIntendedRole || 'buyer';
    if (state.authProviders.google_live) {
      window.location.href = '/api/auth/google?role=' + encodeURIComponent(role);
    } else {
      var box = document.getElementById('devGoogleBox');
      box.style.display = box.style.display === 'none' ? 'block' : 'none';
      var inp = document.getElementById('devGoogleEmail');
      if (inp && box.style.display === 'block') inp.focus();
    }
  });

  document.getElementById('devGoogleEmail').addEventListener('keydown', function (e) {
    if (e.key === 'Enter') {
      e.preventDefault();
      document.getElementById('btnDevGoogleSubmit').click();
    }
  });

  document.getElementById('btnDevGoogleSubmit').addEventListener('click', async function () {
    var email = document.getElementById('devGoogleEmail').value.trim();
    var role = state.authIntendedRole || 'buyer';
    if (!email) { toast('Enter your email address.', 'err'); return; }
    try {
      var res = await api('/api/auth/dev-google', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({ email: email, intended_role: role }),
      });
      state.authUser = res.user;
      renderAuthUI();
      closeAuthModal();
      toast('Signed in as ' + (res.user.display_name || res.user.email), 'ok');
      loadPrinters();
      if (role === 'designer') switchTab('designer');
      else if (role === 'operator') switchTab('orders');
    } catch (err) { toast(err.message, 'err'); }
  });

  document.getElementById('magicLinkForm').addEventListener('submit', async function (e) {
    e.preventDefault();
    var email = document.getElementById('magicEmail').value.trim();
    var role = state.authIntendedRole || 'buyer';
    var box = document.getElementById('magicResultBox');
    try {
      var res = await api('/api/auth/magic-link', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({ email: email, intended_role: role }),
      });
      box.style.display = 'block';
      if (res.sent_via_email) {
        box.innerHTML = '<strong>Sign-in link sent to ' + escapeHtml(res.email) + '</strong><br/>Check your inbox to finish signing in.';
      } else {
        box.innerHTML =
          'Sign-in link ready for <strong>' + escapeHtml(res.email) + '</strong><br/>' +
          '<a href="' + escapeHtml(res.dev_verify_url) + '">Open Sign-In Link &rarr;</a>';
      }
    } catch (err) { toast(err.message, 'err'); }
  });

  document.getElementById('btnAccountMenu').addEventListener('click', function (e) {
    e.stopPropagation();
    var dd = document.getElementById('accountDropdown');
    var open = dd.style.display === 'none';
    dd.style.display = open ? 'block' : 'none';
    this.setAttribute('aria-expanded', open ? 'true' : 'false');
  });
  document.addEventListener('click', function (e) {
    var wrap = document.getElementById('accountMenuWrap');
    if (wrap && !wrap.contains(e.target)) closeAccountDropdown();
  });

  document.getElementById('btnMenuMyOrders').addEventListener('click', openMyOrdersModal);
  document.getElementById('btnMenuDesigner').addEventListener('click', function () {
    closeAccountDropdown();
    switchTab('designer');
  });
  document.getElementById('btnMenuOperator').addEventListener('click', function () {
    closeAccountDropdown();
    switchTab('orders');
  });
  document.getElementById('btnMenuWallet').addEventListener('click', openWalletModal);
  document.getElementById('btnConnectWallet').addEventListener('click', openWalletModal);

  document.getElementById('btnMenuLogout').addEventListener('click', async function () {
    closeAccountDropdown();
    try {
      await api('/api/auth/logout', { method: 'POST' });
      state.authUser = null;
      renderAuthUI();
      loadPrinters();
      if (state.mode === 'operator') loadOrdersAndAttestations();
      toast('Signed out.', 'ok');
    } catch (err) { toast(err.message, 'err'); }
  });

  document.getElementById('btnCloseMyOrders').addEventListener('click', function () {
    document.getElementById('myOrdersModal').classList.remove('open');
  });
  document.getElementById('myOrdersModal').addEventListener('click', function (e) {
    if (e.target === e.currentTarget) document.getElementById('myOrdersModal').classList.remove('open');
  });

  document.getElementById('btnCloseWalletModal').addEventListener('click', function () {
    document.getElementById('walletModal').classList.remove('open');
  });
  document.getElementById('walletModal').addEventListener('click', function (e) {
    if (e.target === e.currentTarget) document.getElementById('walletModal').classList.remove('open');
  });

  document.getElementById('walletManualForm').addEventListener('submit', async function (e) {
    e.preventDefault();
    try {
      var res = await api('/api/auth/wallet-link', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({
          cardano_address: document.getElementById('walletAddrInput').value.trim(),
          default_designer_handle: document.getElementById('walletHandleInput').value.trim(),
          grant_operator: true,
        }),
      });
      state.authUser = res.user;
      renderAuthUI();
      document.getElementById('walletModal').classList.remove('open');
      toast('Cardano wallet saved & Operator role enabled!', 'ok');
      loadPrinters();
    } catch (err) { toast(err.message, 'err'); }
  });

  // ---------------------------------------------------------------------------
  // Slick Viewport-Safe Floating ? Info Tooltips
  // ---------------------------------------------------------------------------

  function initFloatingTooltips() {
    var pop = document.createElement('div');
    pop.className = 'floating-tip-pop';
    pop.setAttribute('role', 'tooltip');
    document.body.appendChild(pop);
    var activeBtn = null;

    function showTip(btn) {
      var text = btn && btn.getAttribute('data-tip');
      if (!text) return;
      if (activeBtn && activeBtn !== btn) activeBtn.classList.remove('active');
      activeBtn = btn;
      btn.classList.add('active');
      pop.textContent = text;
      pop.classList.add('show');

      var rect = btn.getBoundingClientRect();
      var pw = pop.offsetWidth || 260;
      var ph = pop.offsetHeight || 80;
      var left = rect.left + rect.width / 2 - pw / 2;
      left = Math.max(12, Math.min(window.innerWidth - pw - 12, left));
      var top = rect.top - ph - 10;
      if (top < 12) top = rect.bottom + 10;
      pop.style.left = Math.round(left) + 'px';
      pop.style.top = Math.round(top) + 'px';
    }

    function hideTip() {
      if (activeBtn) activeBtn.classList.remove('active');
      activeBtn = null;
      pop.classList.remove('show');
    }

    document.addEventListener('mouseover', function (e) {
      var btn = e.target && e.target.closest ? e.target.closest('.info-tip') : null;
      if (btn) showTip(btn);
    });
    document.addEventListener('mouseout', function (e) {
      var btn = e.target && e.target.closest ? e.target.closest('.info-tip') : null;
      if (btn && btn === activeBtn) hideTip();
    });
    document.addEventListener('focusin', function (e) {
      var btn = e.target && e.target.closest ? e.target.closest('.info-tip') : null;
      if (btn) showTip(btn);
    });
    document.addEventListener('focusout', function (e) {
      var btn = e.target && e.target.closest ? e.target.closest('.info-tip') : null;
      if (btn && btn === activeBtn) hideTip();
    });
    document.addEventListener('click', function (e) {
      var btn = e.target && e.target.closest ? e.target.closest('.info-tip') : null;
      if (btn) {
        e.preventDefault();
        e.stopPropagation();
        if (activeBtn === btn && pop.classList.contains('show')) hideTip();
        else showTip(btn);
      } else if (activeBtn) {
        hideTip();
      }
    });
    window.addEventListener('scroll', hideTip, true);
  }

  async function restorePendingCheckout() {
    var savedId = '';
    try { savedId = (localStorage.getItem('adosia_active_checkout_order_id') || '').trim(); } catch (_) {}
    if (!savedId) return;
    try {
      var st = await api('/api/orders/' + encodeURIComponent(savedId) + '/status');
      if (!st || !st.order) {
        persistActiveCheckoutOrder('');
        return;
      }
      if (st.order.payment_status === 'paid') {
        document.getElementById('checkoutModal').classList.add('open');
        showOrderReceipt(st.order);
      } else if (st.order.payment_status === 'pending' || st.order.fulfillment_status === 'open_for_claim') {
        openCheckoutModal(st, false);
      } else {
        persistActiveCheckoutOrder('');
      }
    } catch (_) {
      persistActiveCheckoutOrder('');
    }
  }

  // Boot
  initFloatingTooltips();
  renderSwatches();
  syncMaterialButtons();
  updateSlicerSummary();
  renderCartBadge();
  loadAuthSession().then(function () {
    loadCatalog();
    loadPrinters();
    restorePendingCheckout();
    try {
      var params = new URLSearchParams(window.location.search);
      var reqTab = params.get('tab');
      if (reqTab && ['marketplace', 'studio', 'designer', 'orders', 'fleet'].indexOf(reqTab) !== -1) {
        switchTab(reqTab);
        window.history.replaceState({}, '', '/');
      }
    } catch (_) {}
  });

  // Lightweight catalog watcher (1 item per check every 12s so 3,000+ models stay feather-light)
  var lastKnownTotal = null;
  setInterval(async function () {
    if (state.mode !== 'buyer') return;
    try {
      var probe = await api('/api/catalog?page=1&page_size=1');
      var total = probe.catalog_total_count || 0;
      if (lastKnownTotal === null) {
        lastKnownTotal = total;
        return;
      }
      if (total !== lastKnownTotal) {
        var diff = total - lastKnownTotal;
        lastKnownTotal = total;
        if (diff > 0) {
          toast(diff + ' new 3D design(s) added to the Marketplace!', 'ok');
        }
        loadCatalog();
      }
    } catch (_) {}
  }, 12000);
}());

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
  var CHUNK_SIZE = 48;
  var CHUNKS_PER_PAGE = 5;        // Initial 48 + 4 async auto-loads = 240 items per visual page
  var PAGE_SIZE = CHUNK_SIZE * CHUNKS_PER_PAGE;

  var state = {
    mode: 'buyer',           // 'buyer' | 'operator'
    activeTab: 'marketplace',
    items: [],               // Current visual page items (48 up to 240 via 4 async chunks)
    stripItems: [],          // Top featured items for Studio horizontal strip
    selectedItemObj: null,   // Full currently-selected item object in Studio
    categories: [],
    categoryCounts: {},
    catalogTotalCount: 0,
    catalogKitsCount: 0,
    catalogSinglesCount: 0,
    filteredTotalCount: 0,
    page: 1,                 // Visual page (each visual page holds up to 240 items = 5 x 48)
    totalPages: 1,
    loadedChunks: 1,         // Number of 48-item chunks loaded on current visual page (1..5)
    chunkLoading: false,
    catalogQuerySig: '',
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
    colorMode: 'single',
    accentColor: COLORS[2] || COLORS[1],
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
    if (item && item.design_key) return item.design_key;
    if (item && item.item_type === 'pack') return 'pack:' + item.pack_id;
    return item.item_type + ':' + (item.kit_id || item.model_id);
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

  var activeOpSub = 'queue';

  function setOperatorSubPanel(subId) {
    activeOpSub = subId || 'queue';
    document.querySelectorAll('#tab-orders .op-subpanel').forEach(function (p) {
      p.classList.toggle('active', p.id === 'opSub-' + activeOpSub);
    });
    var titleEl = document.getElementById('opSectionTitle');
    var subEl = document.getElementById('opSectionSub');
    if (titleEl && subEl) {
      if (activeOpSub === 'pool') {
        titleEl.textContent = 'Open Jobs';
        subEl.textContent = 'Claim open local print jobs sorted by urgency and payout.';
      } else if (activeOpSub === 'qc') {
        titleEl.textContent = 'Test-Print & Earn';
        subEl.textContent = 'Print catalog designs, upload photo evidence, and claim ADA.';
      } else {
        titleEl.textContent = 'Print Queue';
        subEl.textContent = 'Print assigned orders and confirm carrier shipments.';
      }
    }
    if (activeOpSub === 'qc') {
      if (typeof loadBountyPool === 'function') loadBountyPool();
      requestAnimationFrame(function () {
        if (typeof ensureQcBedViewer === 'function') {
          var v = ensureQcBedViewer();
          if (v) v.render();
        }
      });
    }
  }

  var DEFAULT_PAGE_TITLE = 'Adosia Space Fab - Decentralized 3D Manufacturing & Kit Procurement';
  var _suppressUrlSync = false;

  function productUrlForItem(item) {
    if (!item) return '/';
    if (item.item_type === 'kit' && item.kit_id) {
      return '/p/kit/' + encodeURIComponent(item.kit_id);
    }
    if (item.item_type === 'pack' && item.pack_id) {
      return '/p/pack/' + encodeURIComponent(item.pack_id);
    }
    if (item.model_id) {
      return '/p/single/' + encodeURIComponent(item.model_id);
    }
    return '/';
  }

  function syncBrowserUrlForProduct(item, useReplace) {
    if (_suppressUrlSync || !window.history || !window.history.pushState) return;
    try {
      var target = productUrlForItem(item);
      if (target && target !== '/' && window.location.pathname !== target) {
        if (useReplace) window.history.replaceState({ p: target }, '', target);
        else window.history.pushState({ p: target }, '', target);
      }
      if (item && item.name) {
        document.title = item.name + ' - 3D Printed On-Demand | Adosia Space Fab';
      }
    } catch (_) {}
  }

  function syncBrowserUrlHome(useReplace) {
    if (_suppressUrlSync || !window.history || !window.history.pushState) return;
    try {
      if (window.location.pathname.indexOf('/p/') === 0) {
        if (useReplace) window.history.replaceState({}, '', '/');
        else window.history.pushState({}, '', '/');
      }
      document.title = DEFAULT_PAGE_TITLE;
    } catch (_) {}
  }

  function switchTab(tabId, opSub) {
    if (tabId !== 'studio') {
      if (typeof cancelHeroAutoFade === 'function') cancelHeroAutoFade();
      window._lastHeroStageKey = null;
    }
    state.activeTab = tabId;
    var isOp = (tabId === 'orders' || tabId === 'fleet');
    var opOpen = isOperatorUnlocked();
    state.mode = isOp ? 'operator' : 'buyer';
    if (tabId === 'orders' && opSub) activeOpSub = opSub;

    document.getElementById('buyerNav').style.display = isOp ? 'none' : 'flex';
    document.getElementById('operatorNav').style.display = (isOp && opOpen) ? 'flex' : 'none';
    var cartBtn = document.getElementById('btnOpenCart');
    if (cartBtn) cartBtn.style.display = isOp ? 'none' : 'inline-flex';
    var modeBtn = document.getElementById('btnModeToggle');
    if (modeBtn) {
      modeBtn.textContent = isOp ? '← Marketplace' : 'For Makers';
      modeBtn.classList.toggle('is-operator', isOp);
    }

    // Keep Marketplace highlighted when viewing a product detail page (#tab-studio) or verification explainer (#tab-verification)
    var navHighlight = (tabId === 'studio' || tabId === 'verification') ? 'marketplace' : tabId;
    document.querySelectorAll('.tab-btn').forEach(function (b) {
      if (b.dataset.opsub) {
        b.classList.toggle('active', navHighlight === 'orders' && b.dataset.opsub === activeOpSub);
      } else {
        b.classList.toggle('active', b.dataset.tab === navHighlight);
      }
    });
    document.querySelectorAll('.tab-panel').forEach(function (p) {
      p.classList.toggle('active', p.id === 'tab-' + tabId);
    });

    if (tabId === 'orders') setOperatorSubPanel(activeOpSub);
    if (typeof renderPortalAuthGates === 'function') renderPortalAuthGates();

    if (tabId === 'orders' && opOpen) loadOrdersAndAttestations();
    if (tabId === 'fleet' && opOpen) {
      loadPrinters();
      if (window.AdosiaCardanoTx && typeof window.AdosiaCardanoTx.preloadCryptoLibs === 'function') {
        window.AdosiaCardanoTx.preloadCryptoLibs();
      }
    }
    if (tabId === 'designer' && isDesignerUnlocked()) loadDesignerEarnings();
    if (tabId === 'studio') {
      renderCatalogStrip();
      renderSelectedItem(true);
      var curIt = currentItem();
      if (curIt) syncBrowserUrlForProduct(curIt, false);
      setTimeout(function () { viewer.render(); }, 30);
    } else if (tabId === 'marketplace') {
      syncBrowserUrlHome(false);
    }
    window.scrollTo({ top: 0, behavior: 'instant' });
  }

  function getDefaultOperatorTab() {
    var acct = state.operatorAccount;
    if (acct && acct.setup_steps && acct.setup_steps.ready) return 'orders';
    return 'fleet';
  }

  document.querySelectorAll('.tab-btn').forEach(function (btn) {
    btn.addEventListener('click', function () { switchTab(btn.dataset.tab, btn.dataset.opsub || ''); });
  });
  document.getElementById('btnModeToggle').addEventListener('click', function () {
    switchTab(state.mode === 'buyer' ? getDefaultOperatorTab() : 'marketplace');
  });
  var btnFooterOp = document.getElementById('btnFooterOperator');
  if (btnFooterOp) {
    btnFooterOp.addEventListener('click', function () {
      switchTab(getDefaultOperatorTab());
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

  var btnToggleVerify = document.getElementById('btnToggleVerifyInfo');
  if (btnToggleVerify) {
    btnToggleVerify.addEventListener('click', function () { switchTab('verification'); });
  }
  var btnFooterVerify = document.getElementById('btnFooterVerify');
  if (btnFooterVerify) {
    btnFooterVerify.addEventListener('click', function () { switchTab('verification'); });
  }
  var btnVerBack = document.getElementById('btnVerBackToMarket');
  if (btnVerBack) {
    btnVerBack.addEventListener('click', function () { switchTab('marketplace'); });
  }
  var btnVerBrowse = document.getElementById('btnVerBrowseMarket');
  if (btnVerBrowse) {
    btnVerBrowse.addEventListener('click', function () { switchTab('marketplace'); });
  }
  var btnVerMaker = document.getElementById('btnVerBecomeMaker');
  if (btnVerMaker) {
    btnVerMaker.addEventListener('click', function () { switchTab(getDefaultOperatorTab()); });
  }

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
          tested: 'Green & Gold Verified',
          verified: 'Gold Check (Delivery-Proven)',
          print_tested: 'Green Check (Print-Tested)',
          beta: 'Silver Check (CAD-Verified)',
          quarantined: 'Paused (v2)',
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
    if (opSel && !opSel.value && state.selectedKey) {
      opSel.value = state.selectedKey;
    }

    // Sync full catalog categories into Designer Publish, Design Packs, and Test-Print pickers
    ['desCategory', 'desPackCatFilter', 'opQcCatFilter'].forEach(function (cid) {
      var cEl = document.getElementById(cid);
      if (!cEl || !Array.isArray(state.categories) || !state.categories.length) return;
      var prev = cEl.value;
      var isFilter = cid !== 'desCategory';
      var sortedCats = state.categories.slice().sort();
      var html = isFilter ? '<option value="all">All ' + sortedCats.length + ' Categories</option>' : '';
      html += sortedCats.map(function (c) {
        var cnt = state.categoryCounts[c] || 0;
        var lbl = (isFilter && cnt) ? (c + ' (' + cnt + ')') : c;
        return '<option value="' + escapeHtml(c) + '">' + escapeHtml(lbl) + '</option>';
      }).join('');
      cEl.innerHTML = html;
      if (prev && Array.prototype.some.call(cEl.options, function (o) { return o.value === prev; })) {
        cEl.value = prev;
      }
      cEl.dataset.synced = '1';
    });

    var wrap = document.getElementById('marketCategoryChips');
    wrap.innerHTML = '';
    var chips = [];
    // Single scrollable horizontal rail: pin flagship categories (including Landscaping & Irrigation) + top categories
    var pinnedMain = ['Landscaping & Irrigation', 'Doomsday & Off-Grid', 'Homelab & Network Racks'];
    var railCats = [];
    pinnedMain.forEach(function (pc) {
      if (state.categories.indexOf(pc) !== -1 && railCats.indexOf(pc) === -1) {
        railCats.push(pc);
      }
    });
    state.categories.forEach(function (c) {
      if (railCats.length < 16 && railCats.indexOf(c) === -1) {
        railCats.push(c);
      }
    });
    if (state.categoryFilter !== 'all' && railCats.indexOf(state.categoryFilter) === -1) {
      railCats.unshift(state.categoryFilter);
    }
    railCats.forEach(function (cat) {
      var cnt = state.categoryCounts[cat] || 0;
      chips.push({ label: cat + (cnt ? ' (' + cnt + ')' : ''), cat: cat });
    });

    // Update Amazon-style "All Categories" sleek dropdown button & menu
    var ddBtn = document.getElementById('btnAllCatDropdown');
    var ddLbl = document.getElementById('allCatDropdownLbl');
    if (ddBtn) ddBtn.classList.toggle('active', state.categoryFilter === 'all');
    if (ddLbl) ddLbl.textContent = 'All Categories';
    renderAllCategoriesDropdownList();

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
        closeAllCategoriesDropdown();
        syncSearchChrome();
        loadCatalog();
      });
      wrap.appendChild(btn);
    });
    syncSearchChrome();
  }

  function closeAllCategoriesDropdown() {
    var wrap = document.getElementById('allCatDropdownWrap');
    var menu = document.getElementById('allCatDropdownMenu');
    var btn = document.getElementById('btnAllCatDropdown');
    if (wrap) wrap.classList.remove('open');
    if (menu) menu.style.display = 'none';
    if (btn) btn.setAttribute('aria-expanded', 'false');
  }

  function renderAllCategoriesDropdownList() {
    var listEl = document.getElementById('allCatDropdownList');
    var totalEl = document.getElementById('allCatTotalBadge');
    var qInp = document.getElementById('allCatQuickSearch');
    if (!listEl) return;
    var q = (qInp && qInp.value || '').trim().toLowerCase();
    var allCats = (state.categories || []).slice();
    var filtered = q ? allCats.filter(function (c) { return c.toLowerCase().indexOf(q) !== -1; }) : allCats;
    if (totalEl) totalEl.textContent = allCats.length + ' departments';

    var totalDesigns = Number(state.catalogTotalCount || 0);
    var html = '';
    if (!q || 'all categories'.indexOf(q) !== -1) {
      html += '<button type="button" class="all-cat-dd-item is-all-row' + (state.categoryFilter === 'all' ? ' active' : '') + '" data-dd-cat="all" role="menuitem">' +
        '<span>All Categories</span>' +
        '<span class="dd-cnt num">' + (totalDesigns ? totalDesigns.toLocaleString() : '') + '</span>' +
      '</button>';
    }
    if (!filtered.length && q) {
      html += '<div style="grid-column:1/-1;padding:12px;font-size:0.78rem;color:#94a3b8;text-align:center">No categories matching "' + escapeHtml(q) + '"</div>';
    } else {
      html += filtered.map(function (cat) {
        var cnt = state.categoryCounts[cat] || 0;
        var isAct = state.categoryFilter === cat;
        return '<button type="button" class="all-cat-dd-item' + (isAct ? ' active' : '') + '" data-dd-cat="' + escapeHtml(cat) + '" role="menuitem">' +
          '<span style="overflow:hidden;text-overflow:ellipsis;white-space:nowrap">' + escapeHtml(cat) + '</span>' +
          '<span class="dd-cnt num">' + (cnt ? cnt.toLocaleString() : '') + '</span>' +
        '</button>';
      }).join('');
    }
    listEl.innerHTML = html;
    listEl.querySelectorAll('[data-dd-cat]').forEach(function (itemBtn) {
      itemBtn.addEventListener('click', function () {
        var nextCat = itemBtn.dataset.ddCat || 'all';
        state.categoryFilter = nextCat;
        var sel = document.getElementById('marketCategorySelect');
        if (sel) sel.value = nextCat;
        state.page = 1;
        closeAllCategoriesDropdown();
        syncSearchChrome();
        loadCatalog();
      });
    });
  }

  (function wireAllCategoriesDropdown() {
    var wrap = document.getElementById('allCatDropdownWrap');
    var btn = document.getElementById('btnAllCatDropdown');
    var menu = document.getElementById('allCatDropdownMenu');
    var qInp = document.getElementById('allCatQuickSearch');
    if (!wrap || !btn || !menu) return;
    btn.addEventListener('click', function (e) {
      e.stopPropagation();
      var isOpen = wrap.classList.contains('open');
      if (isOpen) {
        closeAllCategoriesDropdown();
      } else {
        wrap.classList.add('open');
        menu.style.display = 'flex';
        btn.setAttribute('aria-expanded', 'true');
        if (qInp) qInp.value = '';
        renderAllCategoriesDropdownList();
        if (qInp) setTimeout(function () { qInp.focus(); }, 20);
      }
    });
    if (qInp) {
      qInp.addEventListener('input', renderAllCategoriesDropdownList);
      qInp.addEventListener('click', function (e) { e.stopPropagation(); });
    }
    menu.addEventListener('click', function (e) { e.stopPropagation(); });
    document.addEventListener('click', function (e) {
      if (!wrap.contains(e.target)) closeAllCategoriesDropdown();
    });
    document.addEventListener('keydown', function (e) {
      if (e.key === 'Escape') closeAllCategoriesDropdown();
    });
  })();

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

  function hasMoreChunksOnCurrentPage() {
    if (state.loadedChunks >= CHUNKS_PER_PAGE) return false;
    var pageStartIdx = (state.page - 1) * PAGE_SIZE;
    return (pageStartIdx + state.items.length) < state.filteredTotalCount;
  }

  function updateMarketResultCount() {
    var resCountEl = document.getElementById('marketResultCount');
    if (!resCountEl) return;
    if (!state.filteredTotalCount) {
      resCountEl.textContent = '0 matching (' + state.catalogTotalCount.toLocaleString() + ' total)';
      return;
    }
    var startNum = (state.page - 1) * PAGE_SIZE + 1;
    var endNum = Math.min(state.filteredTotalCount, startNum + state.items.length - 1);
    resCountEl.textContent =
      'Showing ' + startNum.toLocaleString() + '-' + endNum.toLocaleString() +
      ' of ' + state.filteredTotalCount.toLocaleString() +
      ' (Page ' + state.page + ' of ' + state.totalPages + ')';
  }

  var marketScrollObserver = null;
  function ensureMarketScrollObserver() {
    if (marketScrollObserver || typeof IntersectionObserver === 'undefined') return;
    var sentinel = document.getElementById('marketScrollStatus');
    if (!sentinel) return;
    marketScrollObserver = new IntersectionObserver(function (entries) {
      for (var i = 0; i < entries.length; i++) {
        if (entries[i].isIntersecting) {
          if (state.activeTab === 'marketplace' && !state.chunkLoading && hasMoreChunksOnCurrentPage()) {
            loadNextCatalogChunk();
          }
        }
      }
    }, { rootMargin: '650px 0px' });
    marketScrollObserver.observe(sentinel);
  }

  function renderScrollStatusAndPagination() {
    var statusEl = document.getElementById('marketScrollStatus');
    var bar = document.getElementById('marketPagination');
    var moreChunks = hasMoreChunksOnCurrentPage();

    if (statusEl) {
      if (moreChunks) {
        var pageCap = Math.min(PAGE_SIZE, Math.max(0, state.filteredTotalCount - (state.page - 1) * PAGE_SIZE));
        statusEl.style.display = 'flex';
        if (state.chunkLoading) {
          statusEl.innerHTML =
            '<span class="cat-spinner" aria-hidden="true"></span>' +
            '<span>Loading next ' + CHUNK_SIZE + ' designs (' + state.items.length + ' / ' + pageCap + ' on Page ' + state.page + ')...</span>';
        } else {
          statusEl.innerHTML =
            '<span>Loaded <strong class="num">' + state.items.length + ' / ' + pageCap + '</strong> on Page ' + state.page + ' &middot; Scroll for more</span>' +
            '<button type="button" class="scroll-more-btn" id="btnLoadMoreChunk">Load next ' + CHUNK_SIZE + '</button>';
          var btnMore = document.getElementById('btnLoadMoreChunk');
          if (btnMore) btnMore.addEventListener('click', loadNextCatalogChunk);
        }
        ensureMarketScrollObserver();
      } else {
        statusEl.style.display = 'none';
        statusEl.innerHTML = '';
      }
    }

    if (!bar) return;
    bar.innerHTML = '';
    // Keep page toggle hidden until the 5x48 chunks (or all remaining items) finish loading on this page
    if (moreChunks || state.totalPages <= 1) return;

    function goPage(p) {
      state.page = Math.max(1, Math.min(state.totalPages, p));
      loadCatalog();
      window.scrollTo({ top: 0, behavior: 'smooth' });
    }

    var summary = document.createElement('span');
    summary.className = 'page-summary-pill num';
    summary.textContent = 'Page ' + state.page + ' of ' + state.totalPages;
    bar.appendChild(summary);

    var prev = document.createElement('button');
    prev.type = 'button';
    prev.className = 'page-btn';
    prev.textContent = '\u2190 Prev';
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
    next.textContent = 'Next \u2192';
    next.disabled = state.page >= state.totalPages;
    next.addEventListener('click', function () { goPage(state.page + 1); });
    bar.appendChild(next);
  }

  function renderPagination() {
    renderScrollStatusAndPagination();
  }

  function verificationBadgeHtml(v, withLabel) {
    var ver = v || { tier: 'CAD_CHECKED' };
    var tone = 'silver';
    var shortLbl = 'Silver Verified';
    var chkStroke = '#0b0f18';
    var tip = 'Silver Check - CAD-Verified geometry. Click to view verification levels.';
    var inner = '<path d="M8.5 12.4l2.3 2.3 4.8-5.1" stroke="' + chkStroke + '" stroke-width="2.2" stroke-linecap="round" stroke-linejoin="round"/>';
    if (ver.tier === 'QUARANTINED') {
      tone = 'danger';
      shortLbl = 'Paused (v2)';
      tip = 'Paused for v2 CAD revision. Click to view verification levels.';
      inner = '<path d="M12 7.5v5.5M12 16.2h.01" stroke="#ffffff" stroke-width="2.2" stroke-linecap="round"/>';
    } else if (ver.tier === 'VERIFIED') {
      tone = 'gold';
      shortLbl = 'Gold Verified';
      tip = 'Gold Check - Delivery-Proven (bench-tested + 3+ verified deliveries). Click to learn more.';
      inner = '<path d="M8.5 12.4l2.3 2.3 4.8-5.1" stroke="#1c1002" stroke-width="2.2" stroke-linecap="round" stroke-linejoin="round"/>';
    } else if (ver.tier === 'PRINT_TESTED') {
      tone = 'green';
      shortLbl = 'Green Verified';
      tip = 'Green Check - Print-Tested with photo proof by a bonded maker. Click to learn more.';
      inner = '<path d="M8.5 12.4l2.3 2.3 4.8-5.1" stroke="#04130d" stroke-width="2.2" stroke-linecap="round" stroke-linejoin="round"/>';
    }
    var svg = '<svg viewBox="0 0 24 24" fill="none" aria-hidden="true">' +
      '<path d="M12 2l2.39 1.67 2.9-.12 1.02 2.72 2.42 1.62-.57 2.85L22 12l-1.84 2.26.57 2.85-2.42 1.62-1.02 2.72-2.9-.12L12 22l-2.39-1.67-2.9.12-1.02-2.72-2.42-1.62.57-2.85L2 12l1.84-2.26-.57-2.85 2.42-1.62 1.02-2.72 2.9.12L12 2z" fill="currentColor"/>' +
      inner +
    '</svg>';
    return '<button type="button" class="ver-rosette ' + tone + (withLabel ? ' with-label' : '') + '" data-open-verify="1" title="' + escapeHtml(tip) + '" aria-label="' + escapeHtml(tip) + '">' +
      svg + (withLabel ? ('<span>' + escapeHtml(shortLbl) + '</span>') : '') +
    '</button>';
  }

  function buildProductCardElement(item, idx) {
    var isKit = item.item_type === 'kit';
    var q = item.quote;
    var key = itemKey(item);
    var preThumb = item.thumb_url || THUMB_CACHE[key] || '';
    if (item.thumb_url) THUMB_CACHE[key] = item.thumb_url;

    var card = document.createElement('article');
    card.className = 'product-card' + (isKit ? ' is-kit' : '');

    var topLeftBadge = isKit
      ? '<span class="badge orange">' + item.total_pieces + '-PC KIT &middot; 10% OFF</span>'
      : '';
    var verCheckInline = verificationBadgeHtml(item.verification, false);

    var descLine = item.tagline || item.description
      ? escapeHtml(item.tagline || item.description)
      : ('Watertight STL mesh &middot; ' + item.size_x_mm + ' &times; ' + item.size_y_mm + ' &times; ' + item.size_z_mm + ' mm (' + item.volume_cm3 + ' cm&sup3;)');

    var matSpec = '<span class="spec-pill">' + escapeHtml(item.recommended_material || state.material) + '</span>';
    var isQuarantined = item.verification && item.verification.quarantined;
    var partThumbs = (isKit && Array.isArray(item.part_thumbs)) ? item.part_thumbs : [];
    var hasHero = Boolean(item.hero_url);
    var hasCollage = !hasHero && isKit && partThumbs.length >= 2;
    var isPngThumb = hasCollage || Boolean(!hasHero && preThumb && preThumb.indexOf('/api/thumbs/') === 0);

    var mediaHtml = '';
    if (hasHero) {
      mediaHtml =
        '<img class="kit-hero-img" loading="lazy" alt="' + escapeHtml(item.name) + ' assembled in use" src="' + escapeHtml(item.hero_url) + '" />' +
        '<span class="kit-hero-tag">In-Use Preview</span>';
    } else if (hasCollage) {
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

    var pStlUsd = Number(item.personal_download_usd || 0);
    var cStlUsd = Number(item.commercial_license_usd || 0);
    var hasDigitalStl = (pStlUsd > 0) || (cStlUsd > 0);
    var minStlUsd = pStlUsd > 0 ? pStlUsd : cStlUsd;
    var stlChipHtml = hasDigitalStl
      ? '<button class="btn-stl-chip" data-addstl="' + escapeHtml(key) + '" type="button" title="Add Lifetime .STL ($' + minStlUsd.toFixed(2) + ') to Cart"><span class="stl-chip-top"><svg viewBox="0 0 20 20" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round"><path d="M2.5 3.5h2.2l1.6 8.2a1.2 1.2 0 0 0 1.2 1h7.6a1.2 1.2 0 0 0 1.2-.95l1.2-5.75H5.2"/><circle cx="8" cy="16.2" r="1.15" fill="currentColor" stroke="none"/><circle cx="14.5" cy="16.2" r="1.15" fill="currentColor" stroke="none"/></svg><span>+ STL</span></span><span class="stl-chip-price num">$' + minStlUsd.toFixed(2) + '</span></button>'
      : '';

    card.innerHTML =
      '<div class="thumb-stage' + (hasHero ? ' has-hero' : '') + (isPngThumb ? ' has-png' : '') + (hasCollage ? ' has-collage' : '') + '">' +
        mediaHtml +
        (topLeftBadge ? '<div class="thumb-badges">' + topLeftBadge + '</div>' : '') +
        (hasHero ? '' : '<div class="thumb-hover-pill">View Part &amp; 3D Preview &rarr;</div>') +
      '</div>' +
      '<div class="product-body">' +
        '<div class="product-meta-row">' +
          '<div class="product-cat">' + escapeHtml(item.category) + '</div>' +
          verCheckInline +
        '</div>' +
        '<div class="product-title">' + escapeHtml(item.name) + '</div>' +
        '<div class="product-tagline">' + descLine + '</div>' +
        kitIncludesHtml +
        '<div class="product-specs num">' +
          matSpec +
          '<span class="spec-pill">' + q.filament_grams + 'g</span>' +
          (isKit ? '<span class="spec-pill">' + item.part_count + ' STLs</span>' : '') +
        '</div>' +
        '<div class="product-footer">' +
          stlChipHtml +
          '<div class="product-build-group">' +
            '<div class="product-price num">$' + Number(q.item_price_usd != null ? q.item_price_usd : q.subtotal_usd).toFixed(2) + '</div>' +
            '<button class="btn btn-cta product-build-btn" style="' + (isQuarantined ? 'opacity:0.4' : '') + '" ' + (isQuarantined ? 'disabled ' : '') + 'data-addcart="' + escapeHtml(key) + '" type="button">' + (isQuarantined ? 'Paused' : '+ Build') + '</button>' +
          '</div>' +
        '</div>' +
      '</div>';

    function openInStudio() {
      state.selectedKey = key;
      state.selectedItemObj = item;
      state.activePartIndex = -1;
      switchTab('studio');
    }
    var addStlBtn = card.querySelector('[data-addstl]');
    if (addStlBtn) {
      addStlBtn.addEventListener('click', function (e) {
        e.preventDefault();
        e.stopPropagation();
        addStlToCart(item, pStlUsd > 0 ? 'personal' : 'commercial');
        var origHtml = addStlBtn.innerHTML;
        addStlBtn.textContent = 'Added \u2713';
        setTimeout(function () { if (addStlBtn.isConnected) addStlBtn.innerHTML = origHtml; }, 1200);
      });
    }
    var sealBtn = card.querySelector('[data-open-verify]');
    if (sealBtn) {
      sealBtn.addEventListener('click', function (e) {
        e.preventDefault();
        e.stopPropagation();
        switchTab('verification');
      });
    }
    card.querySelector('.thumb-stage').addEventListener('click', openInStudio);
    card.querySelector('.product-title').addEventListener('click', openInStudio);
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
      addBtn.textContent = 'Added \u2713';
      setTimeout(function () { if (addBtn.isConnected) addBtn.textContent = '+ Build'; }, 1200);
    });

    if (!preThumb && !hasCollage) {
      queueWebGLThumbnail(item, idx, card.querySelector('.thumb-stage img'));
    }
    return card;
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
    updateMarketResultCount();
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

    var frag = document.createDocumentFragment();
    state.items.forEach(function (item, idx) {
      frag.appendChild(buildProductCardElement(item, idx));
    });
    grid.appendChild(frag);
    renderPagination();
  }

  function appendMarketplaceCards(newItems, startIdx) {
    var grid = document.getElementById('marketGrid');
    if (!grid || !newItems.length) return;
    var frag = document.createDocumentFragment();
    newItems.forEach(function (item, offset) {
      frag.appendChild(buildProductCardElement(item, startIdx + offset));
    });
    grid.appendChild(frag);
    updateMarketResultCount();
    renderPagination();
  }

  // ---------------------------------------------------------------------------
  // Unified Shopping Cart (Physical Builds + Lifetime .STL Digital Downloads)
  // ---------------------------------------------------------------------------

  function addToCart(entry) {
    entry.cart_kind = 'build';
    var sig = ['build', entry.item_type, entry.model_id, entry.material, entry.color, entry.color_mode || 'single', entry.accent_color || '', entry.layer_height, entry.infill_pct, entry.supports].join('|');
    var existing = state.cart.find(function (c) { return c._sig === sig; });
    if (existing) {
      existing.quantity += entry.quantity;
    } else {
      entry._sig = sig;
      state.cart.push(entry);
    }
    saveCart();
    renderCartDrawer();
    toast('Added ' + entry.quantity + 'x ' + entry.name + ' (Build) to Cart.', 'ok');
  }

  function addStlToCart(item, preferredTier) {
    if (!item) return false;
    var pUsd = Number(item.personal_download_usd || 0);
    var cUsd = Number(item.commercial_license_usd || 0);
    if (pUsd <= 0 && cUsd <= 0) {
      toast('Digital .STL download is not enabled for this design yet.', 'err');
      return false;
    }
    var tier = preferredTier || (pUsd > 0 ? 'personal' : 'commercial');
    if (tier === 'personal' && pUsd <= 0) tier = 'commercial';
    if (tier === 'commercial' && cUsd <= 0) tier = 'personal';
    var price = tier === 'commercial' ? cUsd : pUsd;
    var dkey = itemKey(item);
    var thumb = item.thumb_url || (item.preview_thumbs && item.preview_thumbs[0]) || THUMB_CACHE[dkey] || '';

    var existing = state.cart.find(function (c) {
      return c.cart_kind === 'stl' && c.design_key === dkey;
    });
    if (existing) {
      if (existing.license_tier === tier) {
        toast(item.name + ' (' + (tier === 'commercial' ? 'Commercial' : 'Personal') + ' .STL) is already in your Cart.', 'ok');
        renderCartDrawer();
        return true;
      }
      existing.license_tier = tier;
      existing.unit_price_usd = round2(price);
      existing.personal_download_usd = round2(pUsd);
      existing.commercial_license_usd = round2(cUsd);
      saveCart();
      renderCartDrawer();
      toast('Updated ' + item.name + ' .STL in Cart to ' + (tier === 'commercial' ? 'Commercial' : 'Personal') + ' ($' + price.toFixed(2) + ').', 'ok');
      return true;
    }

    state.cart.push({
      cart_kind: 'stl',
      _sig: 'stl|' + dkey,
      design_key: dkey,
      item_type: item.item_type || 'single',
      kit_id: item.item_type === 'kit' ? (item.kit_id || '') : '',
      model_id: item.model_id || item.pack_id || '',
      name: item.name || dkey,
      designer_handle: item.designer_handle || 'RiverArk Official',
      license_tier: tier,
      personal_download_usd: round2(pUsd),
      commercial_license_usd: round2(cUsd),
      unit_price_usd: round2(price),
      part_count: item.item_type === 'kit' ? (item.part_count || 1) : (item.design_count || 1),
      quantity: 1,
      thumb_url: thumb,
    });
    saveCart();
    renderCartDrawer();
    toast('Added ' + (tier === 'commercial' ? 'Commercial' : 'Personal') + ' .STL (' + item.name + ') to Cart!', 'ok');
    return true;
  }

  function renderCartBadge() {
    var count = state.cart.reduce(function (acc, c) { return acc + (c.cart_kind === 'stl' ? 1 : (c.quantity || 1)); }, 0);
    document.getElementById('cartBadgeCount').textContent = String(count);
  }

  async function renderCartDrawer() {
    var list = document.getElementById('cartItemsList');
    var cfg = document.getElementById('cartConfigSection');
    var sumBox = document.getElementById('cartSummaryBox');
    var btn = document.getElementById('btnCartCheckout');
    var btnStl = document.getElementById('btnCartStlCheckout');
    var savBanner = document.getElementById('cartSavingsBanner');
    var freeWrap = document.getElementById('cartFreeShipWrap');
    var digNotice = document.getElementById('cartDigitalNotice');

    if (!state.cart.length) {
      list.innerHTML = '<div style="color:var(--text-3);font-size:0.86rem;text-align:center;padding:30px 10px">Your Shopping Cart is empty.<br/>Add 3D printed builds for combined box shipping, or add lifetime .STL files for instant download.</div>';
      cfg.style.display = 'none';
      savBanner.style.display = 'none';
      freeWrap.style.display = 'none';
      if (digNotice) digNotice.style.display = 'none';
      sumBox.innerHTML = '<div class="p-row total"><span>Total</span><span class="num">$0.00 USD</span></div>';
      btn.disabled = true;
      btn.style.opacity = '0.5';
      btn.textContent = 'Checkout Cart';
      if (btnStl) btnStl.style.display = 'none';
      return;
    }

    var buildEntries = [];
    var stlEntries = [];
    state.cart.forEach(function (c, idx) {
      if (c.cart_kind === 'stl') stlEntries.push({ item: c, idx: idx });
      else buildEntries.push({ item: c, idx: idx });
    });

    var hasBuilds = buildEntries.length > 0;
    var hasStls = stlEntries.length > 0;
    var stlSubtotalUsd = round2(stlEntries.reduce(function (acc, e) {
      return acc + Number(e.item.unit_price_usd || 0);
    }, 0));

    cfg.style.display = hasBuilds ? 'flex' : 'none';
    btn.disabled = false;
    btn.style.opacity = '1';
    list.innerHTML = '';

    if (digNotice) {
      if (hasStls && !hasBuilds) {
        digNotice.style.display = 'block';
        digNotice.innerHTML = '<strong>Instant Digital Delivery:</strong> $0 shipping &middot; Pay with Bitcoin, Cash App, Card / Apple Pay, or ADO Token to unlock lifetime .ZIP downloads.';
      } else {
        digNotice.style.display = 'none';
      }
    }

    function appendSectionHeader(label, rightTxt, isStl) {
      var hdr = document.createElement('div');
      hdr.className = 'cart-section-hdr' + (isStl ? ' is-stl' : '');
      hdr.innerHTML = '<span>' + label + '</span><span class="num">' + rightTxt + '</span>';
      list.appendChild(hdr);
    }

    if (hasBuilds) {
      if (hasStls) appendSectionHeader('Physical 3D Builds (Shipped)', buildEntries.length + (buildEntries.length === 1 ? ' item' : ' items'), false);
      buildEntries.forEach(function (entry) {
        var c = entry.item;
        var idx = entry.idx;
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
              escapeHtml(c.material) + ' &middot; ' + escapeHtml(c.color_name || c.color) +
              (c.color_mode && c.color_mode !== 'single' && c.accent_color_name ? (' + ' + escapeHtml(c.accent_color_name) + ' (Two-Tone)') : '') +
              ' &middot; ' + escapeHtml(c.layer_height) + 'mm &middot; ' + c.infill_pct + '% infill' +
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
    }

    if (hasStls) {
      if (hasBuilds) appendSectionHeader('Lifetime .STL Downloads (Instant .ZIP)', stlEntries.length + (stlEntries.length === 1 ? ' file' : ' files'), true);
      stlEntries.forEach(function (entry) {
        var c = entry.item;
        var idx = entry.idx;
        var pUsd = Number(c.personal_download_usd || 0);
        var cUsd = Number(c.commercial_license_usd || 0);
        var tier = c.license_tier === 'commercial' ? 'commercial' : 'personal';
        var lineUsd = round2(Number(c.unit_price_usd || (tier === 'commercial' ? cUsd : pUsd)));
        var thumbSrc = c.thumb_url || THUMB_CACHE[c.design_key] || '';
        var isPng = Boolean(thumbSrc && thumbSrc.indexOf('/api/thumbs/') === 0);
        var thumbHtml = thumbSrc
          ? '<img class="cart-thumb' + (isPng ? ' png-thumb' : '') + '" src="' + escapeHtml(thumbSrc) + '" alt="' + escapeHtml(c.name) + '" />'
          : '<img class="cart-thumb" src="/assets/adosia-icon.png" alt="Adosia" style="padding:10px;opacity:0.65" />';

        var tierToggleHtml = '';
        if (pUsd > 0 && cUsd > 0) {
          tierToggleHtml =
            '<div class="cart-stl-tier-toggle">' +
              '<button type="button" class="' + (tier === 'personal' ? 'active' : '') + '" data-stl-tier="' + idx + '" data-tier="personal">Personal $' + pUsd.toFixed(2) + '</button>' +
              '<button type="button" class="' + (tier === 'commercial' ? 'active' : '') + '" data-stl-tier="' + idx + '" data-tier="commercial">Commercial $' + cUsd.toFixed(2) + '</button>' +
            '</div>';
        } else {
          tierToggleHtml = '<span class="badge blue" style="font-size:0.65rem">' + (tier === 'commercial' ? 'Commercial Lifetime' : 'Personal Lifetime') + '</span>';
        }

        var row = document.createElement('div');
        row.className = 'cart-item is-stl-item';
        row.innerHTML =
          thumbHtml +
          '<div style="flex:1;min-width:0">' +
            '<div style="font-weight:680;font-size:0.86rem">' + escapeHtml(c.name) + ' ' +
              '<span class="cart-stl-badge">.STL</span>' +
            '</div>' +
            '<div style="font-size:0.72rem;color:#7dd3fc;margin-top:2px">Instant .ZIP download + lifetime certificate &middot; $0 shipping</div>' +
            '<div style="margin-top:8px;display:flex;align-items:center;gap:8px;flex-wrap:wrap">' +
              tierToggleHtml +
              '<button type="button" class="btn btn-secondary btn-sm" style="padding:3px 8px;font-size:0.71rem" data-rm="' + idx + '">Remove</button>' +
            '</div>' +
          '</div>' +
          '<div class="num" style="font-weight:780;font-size:0.92rem;color:#7dd3fc;white-space:nowrap">$' + lineUsd.toFixed(2) + '</div>';
        list.appendChild(row);
      });
    }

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
    list.querySelectorAll('[data-stl-tier]').forEach(function (b) {
      b.addEventListener('click', function () {
        var i = parseInt(b.dataset.stlTier, 10);
        var nextTier = b.dataset.tier === 'commercial' ? 'commercial' : 'personal';
        var item = state.cart[i];
        if (!item || item.cart_kind !== 'stl') return;
        item.license_tier = nextTier;
        item.unit_price_usd = round2(nextTier === 'commercial' ? Number(item.commercial_license_usd || 0) : Number(item.personal_download_usd || 0));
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

    if (!hasBuilds) {
      savBanner.style.display = 'none';
      freeWrap.style.display = 'none';
      if (btnStl) btnStl.style.display = 'none';
      sumBox.innerHTML =
        '<div class="p-row"><span>Lifetime .STL Downloads (' + stlEntries.length + (stlEntries.length === 1 ? ' item' : ' items') + ')</span><span class="num">$' + stlSubtotalUsd.toFixed(2) + '</span></div>' +
        '<div class="p-row"><span>Digital Delivery</span><span class="num" style="color:#34d399">Instant ($0.00)</span></div>' +
        '<div class="p-row total"><span>Total</span><span class="num">$' + stlSubtotalUsd.toFixed(2) + ' USD</span></div>' +
        '<div class="p-row" style="font-size:0.73rem;color:var(--text-3)"><span>Pay with Bitcoin, Cash App, Card / Apple Pay, or ADO Token</span><span>Instant .ZIP</span></div>';
      btn.textContent = 'Checkout .STL Downloads - $' + stlSubtotalUsd.toFixed(2) + ' USD';
      return;
    }

    var shipMethod = document.getElementById('cartShipSelect').value || 'usps_ground';
    var regSel = document.getElementById('cartRegionSelect');
    var buyerRegion = (regSel && regSel.value) || state.buyerRegion || 'US';
    var cartPrSel = document.getElementById('cartPrinterSelect');
    var preferredMid = (cartPrSel && cartPrSel.value && cartPrSel.value !== 'auto') ? cartPrSel.value : '';
    try {
      var q = await api('/api/cart/quote', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({
          cart_items: buildEntries.map(function (e) { return e.item; }),
          shipping_method: shipMethod,
          buyer_region: buyerRegion,
          preferred_machine_id: preferredMid,
        }),
      });
      var cs = q.combined_shipping;
      var dr = q.dual_rail;
      var opCur = (q.operator_currency || 'USD').toUpperCase();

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
        if (cs.free_shipping_enabled && cs.free_ground_threshold_usd > 0) {
          freeWrap.style.display = 'block';
          var pct = Math.min(100, Math.round((q.print_subtotal_usd / cs.free_ground_threshold_usd) * 100));
          document.getElementById('cartFreeShipFill').style.width = pct + '%';
          document.getElementById('cartFreeShipText').innerHTML = cs.free_ground_unlocked
            ? '<strong>Free standard shipping unlocked by maker!</strong> (' + cs.free_ground_threshold_usd + ' ' + escapeHtml(opCur) + '+ threshold reached)'
            : 'Add <strong>' + cs.free_ground_remaining_usd.toFixed(2) + ' ' + escapeHtml(opCur) + '</strong> more for <strong>Free Standard Shipping</strong> from this maker';
        } else {
          freeWrap.style.display = 'none';
        }
        document.getElementById('cartWeightLbl').textContent = cs.parcel_grams + 'g packed';
        document.getElementById('cartBoxTierLabel').textContent = 'Auto-Selected Box: ' + cs.box_label;

        var sel = document.getElementById('cartShipSelect');
        cs.options.forEach(function (opt) {
          var oEl = sel.querySelector('option[value="' + opt.id + '"]');
          if (oEl) {
            oEl.textContent = opt.label + ' (' + opt.eta + ') - ' + (opt.price_usd === 0 ? 'Free' : '$' + opt.price_usd.toFixed(2));
          }
        });
      }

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

      var stlRowHtml = hasStls
        ? '<div class="p-row" style="color:#7dd3fc"><span>Lifetime .STL Downloads (' + stlEntries.length + ')</span><span class="num">$' + stlSubtotalUsd.toFixed(2) + '</span></div>'
        : '';
      var grandTotal = round2(q.total_usd + (hasStls ? stlSubtotalUsd : 0));

      sumBox.innerHTML =
        '<div class="p-row"><span>Physical Builds (' + q.total_grams + 'g)</span><span class="num">$' + q.print_subtotal_usd.toFixed(2) + '</span></div>' +
        '<div class="p-row"><span>Prep &amp; Packing' + (q.shipment_count > 1 ? ' (' + q.shipment_count + ' boxes)' : ' (1 box)') + '</span><span class="num">$' + q.handling_usd.toFixed(2) + '</span></div>' +
        '<div class="p-row"><span>Shipping (' + escapeHtml(buyerRegion) + ')</span><span class="num">' + (q.shipping_usd === 0 ? 'Free' : '$' + q.shipping_usd.toFixed(2)) + '</span></div>' +
        stlRowHtml +
        '<div class="p-row total"><span>' + (hasStls ? 'Combined Cart Total' : 'Order Total') + '</span><span class="num">$' + grandTotal.toFixed(2) + ' USD</span></div>' +
        '<div class="p-row" style="font-size:0.74rem;color:var(--text-3)"><span>Build Card / Apple Pay: $' + dr.card_total_usd.toFixed(2) + '</span><span style="color:#34d399;font-weight:700">Bitcoin / Cash App: $' + dr.riverark_total_usd.toFixed(2) + ' (Save $' + dr.riverark_savings_usd.toFixed(2) + ')</span></div>';

      btn.textContent = hasStls
        ? ('Commission Physical Builds - $' + q.total_usd.toFixed(2) + ' USD')
        : ('Commission Build - Card or Save $' + dr.riverark_savings_usd.toFixed(2) + ' with Bitcoin / Cash App');

      if (btnStl) {
        if (hasStls) {
          btnStl.style.display = 'inline-flex';
          btnStl.textContent = 'Checkout ' + stlEntries.length + ' .STL Download' + (stlEntries.length === 1 ? '' : 's') + ' Now - $' + stlSubtotalUsd.toFixed(2);
        } else {
          btnStl.style.display = 'none';
        }
      }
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
  var cartPrSelectEl = document.getElementById('cartPrinterSelect');
  if (cartPrSelectEl) cartPrSelectEl.addEventListener('change', renderCartDrawer);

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

  var btnCartStlCo = document.getElementById('btnCartStlCheckout');
  if (btnCartStlCo) {
    btnCartStlCo.addEventListener('click', function () {
      var stlItems = state.cart.filter(function (c) { return c.cart_kind === 'stl'; });
      if (!stlItems.length) return;
      document.getElementById('cartDrawerBackdrop').classList.remove('open');
      openLicenseCartCheckoutModal(stlItems);
    });
  }

  document.getElementById('btnCartCheckout').addEventListener('click', async function () {
    if (!state.cart.length) return;
    var buildItems = state.cart.filter(function (c) { return c.cart_kind !== 'stl'; });
    var stlItems = state.cart.filter(function (c) { return c.cart_kind === 'stl'; });

    // Pure .STL digital cart -> go straight into unified .STL checkout (zero shipping address required!)
    if (!buildItems.length && stlItems.length) {
      document.getElementById('cartDrawerBackdrop').classList.remove('open');
      openLicenseCartCheckoutModal(stlItems);
      return;
    }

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
          cart_items: buildItems.map(function (c) {
            return {
              item_type: c.item_type,
              kit_id: c.kit_id,
              model_id: c.model_id,
              material: c.material,
              color: c.color,
              color_mode: c.color_mode || 'single',
              accent_color: c.accent_color || '',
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
      // Keep any unpurchased .STL items safely in cart so nothing is lost on mixed carts
      state.cart = stlItems;
      saveCart();
      renderCartDrawer();
      if (stlItems.length) {
        toast('Physical build order created! Your ' + stlItems.length + ' .STL download(s) remain in your Cart.', 'ok');
      } else if (res.split_orders && res.split_orders.length > 1) {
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

  function applyViewerColors(revealBuildPlate) {
    if (viewer && typeof viewer.setColorScheme === 'function') {
      viewer.setColorScheme(state.color.hex, state.accentColor.hex, state.colorMode || 'single');
    } else if (viewer && typeof viewer.setColor === 'function') {
      viewer.setColor(state.color.hex);
    }
    if (revealBuildPlate && state.activeTab === 'studio' && state.stageViewMode === 'hero') {
      cancelHeroAutoFade();
      state.stageViewMode = '3d';
      var cur = currentItem();
      if (cur) applyPdpStageViewMode(cur);
      if (viewer && typeof viewer.setSpinning === 'function') viewer.setSpinning(true);
      var sb = document.getElementById('btnSpin');
      if (sb) sb.classList.add('active');
    }
  }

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
        applyViewerColors(true);
        renderSwatches();
      });
      row.appendChild(btn);
    });
    document.getElementById('colorLabel').textContent = state.color.name;
    renderAccentSwatches();
  }

  function renderAccentSwatches() {
    var row = document.getElementById('accentSwatchRow');
    var lbl = document.getElementById('accentColorLabel');
    if (!row) return;
    row.innerHTML = '';
    COLORS.forEach(function (c) {
      var btn = document.createElement('button');
      btn.type = 'button';
      btn.className = 'swatch' + (c.id === state.accentColor.id ? ' active' : '');
      btn.style.background = c.hex;
      btn.title = c.name;
      btn.addEventListener('click', function () {
        state.accentColor = c;
        if (lbl) lbl.textContent = c.name;
        applyViewerColors(true);
        renderAccentSwatches();
      });
      row.appendChild(btn);
    });
    if (lbl) lbl.textContent = state.accentColor.name;
  }

  function syncColorModeUI(item) {
    var wrap = document.getElementById('colorModeWrap');
    var accWrap = document.getElementById('accentColorWrap');
    var multiBtn = document.getElementById('btnColorModeMulti');
    var hintEl = document.getElementById('accentColorHint');
    if (!wrap) return;
    var mc = (item && item.multi_color) || {};
    if (!mc.available) {
      wrap.style.display = 'none';
      state.colorMode = 'single';
      applyViewerColors(false);
      return;
    }
    wrap.style.display = 'block';
    var modeCode = mc.mode || 'split_parts';
    var fee = Number(mc.surcharge_usd || 2);
    if (multiBtn) {
      multiBtn.textContent = (modeCode === 'ams_inlay' ? 'Multi-Color AMS' : 'Two-Tone') + ' (+$' + fee.toFixed(0) + ')';
      multiBtn.dataset.mcMode = modeCode;
    }
    var isMulti = state.colorMode !== 'single';
    document.querySelectorAll('#colorModeSeg .seg-btn').forEach(function (b) {
      var want = b.dataset.cmode === 'multi' ? isMulti : !isMulti;
      b.classList.toggle('active', want);
    });
    if (accWrap) accWrap.style.display = isMulti ? 'block' : 'none';
    if (hintEl) hintEl.textContent = mc.hint || 'Contrasting accent color for secondary parts, trim, or raised text.';
    applyViewerColors(false);
  }

  document.querySelectorAll('#colorModeSeg .seg-btn').forEach(function (btn) {
    btn.addEventListener('click', function () {
      var item = currentItem();
      var mc = (item && item.multi_color) || {};
      if (btn.dataset.cmode === 'multi' && mc.available) {
        state.colorMode = mc.mode || 'split_parts';
      } else {
        state.colorMode = 'single';
      }
      syncColorModeUI(item);
      applyViewerColors(true);
      loadCatalog();
    });
  });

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

  var qtyDebounceTimer = null;

  function setPdpPriceLoading(isLoading) {
    var big = document.getElementById('pdpPriceBig');
    var sub = document.getElementById('pdpPriceSub');
    var co = document.getElementById('checkoutBtn');
    [big, sub, co].forEach(function (el) {
      if (el) el.classList.toggle('pdp-price-updating', !!isLoading);
    });
  }

  function flashPdpPricePop() {
    var big = document.getElementById('pdpPriceBig');
    if (!big) return;
    big.classList.remove('pdp-price-pop');
    void big.offsetWidth;
    big.classList.add('pdp-price-pop');
  }

  function applyQuantityChange(prevQty, nextQty) {
    state.quantity = nextQty;
    var inp = document.getElementById('qtyInput');
    if (inp) inp.value = String(nextQty);

    // Instant optimistic preview on PDP while debounced server quote runs
    var item = currentItem();
    if (state.activeTab === 'studio' && item && item.quote && prevQty > 0) {
      var q = item.quote;
      var ratio = nextQty / prevQty;
      var curItemPrice = q.item_price_usd != null ? Number(q.item_price_usd) : Number(q.subtotal_usd || 0);
      var estPrice = round2(curItemPrice * ratio);
      var estGrams = round2(Number(q.filament_grams || 0) * ratio);
      var big = document.getElementById('pdpPriceBig');
      var sub = document.getElementById('pdpPriceSub');
      var co = document.getElementById('checkoutBtn');
      if (big) big.textContent = '$' + estPrice.toFixed(2);
      if (sub) sub.textContent = (q.material || state.material) + ' (' + estGrams + 'g)';
      if (co) co.textContent = 'Commission Build - $' + estPrice.toFixed(2) + ' USD';
      var qBuildEl = document.getElementById('btnQuickBuildPrice');
      if (qBuildEl) qBuildEl.textContent = '$' + estPrice.toFixed(2);
      flashPdpPricePop();
      setPdpPriceLoading(true);
    }

    if (qtyDebounceTimer) clearTimeout(qtyDebounceTimer);
    qtyDebounceTimer = setTimeout(function () {
      qtyDebounceTimer = null;
      loadCatalog();
    }, 160);
  }

  document.getElementById('qtyInput').addEventListener('change', function (e) {
    var prev = state.quantity;
    var next = Math.max(1, Math.min(20, parseInt(e.target.value, 10) || 1));
    applyQuantityChange(prev, next);
  });
  document.getElementById('btnQtyDec').addEventListener('click', function () {
    if (state.quantity > 1) {
      applyQuantityChange(state.quantity, state.quantity - 1);
    }
  });
  document.getElementById('btnQtyInc').addEventListener('click', function () {
    if (state.quantity < 20) {
      applyQuantityChange(state.quantity, state.quantity + 1);
    }
  });

  document.getElementById('btnAddStudioToCart').addEventListener('click', function () {
    var item = currentItem();
    if (!item) return;
    var isKit = item.item_type === 'kit';
    var q = item.quote;
    var perUnitPrint = round2((q.material_usd + q.machine_usd - (q.bundle_discount_usd || 0) + (q.multi_color_usd || 0)) / Math.max(1, state.quantity));
    addToCart({
      item_type: item.item_type,
      kit_id: isKit ? item.kit_id : '',
      model_id: item.model_id,
      name: item.name,
      material: state.material,
      color: state.color.id,
      color_name: state.color.name,
      color_mode: state.colorMode || 'single',
      accent_color: state.colorMode && state.colorMode !== 'single' ? state.accentColor.id : '',
      accent_color_name: state.colorMode && state.colorMode !== 'single' ? state.accentColor.name : '',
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
  var catalogAbortCtrl = null;
  var catalogRespCache = {};

  function invalidateCatalogCache() {
    catalogRespCache = {};
  }

  function renderCatalogSkeleton() {
    var grid = document.getElementById('marketGrid');
    if (!grid) return;
    var cards = [];
    for (var i = 0; i < 8; i++) {
      cards.push(
        '<div class="product-card skel-card" aria-hidden="true">' +
          '<div class="skel-thumb skel-shimmer"></div>' +
          '<div class="product-body">' +
            '<div class="skel-line skel-shimmer" style="width:45%;height:11px;margin-bottom:10px"></div>' +
            '<div class="skel-line skel-shimmer" style="width:86%;height:16px;margin-bottom:8px"></div>' +
            '<div class="skel-line skel-shimmer" style="width:65%;height:12px;margin-bottom:16px"></div>' +
            '<div style="display:flex;justify-content:space-between;align-items:center">' +
              '<div class="skel-line skel-shimmer" style="width:58px;height:20px"></div>' +
              '<div class="skel-line skel-shimmer" style="width:92px;height:30px;border-radius:9px"></div>' +
            '</div>' +
          '</div>' +
        '</div>'
      );
    }
    grid.innerHTML = cards.join('');
    var cntEl = document.getElementById('marketCount');
    if (cntEl) cntEl.innerHTML = '<span class="cat-spinner" aria-hidden="true"></span> Loading parts...';
  }

  function applyCatalogResponse(data, visualPage) {
    state.items = data.items || [];
    state.categories = data.categories || [];
    state.categoryCounts = data.category_counts || {};
    state.catalogTotalCount = data.catalog_total_count || state.items.length;
    state.catalogKitsCount = data.catalog_kits_count || 0;
    state.catalogSinglesCount = data.catalog_singles_count || 0;
    state.filteredTotalCount = data.total_count || state.items.length;
    state.page = visualPage || state.page || 1;
    state.totalPages = Math.max(1, Math.ceil(state.filteredTotalCount / PAGE_SIZE));
    state.loadedChunks = 1;
    state.chunkLoading = false;

    if (!state.stripItems.length || (!state.searchQuery && state.categoryFilter === 'all' && state.page === 1)) {
      state.stripItems = state.items.slice(0, 16);
    }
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
    populatePackDesignSelect();
    if (state.activeTab === 'studio') {
      renderSelectedItem();
    }
  }

  var studioQuoteSeq = 0;
  async function refreshSelectedItemQuote() {
    var cur = state.selectedItemObj;
    if (!cur) return false;
    var kind = cur.item_type === 'kit' ? 'kit' : 'single';
    var slug = kind === 'kit' ? cur.kit_id : cur.model_id;
    if (!slug) return false;
    var mySeq = ++studioQuoteSeq;
    setPdpPriceLoading(true);
    try {
      var qParams = new URLSearchParams({
        material: state.material,
        layer_height: state.layerHeight,
        infill_pct: String(state.infillPct),
        supports: state.supports ? '1' : '0',
        quantity: String(state.quantity),
        shipping_method: state.shippingMethod,
        color_mode: state.colorMode || 'single',
      }).toString();
      var res = await api('/api/item/' + kind + '/' + encodeURIComponent(slug) + '?' + qParams);
      if (mySeq !== studioQuoteSeq) return true;
      if (res && res.item) {
        state.selectedItemObj = res.item;
        state.selectedKey = itemKey(res.item);
        // Also update matching entry in state.items if present
        for (var i = 0; i < state.items.length; i++) {
          if (itemKey(state.items[i]) === state.selectedKey) {
            state.items[i] = res.item;
            break;
          }
        }
        renderSelectedItem(false);
        flashPdpPricePop();
      }
      setPdpPriceLoading(false);
      return true;
    } catch (err) {
      if (mySeq === studioQuoteSeq) setPdpPriceLoading(false);
      return false;
    }
  }

  function buildCatalogParams(apiPage) {
    return {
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
      page: String(apiPage),
      page_size: String(CHUNK_SIZE),
    };
  }

  async function loadNextCatalogChunk() {
    if (state.chunkLoading || !hasMoreChunksOnCurrentPage()) return;
    var expectedSig = state.catalogQuerySig;
    var nextChunkIdx = state.loadedChunks; // 1..4 -> 4 async loads after initial 48
    var apiPage = (state.page - 1) * CHUNKS_PER_PAGE + nextChunkIdx + 1;
    state.chunkLoading = true;
    renderScrollStatusAndPagination();
    try {
      var qs = new URLSearchParams(buildCatalogParams(apiPage)).toString();
      var cached = catalogRespCache[qs];
      var data;
      if (cached && (Date.now() - cached.ts) < 30000) {
        data = cached.data;
      } else {
        data = await api('/api/catalog?' + qs);
        catalogRespCache[qs] = { ts: Date.now(), data: data };
      }
      if (state.catalogQuerySig !== expectedSig) return;
      var incoming = (data && data.items) || [];
      var startIdx = state.items.length;
      state.loadedChunks = nextChunkIdx + 1;
      state.chunkLoading = false;
      if (incoming.length) {
        state.items = state.items.concat(incoming);
        appendMarketplaceCards(incoming, startIdx);
      } else {
        state.loadedChunks = CHUNKS_PER_PAGE;
        renderScrollStatusAndPagination();
      }
    } catch (err) {
      if (state.catalogQuerySig === expectedSig) {
        state.chunkLoading = false;
        renderScrollStatusAndPagination();
      }
    }
  }

  async function loadCatalog(opts) {
    var forceFresh = Boolean(opts && opts.force);
    // When viewing a product in Studio, re-quote THAT exact item immediately via /api/item/...
    // so changing filament, layer height, infill, supports, or quantity always updates the price
    // (even for deep-linked /p/kit/... items not in page 1 of state.items!).
    if (state.activeTab === 'studio' && state.selectedItemObj && !forceFresh) {
      var okStudio = await refreshSelectedItemQuote();
      if (okStudio) return;
    }
    var visualPage = Math.max(1, state.page || 1);
    var firstApiPage = (visualPage - 1) * CHUNKS_PER_PAGE + 1;
    var params = buildCatalogParams(firstApiPage);
    var qs = new URLSearchParams(params).toString();
    state.catalogQuerySig = qs + '|' + visualPage;
    state.chunkLoading = false;

    // Update category chip active highlight immediately so click feels responsive
    if (state.categories && state.categories.length) {
      renderCategoryChips();
    }

    // Serve instant 0ms cached response for recently visited categories/pages (30s TTL)
    var cached = !forceFresh ? catalogRespCache[qs] : null;
    if (cached && (Date.now() - cached.ts) < 30000) {
      applyCatalogResponse(cached.data, visualPage);
      setPdpPriceLoading(false);
      return;
    }

    if (catalogAbortCtrl) {
      try { catalogAbortCtrl.abort(); } catch (_) {}
    }
    catalogAbortCtrl = typeof AbortController !== 'undefined' ? new AbortController() : null;
    var myCtrl = catalogAbortCtrl;

    if (state.activeTab === 'marketplace') {
      renderCatalogSkeleton();
      var stEl = document.getElementById('marketScrollStatus');
      if (stEl) stEl.style.display = 'none';
      var pgEl = document.getElementById('marketPagination');
      if (pgEl) pgEl.innerHTML = '';
    } else if (state.activeTab === 'studio') {
      setPdpPriceLoading(true);
    }

    try {
      var data = await api('/api/catalog?' + qs, myCtrl ? { signal: myCtrl.signal } : undefined);
      if (myCtrl && myCtrl !== catalogAbortCtrl) return;
      catalogRespCache[qs] = { ts: Date.now(), data: data };
      var cacheKeys = Object.keys(catalogRespCache);
      if (cacheKeys.length > 36) {
        delete catalogRespCache[cacheKeys[0]];
      }
      applyCatalogResponse(data, visualPage);
      if (state.activeTab === 'studio') {
        setPdpPriceLoading(false);
        flashPdpPricePop();
      }
    } catch (err) {
      if (err && err.name === 'AbortError') return;
      setPdpPriceLoading(false);
      toast('Catalog load error: ' + err.message, 'err');
    }
  }

  var lastRendered3DKey = null;
  var heroAutoFadeTimer = null;
  var heroAutoFadeKey = null;

  function cancelHeroAutoFade() {
    if (heroAutoFadeTimer) {
      clearTimeout(heroAutoFadeTimer);
      heroAutoFadeTimer = null;
    }
  }

  function applyPdpStageViewMode(item) {
    var hasHero = Boolean(item && item.hero_url);
    var isHeroMode = hasHero && state.stageViewMode === 'hero';
    var swWrap = document.getElementById('pdpStageViewSwitch');
    var heroStage = document.getElementById('pdpHeroStage');
    var heroImg = document.getElementById('pdpHeroImg');
    var inspectPill = document.getElementById('stageInspectPill');
    var tools = document.getElementById('pdpStageTools');
    var hud = document.getElementById('pdpHudOverlay');
    var orbitHint = document.getElementById('pdpOrbitHint');
    var btnHero = document.getElementById('btnStageModeHero');
    var btn3d = document.getElementById('btnStageMode3d');

    if (swWrap) swWrap.style.display = hasHero ? 'inline-flex' : 'none';
    if (heroStage) {
      if (!hasHero) {
        heroStage.style.display = 'none';
        heroStage.classList.remove('is-faded');
      } else {
        heroStage.style.display = 'flex';
        heroStage.classList.toggle('is-faded', !isHeroMode);
      }
    }
    if (heroImg && hasHero && heroImg.getAttribute('src') !== item.hero_url) {
      heroImg.src = item.hero_url;
      heroImg.alt = (item.name || 'Kit') + ' assembled in use';
    }
    if (inspectPill) inspectPill.style.display = hasHero ? 'none' : '';
    if (tools) tools.style.display = isHeroMode ? 'none' : '';
    if (hud) hud.style.display = isHeroMode ? 'none' : '';
    if (orbitHint) orbitHint.style.display = isHeroMode ? 'none' : '';
    if (btnHero) {
      btnHero.classList.toggle('active', isHeroMode);
      btnHero.setAttribute('aria-selected', isHeroMode ? 'true' : 'false');
    }
    if (btn3d) {
      btn3d.classList.toggle('active', !isHeroMode);
      btn3d.setAttribute('aria-selected', !isHeroMode ? 'true' : 'false');
    }
  }

  function scheduleHeroFadeToBuildPlate(item) {
    cancelHeroAutoFade();
    if (!item || !item.hero_url) return;
    var key = itemKey(item);
    heroAutoFadeKey = key;
    // Hold build plate still while in-use hero is shown, then cross-fade into 3D plate and start rotating
    if (viewer && typeof viewer.setSpinning === 'function') {
      viewer.setSpinning(false);
    }
    var spinBtn = document.getElementById('btnSpin');
    if (spinBtn) spinBtn.classList.remove('active');

    heroAutoFadeTimer = setTimeout(function () {
      heroAutoFadeTimer = null;
      if (state.activeTab !== 'studio') return;
      var cur = currentItem();
      if (!cur || itemKey(cur) !== heroAutoFadeKey || state.stageViewMode !== 'hero') return;
      state.stageViewMode = '3d';
      applyPdpStageViewMode(cur);
      // Sync active tile highlight in kit parts strip
      var stripTiles = document.querySelectorAll('#kitPartsRow .kit-thumb-tile');
      if (stripTiles.length >= 2) {
        stripTiles[0].classList.remove('active');
        if (state.activePartIndex === -1) stripTiles[1].classList.add('active');
      }
      // Begin smooth turntable rotation as the build plate fades in
      setTimeout(function () {
        if (state.activeTab === 'studio' && state.stageViewMode === '3d') {
          if (viewer && typeof viewer.setSpinning === 'function') viewer.setSpinning(true);
          var sb = document.getElementById('btnSpin');
          if (sb) sb.classList.add('active');
        }
      }, 320);
    }, 2200);
  }

  var btnStageModeHeroEl = document.getElementById('btnStageModeHero');
  var btnStageMode3dEl = document.getElementById('btnStageMode3d');
  if (btnStageModeHeroEl) {
    btnStageModeHeroEl.addEventListener('click', function () {
      cancelHeroAutoFade();
      state.activePartIndex = -1;
      state.stageViewMode = 'hero';
      var item = currentItem();
      if (item) renderSelectedItem(false);
    });
  }
  if (btnStageMode3dEl) {
    btnStageMode3dEl.addEventListener('click', function () {
      cancelHeroAutoFade();
      state.stageViewMode = '3d';
      if (viewer && typeof viewer.setSpinning === 'function') viewer.setSpinning(true);
      var sb = document.getElementById('btnSpin');
      if (sb) sb.classList.add('active');
      var item = currentItem();
      if (item) renderSelectedItem(true);
    });
  }

  async function loadItem3D(item, partIndex) {
    var renderKey = itemKey(item) + '#' + partIndex;
    lastRendered3DKey = renderKey;
    try {
      if (item.item_type === 'kit') {
        if (partIndex >= 0 && item.parts[partIndex]) {
          var r = await fetch(item.parts[partIndex].stl_url);
          if (r.ok) viewer.loadBuffer(await r.arrayBuffer());
        } else {
          var uniqueBufs = await Promise.all(
            item.parts.map(function (p) {
              return fetch(p.stl_url).then(function (resp) { return resp.arrayBuffer(); });
            })
          );
          // Expand by each part's kit quantity (e.g. 4x straights, 2x bends = all 17 pieces)
          // while only fetching each unique STL once and capping extreme counts for WebGL smoothness.
          var MAX_PLATE_INSTANCES = 36;
          var expanded = [];
          var expandedAccents = [];
          var explicitAccents = (item.multi_color && Array.isArray(item.multi_color.accent_parts) && item.multi_color.accent_parts.length)
            ? item.multi_color.accent_parts
            : null;
          for (var i = 0; i < item.parts.length; i++) {
            var partObj = item.parts[i];
            var isAccPart = explicitAccents
              ? (explicitAccents.indexOf(partObj.filename) !== -1 || explicitAccents.indexOf(partObj.name) !== -1)
              : (i % 2 === 1);
            var qty = Math.max(1, parseInt(partObj.quantity || 1, 10));
            for (var qIdx = 0; qIdx < qty && expanded.length < MAX_PLATE_INSTANCES; qIdx++) {
              expanded.push(uniqueBufs[i]);
              expandedAccents.push(isAccPart);
            }
          }
          viewer.loadMultipleBuffers(expanded.length ? expanded : uniqueBufs, expandedAccents);
          applyViewerColors(false);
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
      if (item.hero_url) {
        mediaHtml = '<div class="rel-media"><img class="rel-hero-img" loading="lazy" alt="' + escapeHtml(item.name) + '" src="' + escapeHtml(item.hero_url) + '" />' + badgeHtml + '</div>';
      } else if (isKit && pThumbs.length >= 2) {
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
            '<span class="rel-meta num">' + item.quote.filament_grams + 'g</span>' +
          '</div>' +
        '</div>';
      card.addEventListener('click', function () {
        if (state.selectedKey !== itemKey(item)) {
          state.selectedKey = itemKey(item);
          state.selectedItemObj = item;
          state.activePartIndex = -1;
          renderCatalogStrip();
          renderSelectedItem(true);
          syncBrowserUrlForProduct(item, false);
          window.scrollTo({ top: 0, behavior: 'instant' });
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
      priceSubEl.textContent = q.material + ' (' + q.filament_grams + 'g)';
    }
    updateSlicerSummary();

    var verBadgeEl = document.getElementById('stageVerBadge');
    if (verBadgeEl) {
      verBadgeEl.className = '';
      verBadgeEl.innerHTML = verificationBadgeHtml(ver, true);
      var innerSeal = verBadgeEl.querySelector('[data-open-verify]');
      if (innerSeal) {
        innerSeal.addEventListener('click', function (e) {
          e.preventDefault();
          e.stopPropagation();
          switchTab('verification');
        });
      }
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
        safetyNote.style.display = 'inline-flex';
        safetyNote.innerHTML =
          '<svg viewBox="0 0 20 20" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true">' +
            '<rect x="4" y="9" width="12" height="8" rx="2"/>' +
            '<path d="M7 9V6.5a3 3 0 0 1 6 0V9"/>' +
          '</svg>' +
          '<span>Requires <strong>' + escapeHtml(reqMats.join(', ')) + '</strong></span>';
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
      coBtn.disabled = true; coBtn.style.opacity = '0.45';
      addCartBtn.disabled = true; addCartBtn.style.opacity = '0.45';
    } else {
      qAlert.style.display = 'none';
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
      if (inspectPill) inspectPill.textContent = isKit ? ('Full Build Plate (' + item.total_pieces + ' pieces · ' + item.part_count + ' unique STLs)') : 'Interactive 3D Print Bed';
    }
    document.getElementById('hudGrams').textContent = q.filament_grams;
    document.getElementById('hudHours').textContent = q.print_hours;

    // Assembled In-Use Preview -> smooth cross-fade into rotating 3D Build Plate on load
    var curKeyForHero = itemKey(item);
    var isFreshHeroOpen = window._lastHeroStageKey !== curKeyForHero;
    if (isFreshHeroOpen) {
      window._lastHeroStageKey = curKeyForHero;
      state.stageViewMode = item.hero_url ? 'hero' : '3d';
      if (item.hero_url && state.activePartIndex === -1) {
        scheduleHeroFadeToBuildPlate(item);
      } else {
        cancelHeroAutoFade();
      }
    }
    if (!item.hero_url || state.activePartIndex >= 0) {
      cancelHeroAutoFade();
      state.stageViewMode = '3d';
    }
    applyPdpStageViewMode(item);

    // Visual Kit Component Gallery Strip directly beneath 3D canvas
    if (isKit) {
      insp.classList.add('show');
      var row = document.getElementById('kitPartsRow');
      row.innerHTML = '';

      if (item.hero_url) {
        var heroTile = document.createElement('button');
        heroTile.type = 'button';
        heroTile.className = 'kit-thumb-tile' + (state.stageViewMode === 'hero' ? ' active' : '');
        heroTile.innerHTML =
          '<div class="kit-thumb-media"><img loading="lazy" alt="In-use preview" src="' + escapeHtml(item.hero_url) + '" style="object-fit:cover;width:100%;height:100%" /></div>' +
          '<div class="kit-thumb-name">In-Use Preview</div>';
        heroTile.addEventListener('click', function () {
          cancelHeroAutoFade();
          state.activePartIndex = -1;
          state.stageViewMode = 'hero';
          renderSelectedItem(false);
        });
        row.appendChild(heroTile);
      }

      var allTile = document.createElement('button');
      allTile.type = 'button';
      allTile.className = 'kit-thumb-tile' + (state.activePartIndex === -1 && state.stageViewMode !== 'hero' ? ' active' : '');
      allTile.innerHTML =
        '<div class="kit-thumb-media is-all">ALL ' + item.total_pieces + '<br/>PIECES</div>' +
        '<div class="kit-thumb-name">Full Build Plate</div>';
      allTile.addEventListener('click', function () {
        cancelHeroAutoFade();
        state.activePartIndex = -1;
        state.stageViewMode = '3d';
        if (viewer && typeof viewer.setSpinning === 'function') viewer.setSpinning(true);
        var sb = document.getElementById('btnSpin');
        if (sb) sb.classList.add('active');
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
          cancelHeroAutoFade();
          state.activePartIndex = idx;
          state.stageViewMode = '3d';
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
    function renderBulletNotesHtml(rawText) {
      var clean = String(rawText || '').trim();
      if (!clean) return '';
      // Split on newlines, semicolons, or sentence breaks (preserving decimals like 0.2 mm)
      var rawParts = clean
        .replace(/\r\n/g, '\n')
        .split(/\n+|;\s+|\.(?=\s+[A-Z0-9])/g)
        .map(function (s) { return s.replace(/^[\s•\-*]+/, '').trim(); })
        .filter(Boolean);
      if (!rawParts.length) return '';
      return '<ul class="pdp-bullet-list">' + rawParts.map(function (pt) {
        var line = /[.!?]$/.test(pt) ? pt : (pt + '.');
        return '<li>' + escapeHtml(line) + '</li>';
      }).join('') + '</ul>';
    }

    var ovBody = document.getElementById('pdpOverviewBody');
    if (ovBody) {
      var cards = [];
      cards.push(
        '<div class="pdp-info-card"><h4>Design Description</h4><p>' +
        escapeHtml(item.description || item.tagline || 'Watertight functional 3D printable hardware verified for desktop FDM printing.') +
        '</p></div>'
      );
      if (item.assembly_notes) {
        cards.push(
          '<div class="pdp-info-card"><h4>Assembly Notes</h4>' +
          renderBulletNotesHtml(item.assembly_notes) +
          '</div>'
        );
      }
      if (item.print_notes && item.print_notes !== item.assembly_notes) {
        cards.push(
          '<div class="pdp-info-card"><h4>Print Notes</h4>' +
          renderBulletNotesHtml(item.print_notes) +
          '</div>'
        );
      }
      if (item.paint_note) {
        cards.push(
          '<div class="pdp-info-card paint-note-card"><h4>Painting &amp; Multi-Color Notes</h4><p>' +
          escapeHtml(item.paint_note) +
          '</p></div>'
        );
      }
      if (item.hardware_needed && item.hardware_needed.length) {
        cards.push(
          '<div class="pdp-info-card"><h4>Off-the-Shelf Hardware Needed</h4>' +
          '<ul class="pdp-bullet-list">' + item.hardware_needed.map(function (h) {
            return '<li>' + escapeHtml(h) + '</li>';
          }).join('') + '</ul></div>'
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
      ? '<div class="p-row"><span>Creator License Fee</span><span class="num">$' + designerFeeUsd.toFixed(2) + '</span></div>'
      : '';
    var mcFeeUsd = Number(q.multi_color_usd || 0);
    var mcFeeRow = mcFeeUsd > 0
      ? '<div class="p-row" style="color:#7dd3fc"><span>Two-Tone / Multi-Color (' + escapeHtml(state.color.name) + ' + ' + escapeHtml(state.accentColor.name) + ')</span><span class="num">$' + mcFeeUsd.toFixed(2) + '</span></div>'
      : '';
    document.getElementById('priceSummary').innerHTML =
      '<div class="p-row"><span>Filament (' + escapeHtml(q.material) + ' &middot; ' + q.filament_grams + 'g)</span><span class="num">$' + q.material_usd.toFixed(2) + '</span></div>' +
      '<div class="p-row"><span>Print Time (' + q.layer_height + 'mm &middot; ' + q.print_hours + 'h)</span><span class="num">$' + q.machine_usd.toFixed(2) + '</span></div>' +
      mcFeeRow +
      discountRow +
      designerFeeRow +
      '<div class="p-row total"><span>Item Price</span><span class="num">$' + itemPriceFinal.toFixed(2) + ' USD</span></div>' +
      '<div class="p-row" style="font-size:0.72rem;color:var(--text-3);margin-top:6px"><span>Packing &amp; shipping calculated once per box at checkout</span><span>Set by maker</span></div>';

    syncColorModeUI(item);

    document.getElementById('checkoutBtn').textContent =
      'Commission Build - $' + itemPriceFinal.toFixed(2) + ' USD';
    var quickBuildPriceEl = document.getElementById('btnQuickBuildPrice');
    if (quickBuildPriceEl) quickBuildPriceEl.textContent = '$' + itemPriceFinal.toFixed(2);

    renderPdpDigitalLicenseCard(item);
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

  // ---------------------------------------------------------------------------
  // Funded Test-Print Bounty Pool -> Upload Photo Evidence -> Earn & Claim ADA
  // ---------------------------------------------------------------------------

  var evPhotoDataUrl = '';
  var evPhotoInp = document.getElementById('evPhotoInput');
  var evPhotoDz = document.getElementById('evPhotoDropzone');
  function loadEvPhotoFile(file) {
    var wrap = document.getElementById('evPhotoPreviewWrap');
    var img = document.getElementById('evPhotoPreview');
    var titleEl = document.getElementById('evPhotoDropTitle');
    if (!file) {
      evPhotoDataUrl = '';
      if (wrap) wrap.style.display = 'none';
      if (titleEl) titleEl.textContent = 'Click to upload or drop finished print photo';
      return;
    }
    var reader = new FileReader();
    reader.onload = function () {
      evPhotoDataUrl = String(reader.result || '');
      if (img && wrap) {
        img.src = evPhotoDataUrl;
        wrap.style.display = 'block';
      }
      if (titleEl) titleEl.textContent = file.name + ' (click to replace)';
    };
    reader.readAsDataURL(file);
  }
  if (evPhotoDz && evPhotoInp) {
    evPhotoDz.addEventListener('click', function () { evPhotoInp.click(); });
    evPhotoDz.addEventListener('keydown', function (e) {
      if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); evPhotoInp.click(); }
    });
    evPhotoDz.addEventListener('dragover', function (e) {
      e.preventDefault();
      evPhotoDz.classList.add('dragover');
    });
    evPhotoDz.addEventListener('dragleave', function () { evPhotoDz.classList.remove('dragover'); });
    evPhotoDz.addEventListener('drop', function (e) {
      e.preventDefault();
      evPhotoDz.classList.remove('dragover');
      var f = e.dataTransfer && e.dataTransfer.files && e.dataTransfer.files[0];
      if (f) {
        try {
          var dt = new DataTransfer();
          dt.items.add(f);
          evPhotoInp.files = dt.files;
        } catch (_) {}
        loadEvPhotoFile(f);
      }
    });
  }
  if (evPhotoInp) {
    evPhotoInp.addEventListener('change', function () {
      loadEvPhotoFile(evPhotoInp.files && evPhotoInp.files[0]);
    });
  }

  var BP_ASSET_PRESETS = {
    ADA: {
      ticker: 'ADA',
      display_name: 'Cardano ADA',
      policy_id: '',
      asset_name: '',
      decimals: 6,
      amount: 100,
      reward_per_print: 5,
      quick: [50, 100, 250, 500],
    },
    USDM: {
      ticker: 'USDM',
      display_name: 'Mehen USDM',
      policy_id: 'c48cbb3d5e57ed56e276bc45f99ab39abe94e6cd7ac39fb402da47ad',
      asset_name: '0014df105553444d',
      decimals: 6,
      amount: 250,
      reward_per_print: 2.5,
      quick: [50, 100, 250, 500],
    },
    HOSKY: {
      ticker: 'HOSKY',
      display_name: 'HOSKY Token',
      policy_id: 'a0028f350aaabe0545fdcb56b039bfb08e4bb4d8c4d7c3c7d481c235',
      asset_name: '484f534b59',
      decimals: 0,
      amount: 100000000,
      reward_per_print: 5000000,
      quick: [10000000, 50000000, 100000000, 500000000],
    },
    NIGHT: {
      ticker: 'NIGHT',
      display_name: 'Midnight NIGHT',
      policy_id: '',
      asset_name: '4e49474854',
      decimals: 6,
      amount: 1000,
      reward_per_print: 25,
      quick: [250, 500, 1000, 5000],
    },
    ADO: {
      ticker: 'ADO',
      display_name: 'Adosia ADO',
      policy_id: '',
      asset_name: '41444f',
      decimals: 0,
      amount: 5000,
      reward_per_print: 100,
      quick: [1000, 5000, 10000, 25000],
    },
    CUSTOM: {
      ticker: '',
      display_name: '',
      policy_id: '',
      asset_name: '',
      decimals: 6,
      amount: 100,
      reward_per_print: 5,
      quick: [50, 100, 500, 1000],
    },
  };

  function fmtTokenAmt(amt) {
    var n = Number(amt || 0);
    if (n >= 1000000) return (n / 1000000).toFixed(n % 1000000 === 0 ? 0 : 1) + 'M';
    if (n >= 1000 && Math.abs(n - Math.round(n)) < 0.001) return Math.round(n).toLocaleString();
    return Number(n.toFixed(2)).toLocaleString();
  }

  function applyBpAssetPreset(key) {
    var p = BP_ASSET_PRESETS[key] || BP_ASSET_PRESETS.ADA;
    document.querySelectorAll('.bp-preset-pill').forEach(function (b) {
      b.classList.toggle('active', b.dataset.assetPreset === key);
    });
    var tEl = document.getElementById('bpAssetTicker');
    var aEl = document.getElementById('bpDepositAda');
    var rEl = document.getElementById('bpRewardPerPrint');
    var dEl = document.getElementById('bpAssetDecimals');
    var pidEl = document.getElementById('bpAssetPolicyId');
    var anEl = document.getElementById('bpAssetName');
    var dnEl = document.getElementById('bpAssetDisplayName');
    var natWrap = document.getElementById('bpNativeAssetFields');
    if (tEl) tEl.value = p.ticker;
    if (aEl) aEl.value = String(p.amount);
    if (rEl) rEl.value = String(p.reward_per_print);
    if (dEl) dEl.value = String(p.decimals);
    if (pidEl) pidEl.value = p.policy_id;
    if (anEl) anEl.value = p.asset_name;
    if (dnEl) dnEl.value = p.display_name;
    if (natWrap) natWrap.style.display = key === 'ADA' ? 'none' : 'grid';

    var qWrap = document.getElementById('bpQuickAmtPills');
    if (qWrap && p.quick) {
      qWrap.innerHTML = p.quick.map(function (v, i) {
        return '<button type="button" class="btn btn-secondary btn-sm quick-pool-pill' + (i === 1 ? ' active' : '') + '" data-quick-pool="' + v + '">' + fmtTokenAmt(v) + ' ' + escapeHtml(p.ticker || '') + '</button>';
      }).join('');
      qWrap.querySelectorAll('.quick-pool-pill').forEach(function (pill) {
        pill.addEventListener('click', function () {
          var val = pill.dataset.quickPool || '100';
          if (aEl) aEl.value = val;
          qWrap.querySelectorAll('.quick-pool-pill').forEach(function (x) { x.classList.toggle('active', x === pill); });
        });
      });
    }
  }

  document.querySelectorAll('.bp-preset-pill').forEach(function (btn) {
    btn.addEventListener('click', function () {
      applyBpAssetPreset(btn.dataset.assetPreset || 'ADA');
    });
  });

  function renderMultiAssetPoolUI(pool) {
    var pools = (pool && pool.asset_pools) || [];
    var activeFunded = pools.filter(function (p) { return p.active && Number(p.reward_per_print || 0) > 0; });
    var stackedEl = document.getElementById('bpStackedRate');
    if (stackedEl) {
      if (activeFunded.length) {
        stackedEl.textContent = activeFunded.map(function (p) {
          return '+' + fmtTokenAmt(p.reward_per_print) + ' ' + p.ticker;
        }).join(' · ');
      } else {
        stackedEl.textContent = '+5 ADA';
      }
    }

    var stripEl = document.getElementById('bpActivePoolsStrip');
    if (stripEl) {
      var showPools = pools.filter(function (p) { return p.active || Number(p.available_amount || 0) > 0; });
      if (showPools.length > 1 || (showPools.length === 1 && showPools[0].ticker !== 'ADA')) {
        stripEl.style.display = 'flex';
        stripEl.innerHTML = showPools.map(function (p) {
          var funded = Number(p.available_amount || 0) >= Number(p.reward_per_print || 0) && Number(p.available_amount || 0) > 0;
          return '<div class="bp-pool-pill' + (funded ? ' funded' : '') + '">' +
            '<strong>+' + escapeHtml(fmtTokenAmt(p.reward_per_print)) + ' ' + escapeHtml(p.ticker) + '</strong>' +
            '<span>/ print &middot; ' + escapeHtml(fmtTokenAmt(p.available_amount)) + ' avail</span>' +
            (!p.active ? '<span class="badge warn" style="font-size:0.65rem">Paused</span>' : '') +
          '</div>';
        }).join('');
      } else {
        stripEl.style.display = 'none';
      }
    }

    var fundedContractPools = pools.filter(function (p) { return Number(p.available_amount || 0) > 0; });
    var myClaimableAda = Number((pool && pool.my_claimable_ada) || 0);
    var claimableAssets = (pool && pool.my_claimable_assets) || [];

    var activeTickers = [];
    fundedContractPools.forEach(function (p) {
      if (p.ticker && activeTickers.indexOf(p.ticker) === -1) activeTickers.push(p.ticker);
    });
    if (myClaimableAda > 0 && activeTickers.indexOf('ADA') === -1) activeTickers.unshift('ADA');
    claimableAssets.forEach(function (a) {
      if (a.ticker && activeTickers.indexOf(a.ticker) === -1) activeTickers.push(a.ticker);
    });

    var claimHeadingEl = document.getElementById('bpClaimHeading');
    var claimSubEl = document.getElementById('bpClaimSubtitle');
    var claimTabLblEl = document.getElementById('qcTabLbl-claim');
    if (claimHeadingEl) {
      if (activeTickers.length === 1) {
        claimHeadingEl.textContent = 'Claim Earned ' + activeTickers[0];
      } else if (activeTickers.length > 1) {
        claimHeadingEl.textContent = 'Claim Earned ' + activeTickers.join(' & ');
      } else {
        claimHeadingEl.textContent = 'Claim Verified Rewards';
      }
    }
    if (claimTabLblEl) {
      claimTabLblEl.textContent = (activeTickers.length === 1) ? ('Claim ' + activeTickers[0]) : 'Claim Rewards';
    }
    if (claimSubEl) {
      if (fundedContractPools.length || myClaimableAda > 0 || claimableAssets.length) {
        claimSubEl.textContent = 'Send your verified rewards to your Cardano wallet, Account Bond, or Wallet B gas.';
      } else {
        claimSubEl.textContent = 'No reward balances are currently funded in the bounty contract.';
      }
    }

    var contractAvailBox = document.getElementById('bpContractAvailBox');
    if (contractAvailBox) {
      if (fundedContractPools.length) {
        contractAvailBox.style.display = 'flex';
        contractAvailBox.innerHTML = '<span style="font-size:0.76rem;color:#93c5fd;font-weight:700;align-self:center">Available in Contract:</span>' +
          fundedContractPools.map(function (p) {
            return '<span class="badge blue num">' + escapeHtml(fmtTokenAmt(p.available_amount)) + ' ' + escapeHtml(p.ticker) + '</span>';
          }).join('');
      } else {
        contractAvailBox.style.display = 'none';
      }
    }

    var claimAssetsBox = document.getElementById('bpClaimableAssetsBox');
    if (claimAssetsBox) {
      if (myClaimableAda > 0 || claimableAssets.length) {
        var myPills = [];
        if (myClaimableAda > 0) {
          myPills.push('<span class="badge green num">+' + escapeHtml(fmtTokenAmt(myClaimableAda)) + ' ADA</span>');
        }
        claimableAssets.forEach(function (a) {
          myPills.push('<span class="badge green num">+' + escapeHtml(fmtTokenAmt(a.amount)) + ' ' + escapeHtml(a.ticker) + '</span>');
        });
        claimAssetsBox.style.display = 'flex';
        claimAssetsBox.innerHTML = '<span style="font-size:0.76rem;color:#86efac;font-weight:700;align-self:center">Your Claimable Balance:</span>' + myPills.join('');
      } else {
        claimAssetsBox.style.display = 'none';
      }
    }

    var manageEl = document.getElementById('bpAssetPoolsManageList');
    if (manageEl && pool && pool.is_admin) {
      if (!pools.length) {
        manageEl.innerHTML = '<div style="font-size:0.8rem;color:var(--text-3)">No reward asset pools configured yet.</div>';
      } else {
        manageEl.innerHTML = pools.map(function (p) {
          return '<div class="bp-manage-row">' +
            '<div>' +
              '<div style="display:flex;align-items:center;gap:7px;flex-wrap:wrap">' +
                '<strong>' + escapeHtml(p.display_name || p.ticker) + ' (' + escapeHtml(p.ticker) + ')</strong>' +
                '<span class="badge ' + (p.active ? 'green' : 'warn') + '">' + (p.active ? 'Active' : 'Paused') + '</span>' +
                '<span class="badge blue num">Avail: ' + escapeHtml(fmtTokenAmt(p.available_amount)) + ' ' + escapeHtml(p.ticker) + '</span>' +
              '</div>' +
              '<div class="mono" style="font-size:0.69rem;color:var(--text-3);margin-top:3px">' +
                (p.policy_id ? ('Policy: ' + escapeHtml(p.policy_id.slice(0, 20)) + '... &middot; ') : 'Native Layer-1 ADA &middot; ') +
                'Deposited: ' + escapeHtml(fmtTokenAmt(p.deposited_amount)) + ' &middot; Claimed: ' + escapeHtml(fmtTokenAmt(p.claimed_amount)) +
                ' &middot; ~' + (p.prints_remaining || 0) + ' prints left' +
              '</div>' +
            '</div>' +
            '<div class="bp-manage-controls">' +
              '<label style="font-size:0.72rem;color:var(--text-3)">Per print:</label>' +
              '<input type="number" step="any" min="0" value="' + escapeHtml(String(p.reward_per_print)) + '" data-pool-rate-inp="' + escapeHtml(p.asset_key) + '" />' +
              '<button type="button" class="btn btn-secondary btn-xs" data-pool-save-rate="' + escapeHtml(p.asset_key) + '">Save Rate</button>' +
              '<button type="button" class="btn btn-secondary btn-xs" data-pool-toggle-active="' + escapeHtml(p.asset_key) + '" data-next-active="' + (p.active ? '0' : '1') + '">' + (p.active ? 'Pause' : 'Activate') + '</button>' +
            '</div>' +
          '</div>';
        }).join('');

        manageEl.querySelectorAll('[data-pool-save-rate]').forEach(function (btn) {
          btn.addEventListener('click', async function () {
            var ak = btn.dataset.poolSaveRate;
            var inp = manageEl.querySelector('[data-pool-rate-inp="' + ak + '"]');
            var val = parseFloat(inp ? inp.value : '0');
            try {
              await api('/api/bounty-pool/asset-config', {
                method: 'POST',
                headers: { 'Content-Type': 'application/json' },
                body: JSON.stringify({ asset_key: ak, reward_per_print: val }),
              });
              toast('Updated ' + ak + ' reward rate to ' + val + ' per print!', 'ok');
              await loadBountyPool();
            } catch (e) { toast(e.message, 'err'); }
          });
        });

        manageEl.querySelectorAll('[data-pool-toggle-active]').forEach(function (btn) {
          btn.addEventListener('click', async function () {
            var ak = btn.dataset.poolToggleActive;
            var nextAct = btn.dataset.nextActive === '1';
            try {
              await api('/api/bounty-pool/asset-config', {
                method: 'POST',
                headers: { 'Content-Type': 'application/json' },
                body: JSON.stringify({ asset_key: ak, active: nextAct }),
              });
              toast(ak + ' pool ' + (nextAct ? 'activated' : 'paused') + '.', 'ok');
              await loadBountyPool();
            } catch (e) { toast(e.message, 'err'); }
          });
        });
      }
    }
  }

  async function loadBountyPool() {
    if (!isOperatorUnlocked()) return;
    try {
      var pool = await api('/api/bounty-pool');
      state.bountyPool = pool;
      var availEl = document.getElementById('bpAvailAda');
      var myClmEl = document.getElementById('bpMyClaimable');
      var myDoneEl = document.getElementById('bpMyClaimed');
      var kpiClm = document.getElementById('opKpiClaimable');
      var badgeClm = document.getElementById('claimableBadge');
      var avail = Number(pool.pool_available_ada || 0);
      var myC = Number(pool.my_claimable_ada || 0);
      var myD = Number(pool.my_claimed_ada || 0);
      var myAssets = pool.my_claimable_assets || [];
      var hasAnyClaimable = myC > 0 || myAssets.length > 0;
      if (availEl) availEl.textContent = avail.toLocaleString() + ' ADA';
      if (myClmEl) myClmEl.textContent = myC.toLocaleString() + ' ADA' + (myAssets.length ? (' + ' + myAssets.length + ' token' + (myAssets.length > 1 ? 's' : '')) : '');
      if (myDoneEl) myDoneEl.textContent = myD.toLocaleString() + ' ADA';
      if (kpiClm) kpiClm.textContent = myC.toLocaleString() + ' ADA';
      if (badgeClm) badgeClm.textContent = myC > 0 ? (myC + ' ADA') : (myAssets.length ? (myAssets.length + ' tok') : '0');

      var addrInp = document.getElementById('bpClaimAddr');
      if (addrInp && !addrInp.value) {
        var acctAddr = (state.operatorAccount && state.operatorAccount.cardano_address) ||
          (state.authUser && state.authUser.cardano_address) || '';
        if (acctAddr) addrInp.value = acctAddr;
      }
      var claimBtn = document.getElementById('btnClaimEarnedAda');
      if (claimBtn) {
        claimBtn.disabled = !hasAnyClaimable;
        claimBtn.textContent = hasAnyClaimable
          ? ('Claim ' + (myC > 0 ? (myC + ' ADA') : '') + (myC > 0 && myAssets.length ? ' + ' : '') + (myAssets.length ? (myAssets.length + ' Native Token' + (myAssets.length > 1 ? 's' : '')) : '') + ' Now')
          : 'Claim Earned Rewards';
      }
      var claimTabPill = document.getElementById('qcTabPill-claim');
      if (claimTabPill) {
        if (hasAnyClaimable) {
          claimTabPill.style.display = 'inline-flex';
          claimTabPill.className = 'shop-tab-pill ok';
          claimTabPill.textContent = myC > 0 ? (myC + ' ADA') : (myAssets.length + ' tok');
        } else {
          claimTabPill.style.display = 'none';
        }
      }
      var claimsArr = pool.my_claims || [];
      var histTabPill = document.getElementById('qcTabPill-history');
      if (histTabPill) {
        if (claimsArr.length > 0) {
          histTabPill.style.display = 'inline-flex';
          histTabPill.className = 'shop-tab-pill';
          histTabPill.textContent = String(claimsArr.length);
        } else {
          histTabPill.style.display = 'none';
        }
      }
      var fundTabBtn = document.getElementById('bpAdminFundTabBtn');
      if (fundTabBtn) {
        fundTabBtn.style.display = pool.is_admin ? 'inline-flex' : 'none';
      }
      window._bountyPerPrintAda = Number(pool.bounty_per_print_ada || 5);
      renderMultiAssetPoolUI(pool);
      renderQcSecurityAndSessions(pool);
      renderAdminReviewQueue(pool);
      renderBountyClaims(claimsArr);
      requestAnimationFrame(function () {
        var v = ensureQcBedViewer();
        if (v) v.render();
      });
    } catch (_) {}
  }

  function setQcSubTab(tabName) {
    var next = (tabName === 'claim' || tabName === 'history' || tabName === 'fund') ? tabName : 'submit';
    document.querySelectorAll('.shop-subtab[data-qc-tab]').forEach(function (btn) {
      var isAct = btn.dataset.qcTab === next;
      btn.classList.toggle('active', isAct);
      btn.setAttribute('aria-selected', isAct ? 'true' : 'false');
    });
    document.querySelectorAll('.qc-tab-pane[data-qc-pane]').forEach(function (pane) {
      pane.classList.toggle('active', pane.dataset.qcPane === next);
    });
    if (next === 'submit') {
      requestAnimationFrame(function () {
        var v = ensureQcBedViewer();
        if (v) v.render();
      });
    }
  }
  document.querySelectorAll('.shop-subtab[data-qc-tab]').forEach(function (btn) {
    btn.addEventListener('click', function () {
      setQcSubTab(btn.dataset.qcTab);
    });
  });
  document.querySelectorAll('.quick-pool-pill').forEach(function (pill) {
    pill.addEventListener('click', function () {
      var val = pill.dataset.quickPool || '100';
      var inp = document.getElementById('bpDepositAda');
      if (inp) inp.value = val;
      document.querySelectorAll('.quick-pool-pill').forEach(function (p) {
        p.classList.toggle('active', p === pill);
      });
    });
  });

  var activePlateSessionId = '';
  var activePlateSessions = [];

  function renderQcSecurityAndSessions(pool) {
    var secStrip = document.getElementById('qcSecurityStrip');
    var elig = (pool && pool.operator_eligibility) || null;
    var pendingAda = Number((pool && pool.my_pending_ada) || 0);
    if (secStrip) {
      if (!elig) {
        secStrip.style.display = 'none';
      } else {
        var pills = [];
        if (elig.is_banned) {
          pills.push('<span class="qc-sec-pill err">Suspended: ' + escapeHtml(elig.ban_reason || 'Fraud violation') + '</span>');
        } else if (elig.is_bonded) {
          pills.push('<span class="qc-sec-pill ok">Maker Bond Active (' + escapeHtml(String(elig.bond_ada)) + ' ADA)</span>');
        } else {
          pills.push('<span class="qc-sec-pill err">Maker Bond Required to Earn Bounties</span>');
        }
        pills.push('<span class="qc-sec-pill">Daily Cap: ' + elig.daily_designs_used + '/' + elig.daily_designs_limit + ' designs &middot; ' + elig.daily_ada_used + '/' + elig.daily_ada_limit + ' ADA</span>');
        if (elig.trusted_fast_track) {
          pills.push('<span class="qc-sec-pill ok">Trusted Fast-Track (' + elig.completed_shipments + ' paid shipments)</span>');
        } else {
          pills.push('<span class="qc-sec-pill warn">48h Challenge Escrow Window</span>');
        }
        if (pendingAda > 0) {
          pills.push('<span class="qc-sec-pill warn">Pending Review: +' + escapeHtml(String(pendingAda)) + ' ADA</span>');
        }
        secStrip.innerHTML = pills.join('');
        secStrip.style.display = 'flex';
      }
    }

    activePlateSessions = (pool && Array.isArray(pool.active_plate_sessions)) ? pool.active_plate_sessions : [];
    if (activePlateSessions.length) {
      var exists = activePlateSessions.some(function (s) { return s.session_id === activePlateSessionId; });
      if (!exists) activePlateSessionId = activePlateSessions[0].session_id;
    } else {
      activePlateSessionId = '';
    }
    renderActiveNonceBanner();
  }

  function renderActiveNonceBanner() {
    var box = document.getElementById('qcActiveNonceBanner');
    if (!box) return;
    if (!activePlateSessions.length) {
      box.innerHTML = '<div class="qc-nonce-empty"><strong>Step 1 Required:</strong> Download your Test Plate <code>.ZIP</code> above to receive a unique challenge code (e.g. <code>SF-7K4M</code>) bound to your bonded operator session.</div>';
      return;
    }
    var cur = activePlateSessions.find(function (s) { return s.session_id === activePlateSessionId; }) || activePlateSessions[0];
    activePlateSessionId = cur.session_id;
    var elapsedMin = Math.max(0, (Date.now() / 1000 - Number(cur.created_at || 0)) / 60);
    var minWait = Number(cur.min_wait_minutes || 0);
    var remMin = Math.max(0, Math.ceil(minWait - elapsedMin));
    var waitPill = remMin > 0
      ? '<span class="qc-sec-pill warn">Print-time gate: ~' + remMin + ' min remaining (min ' + Math.round(minWait) + 'm)</span>'
      : '<span class="qc-sec-pill ok">Print-time gate cleared - ready for photo upload</span>';
    var selHtml = activePlateSessions.length > 1
      ? ('<select id="qcPlateSessionSelect" style="width:auto;font-size:0.75rem;padding:4px 8px">' +
          activePlateSessions.map(function (s) {
            var dkCnt = (s.design_keys || []).length;
            return '<option value="' + escapeHtml(s.session_id) + '"' + (s.session_id === cur.session_id ? ' selected' : '') + '>' +
              escapeHtml(s.challenge_nonce) + ' (' + dkCnt + ' item' + (dkCnt === 1 ? '' : 's') + ')' +
            '</option>';
          }).join('') +
        '</select>')
      : '';
    box.innerHTML =
      '<div style="display:flex;align-items:center;gap:12px;flex-wrap:wrap">' +
        '<span class="qc-nonce-code-chip">' + escapeHtml(cur.challenge_nonce) + '</span>' +
        '<div style="font-size:0.77rem;color:#e2e8f0;line-height:1.4">' +
          '<div><strong>Write code <span class="mono">' + escapeHtml(cur.challenge_nonce) + '</span> on paper next to your printed parts on the bed</strong></div>' +
          '<div style="color:#94a3b8;font-size:0.72rem;margin-top:2px">Session bound to ' + (cur.design_keys || []).length + ' downloaded design(s) &middot; ' + escapeHtml((cur.design_keys || []).slice(0, 3).join(', ')) + ((cur.design_keys || []).length > 3 ? '...' : '') + '</div>' +
        '</div>' +
      '</div>' +
      '<div style="display:flex;align-items:center;gap:8px;flex-wrap:wrap">' + waitPill + selHtml + '</div>';

    var selEl = document.getElementById('qcPlateSessionSelect');
    if (selEl) {
      selEl.addEventListener('change', function () {
        activePlateSessionId = selEl.value;
        renderActiveNonceBanner();
      });
    }
  }

  function renderAdminReviewQueue(pool) {
    var wrap = document.getElementById('bpAdminReviewQueue');
    if (!wrap || !pool || !pool.is_admin) return;
    var items = pool.admin_pending_claims || [];
    if (!items.length) {
      wrap.innerHTML = '<div style="font-size:0.8rem;color:var(--text-3)">No pending test-print submissions awaiting review.</div>';
      return;
    }
    wrap.innerHTML = items.map(function (c) {
      return '<div class="bp-admin-review-row">' +
        (c.evidence_url ? '<a href="' + escapeHtml(c.evidence_url) + '" target="_blank" rel="noopener"><img src="' + escapeHtml(c.evidence_url) + '" alt="Evidence photo" /></a>' : '') +
        '<div style="flex:1;min-width:0">' +
          '<div style="display:flex;gap:7px;align-items:center;flex-wrap:wrap">' +
            '<strong style="font-size:0.84rem">' + escapeHtml(c.design_key) + '</strong>' +
            '<span class="badge orange">CODE ' + escapeHtml(c.challenge_nonce || 'NONE') + '</span>' +
            '<span class="badge blue num">+' + escapeHtml(String(c.reward_ada || 0)) + ' ADA</span>' +
            '<span class="badge">Bond: ' + escapeHtml(String(c.operator_bond_ada || 0)) + ' ADA</span>' +
          '</div>' +
          '<div style="font-size:0.74rem;color:var(--text-2);margin-top:4px">' +
            'Operator: <strong>' + escapeHtml(c.operator_email || c.operator_name || c.user_id) + '</strong> &middot; ' +
            escapeHtml(c.material_used || 'PETG') + ' &middot; Score ' + Math.round(Number(c.screen_score || 0) * 100) + '%' +
          '</div>' +
          '<div class="mono" style="font-size:0.68rem;color:var(--text-3);margin-top:3px">' + escapeHtml(c.screen_notes || '') + '</div>' +
        '</div>' +
        '<div class="bp-admin-review-actions">' +
          '<button type="button" class="btn btn-green btn-xs" data-admin-review="approve" data-claim-id="' + escapeHtml(c.claim_id) + '">Approve Now</button>' +
          '<button type="button" class="btn btn-secondary btn-xs" data-admin-review="reject" data-claim-id="' + escapeHtml(c.claim_id) + '">Reject</button>' +
          '<button type="button" class="btn btn-danger btn-xs" data-admin-review="reject_and_slash" data-claim-id="' + escapeHtml(c.claim_id) + '">Reject &amp; Slash</button>' +
        '</div>' +
      '</div>';
    }).join('');

    wrap.querySelectorAll('[data-admin-review]').forEach(function (btn) {
      btn.addEventListener('click', async function () {
        var cid = btn.dataset.claimId;
        var act = btn.dataset.adminReview;
        var reason = '';
        if (act !== 'approve') {
          reason = window.prompt(
            act === 'reject_and_slash'
              ? 'Enter fraud reason (will suspend operator & sign SlashOperator voucher):'
              : 'Enter rejection reason:',
            act === 'reject_and_slash' ? 'Missing verification code / fraudulent bed photo' : 'Unclear photo or parts not visible'
          );
          if (reason === null) return;
        }
        try {
          var res = await api('/api/bounty-pool/admin/review-claim', {
            method: 'POST',
            headers: { 'Content-Type': 'application/json' },
            body: JSON.stringify({ claim_id: cid, action: act, reason: reason }),
          });
          if (act === 'approve') {
            toast('Approved claim ' + cid + ' - rewards unlocked for operator.', 'ok');
          } else if (act === 'reject_and_slash') {
            var sv = res.slash_voucher || {};
            toast('Rejected ' + cid + ', suspended operator & signed ' + (sv.slash_ada || 50) + ' ADA Slash voucher!', 'ok');
          } else {
            toast('Rejected claim ' + cid + ' and returned reserved funds to pool.', 'ok');
          }
          await loadBountyPool();
        } catch (e) { toast(e.message, 'err'); }
      });
    });
  }

  function renderBountyClaims(claims) {
    var wrap = document.getElementById('bpClaimsList');
    if (!wrap) return;
    if (!claims.length) {
      wrap.innerHTML = '<div style="color:var(--text-3);font-size:0.82rem;padding:6px 0">No test-print photo submissions yet. Download a test plate, print it with your challenge code, and upload your photo to earn rewards.</div>';
      return;
    }
    wrap.innerHTML = claims.map(function (c) {
      var stCls = c.status === 'claimed'
        ? 'green'
        : (c.status === 'claimable'
            ? 'blue'
            : (c.status === 'rejected' ? 'err' : 'orange'));
      var stTxt = c.status === 'claimed'
        ? 'CLAIMED'
        : (c.status === 'claimable'
            ? 'CLAIMABLE'
            : (c.status === 'pending_review'
                ? 'PENDING REVIEW (48h)'
                : (c.status === 'rejected' ? 'REJECTED' : 'VERIFIED (AWAITING POOL)')));
      var rewardChips = [];
      if (Number(c.reward_ada || 0) > 0) {
        rewardChips.push('<strong class="num" style="color:#6ee7b7">+' + fmtBountyAmt(c.reward_ada, 'ADA') + ' ADA</strong>');
      }
      var aRews = Array.isArray(c.asset_rewards) ? c.asset_rewards : [];
      aRews.forEach(function (ar) {
        if (Number(ar.reward_amount || 0) > 0) {
          rewardChips.push('<strong class="num" style="color:#93c5fd">+' + fmtBountyAmt(ar.reward_amount, ar.ticker) + ' ' + escapeHtml(ar.ticker) + '</strong>');
        }
      });
      if (!rewardChips.length) {
        rewardChips.push('<strong class="num" style="color:var(--text-3)">+0 ADA</strong>');
      }
      return (
        '<div class="bp-claim-row">' +
          (c.evidence_url ? '<img class="bp-claim-thumb" src="' + escapeHtml(c.evidence_url) + '" alt="Evidence" />' : '') +
          '<div style="flex:1;min-width:0">' +
            '<div style="display:flex;justify-content:space-between;gap:8px;align-items:center">' +
              '<strong style="font-size:0.84rem">' + escapeHtml(c.design_key) + '</strong>' +
              '<span class="badge ' + stCls + '">' + stTxt + '</span>' +
            '</div>' +
            '<div style="font-size:0.74rem;color:var(--text-3);margin-top:2px">' +
              (c.challenge_nonce ? ('Code <strong class="mono">' + escapeHtml(c.challenge_nonce) + '</strong> &middot; ') : '') +
              escapeHtml(c.material_used || 'PETG') + ' &middot; Print ' + c.print_score + '/5 &middot; Fit ' + c.fit_score + '/5 &middot; ' +
              rewardChips.join(' <span style="opacity:0.55">+</span> ') +
            '</div>' +
            '<div class="mono" style="font-size:0.68rem;color:var(--text-3);margin-top:2px">SHA-256: ' + escapeHtml((c.evidence_sha256 || '').slice(0, 18)) + '...' +
              (c.review_reason ? (' &middot; ' + escapeHtml(c.review_reason)) : '') +
              (c.claim_tx_hash ? ' &middot; Claim: ' + escapeHtml(c.claim_tx_hash.slice(0, 16)) + '...' : '') +
            '</div>' +
          '</div>' +
        '</div>'
      );
    }).join('');
  }

  var bpDepositForm = document.getElementById('bpDepositForm');
  if (bpDepositForm) {
    bpDepositForm.addEventListener('submit', async function (ev) {
      ev.preventDefault();
      try {
        var ticker = ((document.getElementById('bpAssetTicker') && document.getElementById('bpAssetTicker').value) || 'ADA').trim().toUpperCase();
        var amt = parseFloat(document.getElementById('bpDepositAda').value || '0');
        var rpp = parseFloat((document.getElementById('bpRewardPerPrint') && document.getElementById('bpRewardPerPrint').value) || '5');
        var dec = parseInt((document.getElementById('bpAssetDecimals') && document.getElementById('bpAssetDecimals').value) || '6', 10);
        var pid = ((document.getElementById('bpAssetPolicyId') && document.getElementById('bpAssetPolicyId').value) || '').trim();
        var aname = ((document.getElementById('bpAssetName') && document.getElementById('bpAssetName').value) || '').trim();
        var dname = ((document.getElementById('bpAssetDisplayName') && document.getElementById('bpAssetDisplayName').value) || ticker).trim();
        var txh = (document.getElementById('bpDepositTx').value || '').trim();
        var notes = (document.getElementById('bpDepositNotes').value || '').trim();
        await api('/api/bounty-pool/deposit', {
          method: 'POST',
          headers: { 'Content-Type': 'application/json' },
          body: JSON.stringify({
            ticker: ticker,
            display_name: dname,
            policy_id: pid,
            asset_name: aname,
            decimals: isNaN(dec) ? 6 : dec,
            amount: amt,
            amount_ada: ticker === 'ADA' ? amt : 0,
            reward_per_print: rpp,
            tx_hash: txh,
            notes: notes,
          }),
        });
        toast('Recorded ' + fmtTokenAmt(amt) + ' ' + ticker + ' (' + fmtTokenAmt(rpp) + ' ' + ticker + '/print) in Bounty Pool!', 'ok');
        document.getElementById('bpDepositTx').value = '';
        document.getElementById('bpDepositNotes').value = '';
        await loadBountyPool();
      } catch (e) { toast(e.message, 'err'); }
    });
  }

  var testBedItems = [];
  var qcBedViewer = null;
  var qcStlRawCache = Object.create(null);
  var qcBedRenderSeq = 0;
  var qcActivePlateIdx = 0;

  function makeTestBedItem(it) {
    var rawParts = Array.isArray(it.plate_parts) && it.plate_parts.length
      ? it.plate_parts
      : [{
          name: it.name,
          stl_url: it.item_type === 'kit' ? '' : ('/api/models/' + encodeURIComponent(it.model_id || String(it.design_key || '').replace(/^[^:]+:/, '')) + '/stl'),
          x_mm: Number(it.size_x_mm || 45),
          y_mm: Number(it.size_y_mm || 45),
          z_mm: Number(it.size_z_mm || 20),
        }];
    return {
      key: it.design_key || it.key,
      model_id: it.model_id || '',
      name: it.name,
      label: it.name + ' [' + (it.item_type === 'kit' ? 'KIT' : 'PART') + ']',
      item_type: it.item_type,
      thumb_url: it.thumb_url || '',
      size_x_mm: Number(it.size_x_mm || 45),
      size_y_mm: Number(it.size_y_mm || 45),
      filament_grams: Number(it.filament_grams || 18),
      print_hours: Number(it.print_hours || 0.8),
      plate_parts: rawParts,
    };
  }

  function packMultiBed220(designItems) {
    // Exact 2D MaxRects (Best Short Side Fit with 90-degree rotation) across 1 or more 220x220 mm plates.
    // Supports large multi-part kits automatically by opening Plate 2, Plate 3, etc. as needed.
    var BED = 220;
    var MARGIN = 5;
    var GAP = 4;
    var USABLE = BED - 2 * MARGIN; // 210 x 210 mm
    var flatParts = [];

    (designItems || []).forEach(function (des, dIdx) {
      var pts = (des.plate_parts && des.plate_parts.length)
        ? des.plate_parts
        : [{ name: des.name, stl_url: '', x_mm: Number(des.size_x_mm || 45), y_mm: Number(des.size_y_mm || 45), z_mm: 20 }];
      pts.forEach(function (p) {
        var pw = Math.max(8, Math.min(USABLE, Number(p.x_mm || 35)));
        var ph = Math.max(8, Math.min(USABLE, Number(p.y_mm || 35)));
        flatParts.push({
          designIdx: dIdx,
          designKey: des.key,
          designName: des.name,
          name: p.name || des.name,
          stl_url: p.stl_url || '',
          w: pw,
          h: ph,
          accent: (dIdx % 2 === 1),
        });
      });
    });

    if (!flatParts.length) {
      return { plates: [], plateCount: 0, partCount: 0, areaPct: 0 };
    }

    var ordered = flatParts.slice().sort(function (a, b) {
      var ma = Math.max(a.w, a.h), mb = Math.max(b.w, b.h);
      if (mb !== ma) return mb - ma;
      return (b.w * b.h) - (a.w * a.h);
    });

    function createPlate() {
      return {
        freeRects: [{ x: MARGIN, y: MARGIN, w: USABLE + GAP, h: USABLE + GAP }],
        placements: [],
        areaMm2: 0,
      };
    }

    function tryPlaceOnPlate(plate, pt) {
      var rw = pt.w + GAP;
      var rh = pt.h + GAP;
      var bestShort = Infinity;
      var bestLong = Infinity;
      var bestNode = null;

      for (var r = 0; r < plate.freeRects.length; r++) {
        var fr = plate.freeRects[r];
        if (fr.w >= rw && fr.h >= rh) {
          var s1 = Math.min(fr.w - rw, fr.h - rh);
          var l1 = Math.max(fr.w - rw, fr.h - rh);
          if (s1 < bestShort || (s1 === bestShort && l1 < bestLong)) {
            bestShort = s1; bestLong = l1;
            bestNode = { x: fr.x, y: fr.y, w: rw, h: rh, rot: false };
          }
        }
        if (pt.w !== pt.h && fr.w >= rh && fr.h >= rw) {
          var s2 = Math.min(fr.w - rh, fr.h - rw);
          var l2 = Math.max(fr.w - rh, fr.h - rw);
          if (s2 < bestShort || (s2 === bestShort && l2 < bestLong)) {
            bestShort = s2; bestLong = l2;
            bestNode = { x: fr.x, y: fr.y, w: rh, h: rw, rot: true };
          }
        }
      }

      if (!bestNode) return false;

      var placedW = bestNode.rot ? pt.h : pt.w;
      var placedH = bestNode.rot ? pt.w : pt.h;
      plate.placements.push({
        part: pt,
        xMm: bestNode.x,
        yMm: bestNode.y,
        wMm: placedW,
        hMm: placedH,
        cxMm: bestNode.x + placedW / 2,
        cyMm: bestNode.y + placedH / 2,
        rotate90: bestNode.rot,
        accent: pt.accent,
      });
      plate.areaMm2 += placedW * placedH;

      var nextFree = [];
      for (var k = 0; k < plate.freeRects.length; k++) {
        var fr2 = plate.freeRects[k];
        if (bestNode.x >= fr2.x + fr2.w || bestNode.x + bestNode.w <= fr2.x ||
            bestNode.y >= fr2.y + fr2.h || bestNode.y + bestNode.h <= fr2.y) {
          nextFree.push(fr2);
          continue;
        }
        if (bestNode.x > fr2.x) {
          nextFree.push({ x: fr2.x, y: fr2.y, w: bestNode.x - fr2.x, h: fr2.h });
        }
        if (bestNode.x + bestNode.w < fr2.x + fr2.w) {
          nextFree.push({ x: bestNode.x + bestNode.w, y: fr2.y, w: (fr2.x + fr2.w) - (bestNode.x + bestNode.w), h: fr2.h });
        }
        if (bestNode.y > fr2.y) {
          nextFree.push({ x: fr2.x, y: fr2.y, w: fr2.w, h: bestNode.y - fr2.y });
        }
        if (bestNode.y + bestNode.h < fr2.y + fr2.h) {
          nextFree.push({ x: fr2.x, y: bestNode.y + bestNode.h, w: fr2.w, h: (fr2.y + fr2.h) - (bestNode.y + bestNode.h) });
        }
      }

      var pruned = [];
      for (var a = 0; a < nextFree.length; a++) {
        var ra = nextFree[a];
        if (ra.w < 10 || ra.h < 10) continue;
        var contained = false;
        for (var b = 0; b < nextFree.length; b++) {
          if (a === b) continue;
          var rb = nextFree[b];
          if (ra.x >= rb.x && ra.y >= rb.y && ra.x + ra.w <= rb.x + rb.w && ra.y + ra.h <= rb.y + rb.h) {
            if (ra.x > rb.x || ra.y > rb.y || ra.w < rb.w || ra.h < rb.h || b < a) {
              contained = true;
              break;
            }
          }
        }
        if (!contained) pruned.push(ra);
      }
      plate.freeRects = pruned;
      return true;
    }

    var rawPlates = [createPlate()];
    for (var i = 0; i < ordered.length; i++) {
      var pt = ordered[i];
      var placed = false;
      for (var pi = 0; pi < rawPlates.length; pi++) {
        if (tryPlaceOnPlate(rawPlates[pi], pt)) {
          placed = true;
          break;
        }
      }
      if (!placed) {
        var np = createPlate();
        if (!tryPlaceOnPlate(np, pt)) {
          // Oversized single part fallback: center directly on its own plate
          np.placements.push({
            part: pt,
            xMm: (BED - pt.w) / 2,
            yMm: (BED - pt.h) / 2,
            wMm: pt.w,
            hMm: pt.h,
            cxMm: BED / 2,
            cyMm: BED / 2,
            rotate90: false,
            accent: pt.accent,
          });
          np.areaMm2 += pt.w * pt.h;
        }
        rawPlates.push(np);
      }
    }

    var plates = rawPlates.map(function (plObj, idx) {
      var minX = Infinity, minY = Infinity, maxX = -Infinity, maxY = -Infinity;
      plObj.placements.forEach(function (pl) {
        if (pl.xMm < minX) minX = pl.xMm;
        if (pl.yMm < minY) minY = pl.yMm;
        if (pl.xMm + pl.wMm > maxX) maxX = pl.xMm + pl.wMm;
        if (pl.yMm + pl.hMm > maxY) maxY = pl.yMm + pl.hMm;
      });
      if (plObj.placements.length) {
        var shiftX = (BED - (maxX - minX)) / 2 - minX;
        var shiftY = (BED - (maxY - minY)) / 2 - minY;
        plObj.placements.forEach(function (pl) {
          pl.xMm += shiftX;
          pl.yMm += shiftY;
          pl.cxMm += shiftX;
          pl.cyMm += shiftY;
        });
      }
      return {
        plateNum: idx + 1,
        placements: plObj.placements,
        partCount: plObj.placements.length,
        areaPct: Math.min(100, Math.round((plObj.areaMm2 / (USABLE * USABLE)) * 100)),
      };
    });

    return {
      plates: plates,
      plateCount: plates.length,
      partCount: flatParts.length,
      areaPct: plates[0] ? plates[0].areaPct : 0,
    };
  }

  function ensureQcBedViewer() {
    var canvas = document.getElementById('qcBed3DCanvas');
    var ViewerCtor = window.AdosiaSTLViewer || window.STLViewer;
    if (!canvas || !ViewerCtor) return null;
    if (!qcBedViewer) {
      qcBedViewer = new ViewerCtor(canvas);
      qcBedViewer.setColorScheme('#27272a', '#f97316', 'split_parts');
      qcBedViewer.yaw = 0.68;
      qcBedViewer.pitch = 0.58;
      qcBedViewer.zoom = 0.86;
      qcBedViewer.spinning = true;
      qcBedViewer.onSpinChange = function (isSpinning) {
        var spBtn = document.getElementById('btnQcBedSpin');
        if (spBtn) spBtn.classList.toggle('active', !!isSpinning);
      };
      if (typeof ResizeObserver !== 'undefined') {
        var wrapEl = document.getElementById('qcBedCanvas');
        if (wrapEl) {
          new ResizeObserver(function () {
            if (qcBedViewer) qcBedViewer.render();
          }).observe(wrapEl);
        }
      }
      qcBedViewer.render();
    }
    return qcBedViewer;
  }

  (function wireQcBedToolbar() {
    var b3d = document.getElementById('btnQcBed3DView');
    var bTop = document.getElementById('btnQcBedTopView');
    var bSpin = document.getElementById('btnQcBedSpin');
    var bReset = document.getElementById('btnQcBedReset');
    if (b3d) {
      b3d.addEventListener('click', function () {
        var v = ensureQcBedViewer();
        if (!v) return;
        v.setTopView(false);
        b3d.classList.add('active');
        if (bTop) bTop.classList.remove('active');
      });
    }
    if (bTop) {
      bTop.addEventListener('click', function () {
        var v = ensureQcBedViewer();
        if (!v) return;
        v.setTopView(true);
        bTop.classList.add('active');
        if (b3d) b3d.classList.remove('active');
      });
    }
    if (bSpin) {
      bSpin.addEventListener('click', function () {
        var v = ensureQcBedViewer();
        if (!v) return;
        v.setSpinning(!v.spinning);
      });
    }
    if (bReset) {
      bReset.addEventListener('click', function () {
        var v = ensureQcBedViewer();
        if (!v) return;
        v.setTopView(false);
        v.setSpinning(true);
        if (b3d) b3d.classList.add('active');
        if (bTop) bTop.classList.remove('active');
      });
    }
  })();

  async function loadParsedStlCached(url) {
    var ViewerCtor = window.AdosiaSTLViewer || window.STLViewer;
    if (!url || !ViewerCtor || !ViewerCtor.parseRawSTL) return null;
    if (qcStlRawCache[url]) return qcStlRawCache[url];
    var resp = await fetch(url);
    if (!resp.ok) return null;
    var buf = await resp.arrayBuffer();
    var parsed = ViewerCtor.parseRawSTL(buf);
    qcStlRawCache[url] = parsed;
    return parsed;
  }

  async function syncTestBed3DViewer(plateObj) {
    var viewer = ensureQcBedViewer();
    var loadPill = document.getElementById('qcBedLoadingPill');
    var seq = ++qcBedRenderSeq;
    if (!viewer) return;
    if (!plateObj || !plateObj.placements || !plateObj.placements.length) {
      if (loadPill) loadPill.style.display = 'none';
      viewer.clearMesh();
      return;
    }

    var uniqueUrls = [];
    plateObj.placements.forEach(function (pl) {
      var u = pl.part && pl.part.stl_url;
      if (u && uniqueUrls.indexOf(u) === -1) uniqueUrls.push(u);
    });
    var needFetch = uniqueUrls.some(function (u) { return !qcStlRawCache[u]; });
    if (loadPill && needFetch) {
      loadPill.textContent = 'Loading ' + plateObj.placements.length + ' 3D part' + (plateObj.placements.length === 1 ? '' : 's') + '...';
      loadPill.style.display = 'inline-block';
    }

    try {
      await Promise.all(uniqueUrls.map(function (u) {
        return loadParsedStlCached(u).catch(function () { return null; });
      }));
      if (seq !== qcBedRenderSeq) return;
      var ready = [];
      plateObj.placements.forEach(function (pl) {
        var u = pl.part && pl.part.stl_url;
        var raw = u ? qcStlRawCache[u] : null;
        if (raw) {
          ready.push({
            raw: raw,
            cxMm: pl.cxMm,
            cyMm: pl.cyMm,
            rotate90: pl.rotate90,
            accent: pl.accent,
          });
        }
      });
      if (ready.length) {
        viewer.loadFixedBedParts(ready, 220, viewer.meshInfo !== null);
      } else {
        viewer.clearMesh();
      }
    } finally {
      if (seq === qcBedRenderSeq && loadPill) {
        loadPill.style.display = 'none';
      }
    }
  }

  function renderTestBedChips() {
    var wrap = document.getElementById('testBedChips');
    var dlBtn = document.getElementById('btnDownloadTestPlateZip');
    var dlLbl = document.getElementById('btnDownloadTestPlateLbl');
    var hint = document.getElementById('testBedHint');
    var emptyEl = document.getElementById('qcBedEmptyState');
    var bountyBadge = document.getElementById('qcBedBountyBadge');
    var clearBtn = document.getElementById('btnClearTestBed');
    var telArea = document.getElementById('qcTelArea');
    var telAreaFill = document.getElementById('qcTelAreaFill');
    var telGrams = document.getElementById('qcTelGrams');
    var telHours = document.getElementById('qcTelHours');
    var submitBtn = document.getElementById('btnSubmitTestProof');
    var switcherEl = document.getElementById('qcPlateSwitcher');
    var bezelEl = document.getElementById('qcBedFrontBezel');

    var count = testBedItems.length;
    var rateAda = (window._bountyPerPrintAda > 0) ? window._bountyPerPrintAda : 5;
    var maxAda = Math.round(count * rateAda * 100) / 100;
    if (bountyBadge) bountyBadge.textContent = '+' + maxAda + ' ADA';
    if (clearBtn) clearBtn.style.display = count > 0 ? 'inline-block' : 'none';
    if (submitBtn) submitBtn.textContent = 'Submit Photo Proof (+' + Math.max(rateAda, maxAda) + ' ADA)';

    var totGrams = testBedItems.reduce(function (acc, x) { return acc + Number(x.filament_grams || 18); }, 0);
    var totHours = testBedItems.reduce(function (acc, x) { return acc + Number(x.print_hours || 0.8); }, 0);
    var packed = packMultiBed220(testBedItems);
    if (qcActivePlateIdx >= packed.plates.length) {
      qcActivePlateIdx = Math.max(0, packed.plates.length - 1);
    }
    var activePlate = packed.plates[qcActivePlateIdx] || null;

    if (switcherEl) {
      if (packed.plateCount > 1) {
        switcherEl.style.display = 'flex';
        switcherEl.innerHTML = packed.plates.map(function (pl, idx) {
          var isAct = idx === qcActivePlateIdx;
          return '<button type="button" class="qc-plate-tab' + (isAct ? ' active' : '') + '" data-qc-plate-idx="' + idx + '" role="tab" aria-selected="' + (isAct ? 'true' : 'false') + '">' +
            'Plate ' + pl.plateNum + ' <small>(' + pl.partCount + 'p &middot; ' + pl.areaPct + '%)</small>' +
          '</button>';
        }).join('');
        switcherEl.querySelectorAll('[data-qc-plate-idx]').forEach(function (tabBtn) {
          tabBtn.addEventListener('click', function () {
            var nextIdx = parseInt(tabBtn.dataset.qcPlateIdx, 10);
            if (!isNaN(nextIdx) && nextIdx !== qcActivePlateIdx) {
              qcActivePlateIdx = nextIdx;
              renderTestBedChips();
            }
          });
        });
      } else {
        switcherEl.style.display = 'none';
        switcherEl.innerHTML = '';
      }
    }

    if (bezelEl) {
      if (packed.plateCount > 1) {
        bezelEl.textContent = 'PLATE ' + (qcActivePlateIdx + 1) + ' OF ' + packed.plateCount + ' \u00b7 220 \u00d7 220 mm PEI \u00b7 DRAG TO ORBIT';
      } else {
        bezelEl.textContent = 'PLATE 1 OF 1 \u00b7 220 \u00d7 220 mm PEI \u00b7 DRAG TO ORBIT';
      }
    }

    var activeAreaPct = activePlate ? activePlate.areaPct : 0;
    if (telArea) telArea.textContent = activeAreaPct + '%';
    if (telAreaFill) telAreaFill.style.width = activeAreaPct + '%';
    if (telGrams) telGrams.textContent = Math.round(totGrams) + ' g';
    if (telHours) telHours.textContent = totHours.toFixed(1) + ' hrs';
    if (emptyEl) emptyEl.style.display = count ? 'none' : 'flex';

    // Render real 3D STL meshes for the active plate onto the live WebGL 220x220 mm PEI build plate
    syncTestBed3DViewer(activePlate);

    if (!wrap) return;
    if (!count) {
      wrap.innerHTML = '';
      if (dlBtn) dlBtn.disabled = true;
      if (dlLbl) dlLbl.textContent = 'Download Test Plate .ZIP';
      if (hint) hint.textContent = 'Pack parts onto one 220 \u00d7 220 mm plate (or select 1 multi-plate kit solo), preview in 3D, and download your verified .ZIP.';
      return;
    }
    wrap.innerHTML = testBedItems.map(function (it, idx) {
      var pc = (it.plate_parts && it.plate_parts.length) ? it.plate_parts.length : 1;
      return '<span class="test-bed-chip">' +
        escapeHtml(it.name || it.label) + (pc > 1 ? ' <small style="opacity:0.65">(' + pc + 'p)</small>' : '') +
        '<button type="button" data-rm-testbed="' + idx + '" aria-label="Remove">&times;</button>' +
      '</span>';
    }).join('');
    wrap.querySelectorAll('[data-rm-testbed]').forEach(function (btn) {
      btn.addEventListener('click', function () {
        var i = parseInt(btn.dataset.rmTestbed, 10);
        if (!isNaN(i)) {
          testBedItems.splice(i, 1);
          renderTestBedChips();
          renderOpQcPickerList();
        }
      });
    });
    if (dlBtn) dlBtn.disabled = false;
    if (dlLbl) {
      dlLbl.textContent = packed.plateCount > 1
        ? ('Download Kit .ZIP (' + packed.plateCount + ' Plates)')
        : 'Download Test Plate .ZIP';
    }
    if (hint) {
      if (packed.plateCount > 1) {
        hint.textContent = packed.partCount + ' STLs across ' + packed.plateCount + ' plates (use Plate tabs above to inspect each bed in 3D). Upload your finished print photo below (+' + maxAda + ' ADA).';
      } else {
        hint.textContent = count + ' ' + (count === 1 ? 'design' : 'designs') + ' (' + packed.partCount + ' ' + (packed.partCount === 1 ? 'STL' : 'STLs') + ') on one 220 \u00d7 220 mm bed (' + activeAreaPct + '% area). One photo verifies all (+' + maxAda + ' ADA).';
      }
    }
  }

  var btnClearBed = document.getElementById('btnClearTestBed');
  if (btnClearBed) {
    btnClearBed.addEventListener('click', function () {
      testBedItems = [];
      qcActivePlateIdx = 0;
      renderTestBedChips();
      renderOpQcPickerList();
    });
  }

  var btnQcQuickFill = document.getElementById('btnQcQuickFill');
  if (btnQcQuickFill) {
    btnQcQuickFill.addEventListener('click', function () {
      if (!opQcLastResults.length) {
        toast('Catalog is still loading...', 'err');
        return;
      }
      if (packMultiBed220(testBedItems).plateCount > 1) {
        toast('A multi-plate kit is already loaded. Clear it first to auto-fill a single 220\u00d7220 mm plate.', 'err');
        return;
      }
      var added = 0;
      for (var i = 0; i < opQcLastResults.length && testBedItems.length < 12; i++) {
        var it = opQcLastResults[i];
        if (testBedItems.some(function (x) { return x.key === it.design_key; })) continue;
        var candidate = makeTestBedItem(it);
        var check = packMultiBed220(testBedItems.concat([candidate]));
        if (check.plateCount > 1) continue;
        testBedItems.push(candidate);
        var hid = document.getElementById('opQcDesignSelect');
        if (hid) hid.value = it.design_key;
        added++;
        var pl0 = check.plates[0];
        if (pl0 && pl0.areaPct >= 72) break;
      }
      renderTestBedChips();
      renderOpQcPickerList();
      if (added > 0) {
        toast('Packed ' + added + ' design' + (added === 1 ? '' : 's') + ' onto your single 220\u00d7220 mm build plate!', 'ok');
      } else {
        toast('No additional visible designs fit in the remaining space on this 220\u00d7220 mm plate.', 'err');
      }
    });
  }

  var opQcPickerTimer = null;
  var opQcLastResults = [];

  async function refreshOpQcCatalogPicker() {
    var listEl = document.getElementById('opQcSearchResults');
    var metaEl = document.getElementById('opQcMatchMeta');
    if (!listEl) return;
    var qVal = (document.getElementById('opQcSearchInput') && document.getElementById('opQcSearchInput').value.trim()) || '';
    var catVal = (document.getElementById('opQcCatFilter') && document.getElementById('opQcCatFilter').value) || 'all';
    var typeVal = (document.getElementById('opQcTypeFilter') && document.getElementById('opQcTypeFilter').value) || 'all';
    try {
      var qs = new URLSearchParams({ q: qVal, category: catVal, type: typeVal, limit: '40' });
      var data = await api('/api/catalog/search-index?' + qs.toString());
      opQcLastResults = data.items || [];
      if (metaEl) {
        metaEl.textContent = 'Showing ' + opQcLastResults.length + ' of ' + Number(data.total_matching || 0).toLocaleString() + ' matching (' + Number(data.total_catalog || 0).toLocaleString() + ' total designs)';
      }
      renderOpQcPickerList();
      renderTestBedChips();
    } catch (err) {
      listEl.innerHTML = '<div class="catalog-picker-empty">Failed to load catalog: ' + escapeHtml(err.message) + '</div>';
    }
  }

  function renderOpQcPickerList() {
    var listEl = document.getElementById('opQcSearchResults');
    if (!listEl) return;
    if (!opQcLastResults.length) {
      listEl.innerHTML = '<div class="catalog-picker-empty">No matching designs found. Try a broader search or switch categories.</div>';
      return;
    }
    var curPacked = packMultiBed220(testBedItems);
    var curIsMulti = curPacked.plateCount > 1;
    listEl.innerHTML = opQcLastResults.map(function (it, rIdx) {
      var onBed = testBedItems.some(function (x) { return x.key === it.design_key; });
      var cand = makeTestBedItem(it);
      var soloPlates = it.item_type === 'kit' ? packMultiBed220([cand]).plateCount : 1;
      var tClass = it.item_type === 'kit' ? 'kit' : '';
      var tLbl = it.item_type === 'kit'
        ? ('KIT \u00b7 ' + (it.total_pieces || it.part_count || 1) + 'p' + (soloPlates > 1 ? (' \u00b7 ' + soloPlates + ' plates') : ''))
        : 'PART';
      var dimsLbl = Math.round(it.size_x_mm || 45) + '\u00d7' + Math.round(it.size_y_mm || 45) + 'mm';
      var gramsLbl = Math.round(it.filament_grams || 18) + 'g';
      var thumb = it.thumb_url ? ('<img src="' + escapeHtml(it.thumb_url) + '" alt="" loading="lazy" />') : '';

      var canAdd = true;
      var blockLabel = '';
      var blockTip = '';
      if (!onBed) {
        if (curIsMulti) {
          canAdd = false;
          blockLabel = '1 Kit Max';
          blockTip = 'Only one multi-plate kit can be tested at a time - remove the current kit first';
        } else if (soloPlates > 1 && testBedItems.length > 0) {
          canAdd = false;
          blockLabel = 'Solo Kit';
          blockTip = 'Multi-plate kits are tested one at a time - clear your current plate first';
        } else if (soloPlates === 1 && testBedItems.length > 0) {
          var testPack = packMultiBed220(testBedItems.concat([cand]));
          if (testPack.plateCount > 1) {
            canAdd = false;
            blockLabel = 'Bed Full';
            blockTip = 'Not enough free space left on this 220x220 mm plate';
          }
        }
      }

      var btnHtml;
      if (onBed) {
        btnHtml = '<button type="button" class="btn btn-secondary btn-xs" data-qc-idx="' + rIdx + '">&#10003; Added</button>';
      } else if (canAdd) {
        btnHtml = '<button type="button" class="btn btn-cta btn-xs" data-qc-idx="' + rIdx + '">+ Add</button>';
      } else {
        btnHtml = '<button type="button" class="btn btn-xs btn-wont-fit" data-qc-idx="' + rIdx + '" title="' + escapeHtml(blockTip) + '">' + escapeHtml(blockLabel) + '</button>';
      }

      return '<div class="catalog-picker-row' + (onBed ? ' is-added' : (!canAdd ? ' is-no-fit' : '')) + '">' +
        '<div class="catalog-picker-thumb">' + thumb + '</div>' +
        '<div class="catalog-picker-info">' +
          '<div class="catalog-picker-name" title="' + escapeHtml(it.name) + '">' + escapeHtml(it.name) + '</div>' +
          '<div class="catalog-picker-sub"><span class="catalog-picker-type ' + tClass + '">' + escapeHtml(tLbl) + '</span><span class="num">' + escapeHtml(dimsLbl) + ' &middot; ' + escapeHtml(gramsLbl) + '</span><span>' + escapeHtml(it.category || '') + '</span></div>' +
        '</div>' +
        btnHtml +
      '</div>';
    }).join('');

    listEl.querySelectorAll('[data-qc-idx]').forEach(function (btn) {
      btn.addEventListener('click', function () {
        var it = opQcLastResults[parseInt(btn.dataset.qcIdx, 10)];
        if (!it) return;
        var k = it.design_key;
        var idx = testBedItems.findIndex(function (x) { return x.key === k; });
        if (idx >= 0) {
          testBedItems.splice(idx, 1);
        } else {
          var candidate = makeTestBedItem(it);
          var soloPl = packMultiBed220([candidate]).plateCount;
          var curPl = packMultiBed220(testBedItems).plateCount;
          if (curPl > 1) {
            toast('Only one multi-plate kit can be tested at a time. Remove the current kit first.', 'err');
            return;
          }
          if (soloPl > 1 && testBedItems.length > 0) {
            toast('Multi-plate kits are tested solo - clear your current plate first.', 'err');
            return;
          }
          if (soloPl === 1 && testBedItems.length > 0) {
            var check = packMultiBed220(testBedItems.concat([candidate]));
            if (check.plateCount > 1) {
              toast('Not enough space left on this 220\u00d7220 mm plate. Remove an item or pick a smaller design.', 'err');
              return;
            }
          }
          if (testBedItems.length >= 25) {
            toast('Maximum 25 designs per test-print batch.', 'err');
            return;
          }
          testBedItems.push(candidate);
          var hid = document.getElementById('opQcDesignSelect');
          if (hid) hid.value = k;
        }
        renderTestBedChips();
        renderOpQcPickerList();
      });
    });
  }

  ['opQcSearchInput', 'opQcCatFilter', 'opQcTypeFilter'].forEach(function (elId) {
    var el = document.getElementById(elId);
    if (!el) return;
    var evt = elId === 'opQcSearchInput' ? 'input' : 'change';
    el.addEventListener(evt, function () {
      clearTimeout(opQcPickerTimer);
      opQcPickerTimer = setTimeout(refreshOpQcCatalogPicker, elId === 'opQcSearchInput' ? 160 : 0);
    });
  });

  async function downloadZipFromPost(url, payload, fallbackName) {
    var headers = { 'Content-Type': 'application/json' };
    var tok = localStorage.getItem('adosia_operator_token') || '';
    if (tok) headers['X-Operator-Token'] = tok;
    var resp = await fetch(url, { method: 'POST', headers: headers, body: JSON.stringify(payload) });
    if (!resp.ok) {
      var errJ = await resp.json().catch(function () { return {}; });
      throw new Error(errJ.error || ('HTTP ' + resp.status));
    }
    var meta = {
      session_id: resp.headers.get('X-Test-Plate-Session-Id') || '',
      challenge_nonce: resp.headers.get('X-Test-Plate-Nonce') || '',
      min_wait_minutes: parseFloat(resp.headers.get('X-Test-Plate-Min-Wait-Min') || '0'),
      est_print_minutes: parseFloat(resp.headers.get('X-Test-Plate-Est-Min') || '0'),
    };
    var blob = await resp.blob();
    var dlUrl = URL.createObjectURL(blob);
    var a = document.createElement('a');
    a.href = dlUrl;
    a.download = fallbackName;
    document.body.appendChild(a);
    a.click();
    a.remove();
    setTimeout(function () { URL.revokeObjectURL(dlUrl); }, 2000);
    return meta;
  }

  var btnDlTestPlate = document.getElementById('btnDownloadTestPlateZip');
  if (btnDlTestPlate) {
    btnDlTestPlate.addEventListener('click', async function () {
      var keys = testBedItems.length
        ? testBedItems.map(function (x) { return x.key; })
        : (getOperatorQcTargetKey() ? [getOperatorQcTargetKey()] : []);
      if (!keys.length) {
        toast('Select a catalog design first.', 'err');
        return;
      }
      btnDlTestPlate.disabled = true;
      try {
        var meta = await downloadZipFromPost('/api/bounty-pool/batch-stl-bundle', { design_keys: keys }, 'adosia-test-plate-' + keys.length + '-items.zip');
        if (meta && meta.session_id) {
          activePlateSessionId = meta.session_id;
          toast('Downloaded plate ZIP! Write code ' + meta.challenge_nonce + ' on paper next to your finished print on the bed.', 'ok');
        } else {
          toast('Downloaded combined test plate ZIP (' + keys.length + ' item' + (keys.length > 1 ? 's' : '') + ').', 'ok');
        }
        await loadBountyPool();
      } catch (e) { toast(e.message, 'err'); }
      finally { btnDlTestPlate.disabled = false; }
    });
  }

  var evSubmitForm = document.getElementById('evidenceSubmitForm');
  if (evSubmitForm) {
    evSubmitForm.addEventListener('submit', async function (ev) {
      ev.preventDefault();
      var activeSess = activePlateSessions.find(function (s) { return s.session_id === activePlateSessionId; }) || activePlateSessions[0];
      if (!activeSess) {
        toast('Step 1 required: Download your Test Plate .ZIP first to receive your unique verification code.', 'err');
        return;
      }
      var keys = (activeSess.design_keys && activeSess.design_keys.length)
        ? activeSess.design_keys
        : (testBedItems.length ? testBedItems.map(function (x) { return x.key; }) : []);
      if (!keys.length) {
        toast('Select a catalog design or download a Test Plate .ZIP first.', 'err');
        return;
      }
      if (!evPhotoDataUrl) {
        toast('Please upload a photo of your completed test print bed showing code ' + activeSess.challenge_nonce + '.', 'err');
        return;
      }
      try {
        var res = await api('/api/bounty-pool/submit-evidence', {
          method: 'POST',
          headers: { 'Content-Type': 'application/json' },
          body: JSON.stringify({
            plate_session_id: activeSess.session_id,
            design_keys: keys,
            design_key: keys[0],
            material_used: document.getElementById('evMaterial').value || 'PETG',
            print_score: parseInt(document.getElementById('btPrintScore').value, 10) || 5,
            fit_score: parseInt(document.getElementById('btFitScore').value, 10) || 5,
            notes: document.getElementById('btNotes').value.trim(),
            evidence_base64: evPhotoDataUrl,
          }),
        });
        var rw = Number(res.total_reward_ada != null ? res.total_reward_ada : ((res.claim && res.claim.reward_ada) || 0));
        var cnt = Number(res.verified_count || 1);
        if (res.pending_review) {
          toast('Submitted ' + cnt + ' item(s) with code ' + activeSess.challenge_nonce + '! Queued in 48h challenge escrow (+' + rw + ' ADA pending).', 'ok');
        } else {
          toast(
            rw > 0
              ? ('Verified ' + cnt + ' item(s) on bed! Earned +' + rw + ' ADA (ready to claim).')
              : ('Verified ' + cnt + ' item(s) on bed!'),
            'ok'
          );
        }
        evSubmitForm.reset();
        evPhotoDataUrl = '';
        testBedItems = [];
        activePlateSessionId = '';
        renderTestBedChips();
        var wrap = document.getElementById('evPhotoPreviewWrap');
        if (wrap) wrap.style.display = 'none';
        await loadBountyPool();
        await loadCatalog({ force: true });
      } catch (e) { toast(e.message, 'err'); }
    });
  }

  var btnClaimAda = document.getElementById('btnClaimEarnedAda');
  if (btnClaimAda) {
    btnClaimAda.addEventListener('click', async function () {
      var dest = document.getElementById('bpClaimDest').value || 'wallet';
      var addr = (document.getElementById('bpClaimAddr').value || '').trim();
      var resBox = document.getElementById('bpClaimResult');
      try {
        var res = await api('/api/bounty-pool/claim', {
          method: 'POST',
          headers: { 'Content-Type': 'application/json' },
          body: JSON.stringify({ destination: dest, claim_address: addr }),
        });
        var destLabel = dest === 'account_bond'
          ? 'applied directly to your Account ADA Bond'
          : (dest === 'royalty_gas' ? 'applied directly to your Wallet B Royalty Gas' : 'signed for Cardano wallet payout');
        toast('Claimed ' + res.claimed_ada + ' ADA (' + destLabel + ')!', 'ok');
        if (resBox) {
          resBox.className = 'hw-status show ok';
          resBox.textContent = 'Claimed ' + res.claimed_ada + ' ADA (' + destLabel + '). Oracle Ed25519 Voucher Sig: ' + (res.oracle_signature_hex || '').slice(0, 32) + '...';
        }
        await loadBountyPool();
        await loadPrinters();
      } catch (e) {
        toast(e.message, 'err');
        if (resBox) {
          resBox.className = 'hw-status show err';
          resBox.textContent = e.message;
        }
      }
    });
  }

  var btnFlagDef = document.getElementById('btnFlagCadDefect');
  if (btnFlagDef) {
    btnFlagDef.addEventListener('click', function () {
      var f = document.getElementById('cadDefectForm');
      if (f) f.style.display = f.style.display === 'none' ? 'block' : 'none';
    });
  }
  var btnCancelDef = document.getElementById('btnCancelCadDefect');
  if (btnCancelDef) {
    btnCancelDef.addEventListener('click', function () {
      var f = document.getElementById('cadDefectForm');
      if (f) f.style.display = 'none';
    });
  }
  var cadDefForm = document.getElementById('cadDefectForm');
  if (cadDefForm) {
    cadDefForm.addEventListener('submit', async function (ev) {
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
  }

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

  // Dedicated Custom STL Upload Page (#tab-custom-stl) Drag & Drop
  var csDz = document.getElementById('customStlDropzone');
  var csInp = document.getElementById('customStlFileInput');
  var csBrowse = document.getElementById('btnCustomStlBrowse');
  var csBack = document.getElementById('btnCustomStlBackMarket');
  if (csBrowse && csInp) {
    csBrowse.addEventListener('click', function (e) {
      e.stopPropagation();
      csInp.click();
    });
  }
  if (csBack) {
    csBack.addEventListener('click', function (e) {
      e.stopPropagation();
      switchTab('marketplace');
    });
  }
  if (csDz && csInp) {
    csDz.addEventListener('click', function () { csInp.click(); });
    csDz.addEventListener('keydown', function (e) {
      if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); csInp.click(); }
    });
    csDz.addEventListener('dragover', function (e) {
      e.preventDefault();
      csDz.classList.add('dragover');
    });
    csDz.addEventListener('dragleave', function () {
      csDz.classList.remove('dragover');
    });
    csDz.addEventListener('drop', function (e) {
      e.preventDefault();
      csDz.classList.remove('dragover');
      if (e.dataTransfer.files && e.dataTransfer.files[0]) {
        uploadSTL(e.dataTransfer.files[0]);
      }
    });
    csInp.addEventListener('change', function () {
      if (csInp.files && csInp.files[0]) {
        uploadSTL(csInp.files[0]);
        csInp.value = '';
      }
    });
  }

  async function uploadSTL(file) {
    var csStatus = document.getElementById('customStlStatus');
    if (file && !String(file.name || '').toLowerCase().endsWith('.stl')) {
      toast('Please upload a valid .STL 3D model file.', 'err');
      if (csStatus) {
        csStatus.className = 'hw-status show err';
        csStatus.textContent = 'Only .STL files are supported right now.';
      }
      return;
    }
    if (csStatus) {
      csStatus.className = 'hw-status show';
      csStatus.textContent = 'Uploading & analyzing ' + file.name + '...';
    }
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
      if (csStatus) csStatus.className = 'hw-status';
      toast('Loaded ' + res.model.name + ' (' + res.model.volume_cm3 + ' cm3) - ready for USD checkout!', 'ok');
      switchTab('studio');
      await loadCatalog();
      switchTab('studio');
    } catch (e) {
      toast('STL upload failed: ' + e.message, 'err');
      if (csStatus) {
        csStatus.className = 'hw-status show err';
        csStatus.textContent = 'Upload failed: ' + e.message;
      }
    }
  }

  // ---------------------------------------------------------------------------
  // Designer Publishing Studio (Single Part & Multi-Part Kit + Pre-Flight)
  // ---------------------------------------------------------------------------

  var activeDesignerSubTab = 'publish';
  function setDesignerSubTab(tabName) {
    var next = (tabName === 'packs' || tabName === 'earnings' || tabName === 'payouts') ? tabName : 'publish';
    activeDesignerSubTab = next;
    document.querySelectorAll('.shop-subtab[data-des-tab]').forEach(function (btn) {
      var isAct = btn.dataset.desTab === next;
      btn.classList.toggle('active', isAct);
      btn.setAttribute('aria-selected', isAct ? 'true' : 'false');
    });
    document.querySelectorAll('.des-tab-pane[data-des-pane]').forEach(function (pane) {
      pane.classList.toggle('active', pane.dataset.desPane === next);
    });
  }
  document.querySelectorAll('.shop-subtab[data-des-tab]').forEach(function (btn) {
    btn.addEventListener('click', function () {
      setDesignerSubTab(btn.dataset.desTab);
    });
  });

  document.querySelectorAll('#designerModeSeg .seg-btn').forEach(function (btn) {
    btn.addEventListener('click', function () {
      state.designerMode = btn.dataset.dmode;
      document.querySelectorAll('#designerModeSeg .seg-btn').forEach(function (b) {
        b.classList.toggle('active', b === btn);
      });
      var pubBtn = document.getElementById('btnDesPublish');
      if (pubBtn) {
        pubBtn.textContent = state.designerMode === 'kit' ? 'Publish Multi-Part Kit' : 'Publish Design';
      }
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
    var cntEl = document.getElementById('desFileCount');
    if (cntEl) cntEl.textContent = state.designerFiles.length + (state.designerFiles.length === 1 ? ' file' : ' files');
    var clearBtn = document.getElementById('btnDesClearFiles');
    if (clearBtn) clearBtn.style.display = state.designerFiles.length > 0 ? 'inline-block' : 'none';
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

  var pickFilesBtn = document.getElementById('btnDesPickFiles');
  if (pickFilesBtn) {
    pickFilesBtn.addEventListener('click', function () {
      document.getElementById('desFileInput').click();
    });
  }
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
  var clearFilesBtn = document.getElementById('btnDesClearFiles');
  if (clearFilesBtn) {
    clearFilesBtn.addEventListener('click', function () {
      state.designerFiles = [];
      document.getElementById('desFileInput').value = '';
      renderDesignerPreflightList();
    });
  }
  document.getElementById('desFileInput').addEventListener('change', function (e) {
    handleDesignerFiles(e.target.files);
  });

  var desSellCb = document.getElementById('desSellDownloads');
  if (desSellCb) {
    desSellCb.addEventListener('change', function () {
      var wrap = document.getElementById('desDownloadPriceInputs');
      if (wrap) wrap.style.display = desSellCb.checked ? 'grid' : 'none';
    });
  }

  document.getElementById('designerForm').addEventListener('submit', async function (e) {
    e.preventDefault();
    if (!state.designerFiles.length) {
      toast('Attach at least one .STL file first.', 'err');
      return;
    }
    var sellDl = Boolean(document.getElementById('desSellDownloads') && document.getElementById('desSellDownloads').checked);
    var persUsd = sellDl ? (parseFloat((document.getElementById('desPersonalUsd') && document.getElementById('desPersonalUsd').value) || '0') || 0) : 0;
    var commUsd = sellDl ? (parseFloat((document.getElementById('desCommercialUsd') && document.getElementById('desCommercialUsd').value) || '0') || 0) : 0;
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
      personal_download_usd: persUsd,
      commercial_license_usd: commUsd,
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
      if (String(err.message || '').toLowerCase().indexOf('billing credit card') !== -1 || String(err.message || '').toLowerCase().indexOf('listings are paused') !== -1) {
        if (typeof setDesignerSubTab === 'function') setDesignerSubTab('payouts');
        openDesignerBillingCardForm();
      }
    }
  });

  var _desBillingState = null;
  var _desStripeObj = null;
  var _desStripeCardEl = null;
  var _desSetupIntent = null;

  function loadStripeJs() {
    if (window.Stripe) return Promise.resolve(window.Stripe);
    return new Promise(function (resolve, reject) {
      var s = document.createElement('script');
      s.src = 'https://js.stripe.com/v3/';
      s.async = true;
      s.onload = function () { resolve(window.Stripe); };
      s.onerror = function () { reject(new Error('Could not load Stripe.js')); };
      document.head.appendChild(s);
    });
  }

  function renderDesignerBilling(b) {
    _desBillingState = b || null;
    if (!b) return;
    var gateEl = document.getElementById('desBillingPublishGate');
    var badgeEl = document.getElementById('desBillingStatusBadge');
    var savedRow = document.getElementById('desBillingSavedRow');
    var btnToggle = document.getElementById('btnDesToggleCardForm');
    var btnPay = document.getElementById('btnDesPayFeesNow');
    var btnPayTop = document.getElementById('btnDesPayFeesNowTop');
    var kpiAcc = document.getElementById('desKpiFeeAccrued');
    var ledgerWrap = document.getElementById('desFeeLedgerWrap');

    var acc = Number(b.accrued_fee_usd || 0);
    var status = String(b.billing_status || (b.has_card ? 'active' : 'none'));
    var entity = b.billing_entity || 'Adosia (LoboLoco LLC)';

    if (kpiAcc) {
      kpiAcc.textContent = '$' + acc.toFixed(2);
      kpiAcc.className = 'kpi-val num ' + (acc > 0 ? 'accent' : 'green');
    }
    if (btnPay) btnPay.style.display = acc >= 0.5 ? 'inline-flex' : 'none';
    if (btnPayTop) btnPayTop.style.display = acc >= 0.5 ? 'inline-flex' : 'none';
    if (btnToggle) btnToggle.textContent = b.has_card ? 'Update Card' : 'Add Credit Card';

    if (badgeEl) {
      if (status === 'paused') {
        badgeEl.className = 'badge red';
        badgeEl.textContent = 'Listings Paused';
      } else if (status === 'past_due') {
        badgeEl.className = 'badge red';
        badgeEl.textContent = 'Past Due (' + (b.days_until_pause || 0) + 'd left)';
      } else if (b.has_card) {
        badgeEl.className = 'badge green';
        badgeEl.textContent = 'Card Active';
      } else {
        badgeEl.className = 'badge warn';
        badgeEl.textContent = 'Card Required';
      }
    }

    if (gateEl) {
      if (!b.has_card) {
        gateEl.className = 'des-billing-gate';
        gateEl.style.display = 'flex';
        gateEl.innerHTML =
          '<div><strong>Billing Credit Card Required Before Publishing</strong> - ' + escapeHtml(entity) +
          ' post-bills a 10% platform fee on non-Stripe .STL sales ($10.00 threshold or 1st of month). Add a card on file to unlock publishing.</div>' +
          '<button id="btnDesGateAddCard" class="btn btn-cta btn-sm" type="button" style="width:auto;padding:7px 14px;white-space:nowrap">Add Billing Card</button>';
        var gBtn = document.getElementById('btnDesGateAddCard');
        if (gBtn) {
          gBtn.addEventListener('click', function () {
            if (typeof setDesignerSubTab === 'function') setDesignerSubTab('payouts');
            openDesignerBillingCardForm();
          });
        }
      } else if (status === 'paused') {
        gateEl.className = 'des-billing-gate danger';
        gateEl.style.display = 'flex';
        gateEl.innerHTML =
          '<div><strong>Storefront Paused (Overdue Platform Fees: $' + acc.toFixed(2) + ')</strong> - Your .STL sales and publishing are paused pending settlement with ' + escapeHtml(entity) + '.</div>' +
          '<button id="btnDesGateResolve" class="btn btn-cta btn-sm" type="button" style="width:auto;padding:7px 14px;white-space:nowrap">Update Card / Pay Now</button>';
        var rBtn = document.getElementById('btnDesGateResolve');
        if (rBtn) {
          rBtn.addEventListener('click', function () {
            if (typeof setDesignerSubTab === 'function') setDesignerSubTab('payouts');
            openDesignerBillingCardForm();
          });
        }
      } else if (status === 'past_due') {
        gateEl.className = 'des-billing-gate danger';
        gateEl.style.display = 'flex';
        gateEl.innerHTML =
          '<div><strong>Platform Fee Payment Past Due ($' + acc.toFixed(2) + ')</strong> - Update your billing card within <strong>' + (b.days_until_pause || 0) + ' day(s)</strong> before your listings auto-pause.</div>' +
          '<button id="btnDesGateFix" class="btn btn-cta btn-sm" type="button" style="width:auto;padding:7px 14px;white-space:nowrap">Fix Billing Card</button>';
        var fBtn = document.getElementById('btnDesGateFix');
        if (fBtn) {
          fBtn.addEventListener('click', function () {
            if (typeof setDesignerSubTab === 'function') setDesignerSubTab('payouts');
            openDesignerBillingCardForm();
          });
        }
      } else {
        gateEl.style.display = 'none';
      }
    }

    if (savedRow) {
      if (b.has_card) {
        savedRow.style.display = 'flex';
        savedRow.className = 'des-billing-saved' + (status === 'past_due' || status === 'paused' ? ' warn' : '');
        var termsDate = b.terms_accepted_at ? new Date(b.terms_accepted_at * 1000).toLocaleDateString() : 'Active';
        savedRow.innerHTML =
          '<div>' +
            '<strong>' + escapeHtml(b.card_summary || 'Card on file') + '</strong>' +
            '<div style="font-size:0.73rem;color:var(--text-3);margin-top:2px">Authorized for ' + escapeHtml(entity) + ' off-session billing on ' + escapeHtml(termsDate) + '</div>' +
          '</div>' +
          '<div style="text-align:right;font-size:0.76rem">' +
            '<div>Accrued Balance: <strong class="num">$' + acc.toFixed(2) + '</strong> / $' + Number(b.threshold_usd || 10).toFixed(2) + ' auto-bill</div>' +
            '<div style="color:var(--text-3)">Stripe Auto-Collected: $' + Number(b.collected_at_checkout_usd || 0).toFixed(2) + ' &middot; Post-Billed Paid: $' + Number(b.billed_paid_usd || 0).toFixed(2) + '</div>' +
          '</div>';
      } else {
        savedRow.style.display = 'none';
      }
    }

    if (ledgerWrap) {
      var ledger = b.ledger || [];
      var invoices = b.invoices || [];
      if (!ledger.length && !invoices.length) {
        ledgerWrap.innerHTML =
          '<div class="des-ledger-section-title">Platform Fee Audit Ledger (' + escapeHtml(entity) + ' - 10% .STL Fee)</div>' +
          '<div style="color:var(--text-3);font-size:0.8rem">No .STL platform fee entries recorded yet. Every .STL sale logs its original transaction/invoice reference here for transparent billing and dispute protection.</div>';
      } else {
        var lHtml = '<div class="des-ledger-section-title">Platform Fee Audit Ledger (' + escapeHtml(entity) + ' - 10% .STL Fee)</div>';
        lHtml += ledger.map(function (r) {
          var st = String(r.billing_status || 'accrued');
          var pillCls = st === 'paid' || st === 'collected_at_checkout' ? 'green' : (st === 'failed' ? 'red' : 'warn');
          var pillTxt = st === 'collected_at_checkout' ? 'Collected via Stripe' : (st === 'paid' ? 'Billed & Paid' : (st === 'failed' ? 'Billing Failed' : 'Accrued'));
          var origRef = r.original_payment_ref || r.original_invoice_ref || r.license_id;
          return (
            '<div class="des-ledger-row">' +
              '<div>' +
                '<strong>' + escapeHtml(r.item_name || r.design_key) + '</strong>' +
                ' <span style="font-size:0.72rem;color:var(--text-3)">(' + escapeHtml(r.designer_handle || '') + ')</span>' +
                '<div class="mono" style="font-size:0.7rem;color:var(--text-3);margin-top:2px">Tx Ref: ' + escapeHtml(origRef) + ' &middot; Rail: ' + escapeHtml(r.payment_rail || '') + '</div>' +
              '</div>' +
              '<div style="text-align:right">' +
                '<span class="badge ' + pillCls + '">' + pillTxt + '</span>' +
                '<div class="num" style="font-size:0.75rem;margin-top:3px">Fee: <strong>$' + Number(r.fee_usd || 0).toFixed(2) + '</strong> <span style="color:var(--text-3)">(10% of $' + Number(r.gross_usd || 0).toFixed(2) + ')</span></div>' +
              '</div>' +
            '</div>'
          );
        }).join('');
        if (invoices.length) {
          lHtml += '<div class="des-ledger-section-title" style="margin-top:16px">Billing Invoices (' + escapeHtml(entity) + ')</div>';
          lHtml += invoices.map(function (inv) {
            var ok = inv.status === 'paid';
            return (
              '<div class="des-ledger-row">' +
                '<div>' +
                  '<strong class="mono">' + escapeHtml(inv.invoice_id) + '</strong> &middot; ' + escapeHtml(inv.card_summary || '') +
                  '<div style="font-size:0.72rem;color:var(--text-3);margin-top:2px">' + (inv.line_count || 0) + ' sale(s) &middot; Trigger: ' + escapeHtml(inv.trigger_reason || '') +
                  (inv.stripe_payment_intent_id ? (' &middot; PI: ' + escapeHtml(inv.stripe_payment_intent_id)) : '') +
                  (inv.failure_reason ? (' &middot; ' + escapeHtml(inv.failure_reason)) : '') + '</div>' +
                '</div>' +
                '<div style="text-align:right">' +
                  '<span class="badge ' + (ok ? 'green' : 'red') + '">' + (ok ? 'Paid' : 'Failed') + '</span>' +
                  '<div class="num" style="font-size:0.8rem;font-weight:700;margin-top:3px">$' + Number(inv.amount_usd || 0).toFixed(2) + '</div>' +
                '</div>' +
              '</div>'
            );
          }).join('');
        }
        ledgerWrap.innerHTML = lHtml;
      }
    }
  }

  async function openDesignerBillingCardForm() {
    var form = document.getElementById('desBillingCardForm');
    if (!form) return;
    form.style.display = 'block';
    var modeNote = document.getElementById('desBillingModeNote');
    var stripeWrap = document.getElementById('desStripeCardMountWrap');
    var sbWrap = document.getElementById('desSandboxCardFields');
    if (modeNote) modeNote.textContent = 'Preparing secure card authorization with Adosia (LoboLoco LLC)...';
    try {
      var si = await api('/api/designer/billing/setup-intent', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: '{}',
      });
      _desSetupIntent = si;
      if (!si.sandbox && si.publishable_key && si.client_secret) {
        if (sbWrap) sbWrap.style.display = 'none';
        if (stripeWrap) stripeWrap.style.display = 'block';
        if (modeNote) modeNote.textContent = 'Live Stripe Card Vault - Your card is vaulted directly by Stripe for off-session 10% platform fee billing. Adosia never stores raw card numbers.';
        var StripeFn = await loadStripeJs();
        if (!_desStripeObj) _desStripeObj = StripeFn(si.publishable_key);
        if (!_desStripeCardEl) {
          var elements = _desStripeObj.elements();
          _desStripeCardEl = elements.create('card', {
            style: { base: { color: '#e2e8f0', fontSize: '15px', '::placeholder': { color: '#94a3b8' } } },
          });
          _desStripeCardEl.mount('#desStripeCardElement');
        }
      } else {
        if (stripeWrap) stripeWrap.style.display = 'none';
        if (sbWrap) sbWrap.style.display = 'grid';
        if (modeNote) modeNote.textContent = 'Staging / Testnet Billing Card Setup - Authorizes a test billing card on file for LoboLoco LLC off-session post-billing (switches automatically to live Stripe Elements when STRIPE_SECRET_KEY & STRIPE_PUBLISHABLE_KEY are set).';
      }
    } catch (err) {
      if (modeNote) modeNote.textContent = 'Error initializing card setup: ' + err.message;
    }
  }

  var btnToggleCard = document.getElementById('btnDesToggleCardForm');
  if (btnToggleCard) {
    btnToggleCard.addEventListener('click', function () {
      var form = document.getElementById('desBillingCardForm');
      if (form && form.style.display === 'block') {
        form.style.display = 'none';
      } else {
        openDesignerBillingCardForm();
      }
    });
  }
  var btnCancelCard = document.getElementById('btnDesCancelCardForm');
  if (btnCancelCard) {
    btnCancelCard.addEventListener('click', function () {
      var form = document.getElementById('desBillingCardForm');
      if (form) form.style.display = 'none';
    });
  }
  var desBillingCardFormEl = document.getElementById('desBillingCardForm');
  if (desBillingCardFormEl) {
    desBillingCardFormEl.addEventListener('submit', async function (e) {
      e.preventDefault();
      var chk = document.getElementById('desBillingTermsChk');
      if (!chk || !chk.checked) {
        toast('Please check the authorization box to save your billing card.', 'err');
        return;
      }
      var btnSave = document.getElementById('btnDesSaveBillingCard');
      if (btnSave) { btnSave.disabled = true; btnSave.textContent = 'Authorizing...'; }
      try {
        var payload = {
          terms_accepted: true,
          customer_id: (_desSetupIntent && _desSetupIntent.customer_id) || '',
        };
        if (_desSetupIntent && !_desSetupIntent.sandbox && _desStripeObj && _desStripeCardEl) {
          var resSi = await _desStripeObj.confirmCardSetup(_desSetupIntent.client_secret, {
            payment_method: { card: _desStripeCardEl },
          });
          if (resSi.error) throw new Error(resSi.error.message || 'Stripe card authorization failed.');
          payload.payment_method_id = resSi.setupIntent && resSi.setupIntent.payment_method;
        } else {
          payload.card_brand = (document.getElementById('desCardBrand') && document.getElementById('desCardBrand').value) || 'visa';
          payload.card_last4 = (document.getElementById('desCardLast4') && document.getElementById('desCardLast4').value.trim()) || '4242';
          payload.card_exp = (document.getElementById('desCardExp') && document.getElementById('desCardExp').value.trim()) || '12/29';
        }
        var saved = await api('/api/designer/billing/confirm-card', {
          method: 'POST',
          headers: { 'Content-Type': 'application/json' },
          body: JSON.stringify(payload),
        });
        desBillingCardFormEl.style.display = 'none';
        renderDesignerBilling(saved.billing);
        toast('Billing card saved for Adosia (LoboLoco LLC) - publishing unlocked!', 'ok');
        loadDesignerPayouts();
      } catch (err) {
        toast(err.message, 'err');
      } finally {
        if (btnSave) { btnSave.disabled = false; btnSave.textContent = 'Save Billing Card'; }
      }
    });
  }

  async function handleDesignerPayFeesNow() {
    try {
      var res = await api('/api/designer/billing/pay-now', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: '{}',
      });
      if (res.billing) renderDesignerBilling(res.billing);
      toast('Accrued platform fees paid to Adosia (LoboLoco LLC)!', 'ok');
      loadDesignerEarnings();
    } catch (err) {
      toast(err.message, 'err');
    }
  }
  var btnPayFees1 = document.getElementById('btnDesPayFeesNow');
  if (btnPayFees1) btnPayFees1.addEventListener('click', handleDesignerPayFeesNow);
  var btnPayFees2 = document.getElementById('btnDesPayFeesNowTop');
  if (btnPayFees2) btnPayFees2.addEventListener('click', handleDesignerPayFeesNow);

  async function loadDesignerPayouts() {
    if (!state.authUser) return;
    try {
      var res = await api('/api/designer/payouts');
      var p = res.payouts || {};
      var bInfo = res.billing || null;
      if (bInfo) renderDesignerBilling(bInfo);
      var cAddrEl = document.getElementById('desPayoutCardanoAddr');
      var desAddrEl = document.getElementById('desAddress');
      var stEl = document.getElementById('desStripeId');
      var curEl = document.getElementById('desCurrency');
      var badgesEl = document.getElementById('desPayoutStatusBadges');
      var savedCardano = p.cardano_address || (state.authUser && state.authUser.cardano_address) || '';
      if (cAddrEl && !cAddrEl.value && savedCardano) cAddrEl.value = savedCardano;
      if (desAddrEl && !desAddrEl.value && savedCardano) desAddrEl.value = savedCardano;
      if (stEl && !stEl.value && p.designer_stripe_account_id) stEl.value = p.designer_stripe_account_id;
      if (curEl && p.designer_currency) curEl.value = p.designer_currency;
      if (badgesEl) {
        var b = [];
        if (savedCardano) b.push('<span class="badge blue">Cardano ADA Live</span>');
        if (p.has_riverark) b.push('<span class="badge green">riverArk Live</span>');
        if (p.has_stripe) b.push('<span class="badge blue">Stripe Live</span>');
        if (!b.length) b.push('<span class="badge">Not Connected</span>');
        badgesEl.innerHTML = b.join('');
      }
      var payPill = document.getElementById('desTabPill-payouts');
      if (payPill) {
        if (bInfo && (bInfo.billing_status === 'paused' || bInfo.billing_status === 'past_due')) {
          payPill.style.display = 'inline-flex';
          payPill.className = 'shop-tab-pill warn';
          payPill.textContent = bInfo.billing_status === 'paused' ? 'Paused' : 'Past Due';
        } else if (bInfo && !bInfo.has_card) {
          payPill.style.display = 'inline-flex';
          payPill.className = 'shop-tab-pill warn';
          payPill.textContent = 'Card Req';
        } else {
          payPill.style.display = 'inline-flex';
          payPill.className = 'shop-tab-pill ok';
          payPill.innerHTML = '&#10003;';
        }
      }
    } catch (_) {}
  }

  var btnDesPayoutWallet = document.getElementById('btnDesPayoutConnectWallet');
  if (btnDesPayoutWallet) {
    btnDesPayoutWallet.addEventListener('click', function () {
      openWalletModal();
    });
  }

  var desPayoutFormEl = document.getElementById('desPayoutForm');
  if (desPayoutFormEl) {
    desPayoutFormEl.addEventListener('submit', async function (e) {
      e.preventDefault();
      try {
        var cAddrVal = (document.getElementById('desPayoutCardanoAddr') && document.getElementById('desPayoutCardanoAddr').value.trim()) || '';
        var res = await api('/api/designer/payouts', {
          method: 'POST',
          headers: { 'Content-Type': 'application/json' },
          body: JSON.stringify({
            cardano_address: cAddrVal,
            designer_riverark_api_key: (document.getElementById('desRiverArkKey') && document.getElementById('desRiverArkKey').value.trim()) || '',
            designer_stripe_account_id: (document.getElementById('desStripeId') && document.getElementById('desStripeId').value.trim()) || '',
            designer_currency: (document.getElementById('desCurrency') && document.getElementById('desCurrency').value) || 'USD',
          }),
        });
        var savedAddr = (res.payouts && res.payouts.cardano_address) || cAddrVal;
        if (state.authUser && savedAddr) state.authUser.cardano_address = savedAddr;
        var pubAddr = document.getElementById('desAddress');
        if (pubAddr && savedAddr) pubAddr.value = savedAddr;
        toast('Creator payout accounts saved!', 'ok');
        var raInp = document.getElementById('desRiverArkKey');
        if (raInp) raInp.value = '';
        loadDesignerPayouts();
      } catch (err) { toast(err.message, 'err'); }
    });
  }

  async function loadDesignerEarnings() {
    loadDesignerPayouts();
    // Sync category select with full live catalog categories if available
    var desCatSel = document.getElementById('desCategory');
    if (desCatSel && Array.isArray(state.categories) && state.categories.length > 5 && desCatSel.dataset.synced !== '1') {
      var curVal = desCatSel.value;
      var names = state.categories
        .map(function (c) { return typeof c === 'string' ? c : (c && (c.name || c.category) || ''); })
        .filter(function (n) { return n && n.toLowerCase() !== 'all'; })
        .sort();
      if (names.length) {
        desCatSel.innerHTML = names.map(function (n) { return '<option>' + escapeHtml(n) + '</option>'; }).join('');
        if (curVal && names.indexOf(curVal) !== -1) desCatSel.value = curVal;
        desCatSel.dataset.synced = '1';
      }
    }
    try {
      var data = await api('/api/designer/earnings');
      if (data.billing) renderDesignerBilling(data.billing);
      var adaTot = Number(data.total_royalties_ada || 0);
      var licTot = Number(data.total_license_sales_usd || 0);
      var txTot = Number(data.total_cardano_txs || 0);
      document.getElementById('desKpiTxs').textContent = String(txTot);
      document.getElementById('desKpiAda').textContent = adaTot.toFixed(1) + ' ADA';
      var licKpi = document.getElementById('desKpiLicUsd');
      if (licKpi) licKpi.textContent = '$' + licTot.toFixed(2);
      var hdrAda = document.getElementById('desHdrAda');
      if (hdrAda) hdrAda.textContent = adaTot.toFixed(1) + ' ADA';
      var hdrLic = document.getElementById('desHdrLicUsd');
      if (hdrLic) hdrLic.textContent = '$' + licTot.toFixed(2);
      var earnPill = document.getElementById('desTabPill-earnings');
      if (earnPill) {
        if (adaTot > 0 || licTot > 0) {
          earnPill.style.display = 'inline-flex';
          earnPill.className = 'shop-tab-pill ok';
          earnPill.textContent = adaTot > 0 ? (adaTot.toFixed(0) + ' ADA') : ('$' + licTot.toFixed(0));
        } else {
          earnPill.style.display = 'none';
        }
      }
      var wrap = document.getElementById('designerEarningsList');
      var list = data.earnings || [];
      var licSales = data.license_sales || [];
      if (!list.length && !licSales.length) {
        wrap.innerHTML = '<div style="color:var(--text-3);font-size:0.83rem">No completed print royalties or .STL license sales yet.</div>';
        return;
      }
      var html = '';
      if (licSales.length) {
        html += licSales.map(function (s) {
          var tierLbl = s.license_tier === 'commercial' ? 'Commercial Lifetime' : 'Personal Lifetime';
          return (
            '<div class="order-card" style="padding:12px 14px;margin-bottom:8px">' +
              '<div style="display:flex;justify-content:space-between;align-items:center;gap:10px">' +
                '<div>' +
                  '<strong>' + escapeHtml(s.item_name) + '</strong>' +
                  '<div style="font-size:0.72rem;color:var(--text-3)">' + escapeHtml(tierLbl) + ' &middot; ' + escapeHtml(s.buyer_name || s.buyer_email || 'Buyer') + '</div>' +
                '</div>' +
                '<div style="text-align:right">' +
                  '<span class="badge green num">$' + Number(s.price_usd || 0).toFixed(2) + ' ' + escapeHtml(s.currency || 'USD') + '</span>' +
                  '<div style="font-size:0.7rem;color:var(--text-3);margin-top:3px">' + escapeHtml(s.payment_rail || 'riverark') + '</div>' +
                '</div>' +
              '</div>' +
            '</div>'
          );
        }).join('');
      }
      html += list.map(function (row) {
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
      wrap.innerHTML = html;
    } catch (_) {}
  }

  // ---------------------------------------------------------------------------
  // Printers, Account-Level ADA Bond & 3-Step Maker Onboarding Wizard
  // ---------------------------------------------------------------------------

  var activeShopSubTab = 'profile';
  function setShopSubTab(tabName) {
    var next = (tabName === 'bond' || tabName === 'printers') ? tabName : 'profile';
    activeShopSubTab = next;
    document.querySelectorAll('.shop-subtab[data-shop-tab]').forEach(function (btn) {
      var isAct = btn.dataset.shopTab === next;
      btn.classList.toggle('active', isAct);
      btn.setAttribute('aria-selected', isAct ? 'true' : 'false');
    });
    document.querySelectorAll('.shop-tab-pane[data-shop-pane]').forEach(function (pane) {
      pane.classList.toggle('active', pane.dataset.shopPane === next);
    });
    if (next === 'bond') {
      loadCardanoContractInfo();
    }
  }
  document.querySelectorAll('.shop-subtab[data-shop-tab]').forEach(function (btn) {
    btn.addEventListener('click', function () {
      setShopSubTab(btn.dataset.shopTab);
    });
  });

  function setOperatorWizardStep(stepNum) {
    if (stepNum === 2) setShopSubTab('bond');
    else if (stepNum === 3) setShopSubTab('printers');
    else setShopSubTab('profile');
  }

  function isOperatorActivelyBonded() {
    var acct = state.operatorAccount || {};
    return acct.bond_status === 'Active' && Number(acct.bond_ada || 0) >= 200;
  }

  function updateBondCtaLabel() {
    var lockBtn = document.getElementById('btnLockBondOnChain');
    if (!lockBtn || lockBtn.classList.contains('is-busy')) return;
    var inp = document.getElementById('opBondAda');
    var amt = Math.round(Number((inp && inp.value) || 0));
    var bonded = isOperatorActivelyBonded();
    if (bonded) {
      lockBtn.textContent = amt > 0
        ? ('Top Up +' + amt.toLocaleString() + ' ADA')
        : 'Top Up Bond';
    } else {
      lockBtn.textContent = amt >= 200
        ? ('Lock ' + amt.toLocaleString() + ' ADA Bond')
        : 'Lock Bond';
    }
  }

  function configureBondInputMode(isActiveBond) {
    var pills = document.querySelectorAll('[data-quick-bond]');
    var presets = isActiveBond
      ? [
          { val: '100', lbl: '+100 ADA' },
          { val: '200', lbl: '+200 ADA' },
          { val: '500', lbl: '+500 ADA' },
        ]
      : [
          { val: '200', lbl: '200 ADA' },
          { val: '500', lbl: '500 ADA' },
          { val: '1000', lbl: '1,000 ADA' },
        ];
    pills.forEach(function (btn, idx) {
      if (presets[idx]) {
        btn.dataset.quickBond = presets[idx].val;
        btn.textContent = presets[idx].lbl;
      }
    });
    var inp = document.getElementById('opBondAda');
    if (inp) {
      var prevMode = inp.dataset.bondMode || '';
      var nextMode = isActiveBond ? 'topup' : 'initial';
      inp.min = isActiveBond ? '10' : '200';
      inp.placeholder = isActiveBond ? 'Add ADA' : '200';
      inp.dataset.bondMode = nextMode;
      if (prevMode !== nextMode) {
        inp.value = isActiveBond ? '' : '200';
      }
      syncQuickBondPills(inp.value);
    }
    updateBondCtaLabel();
  }

  function syncQuickBondPills(val) {
    var vStr = val ? String(Math.round(Number(val || 0))) : '';
    document.querySelectorAll('[data-quick-bond]').forEach(function (btn) {
      btn.classList.toggle('active', Boolean(vStr) && btn.dataset.quickBond === vStr);
    });
    updateBondCtaLabel();
  }

  document.querySelectorAll('[data-quick-bond]').forEach(function (btn) {
    btn.addEventListener('click', function () {
      var inp = document.getElementById('opBondAda');
      if (inp) inp.value = btn.dataset.quickBond;
      syncQuickBondPills(btn.dataset.quickBond);
    });
  });

  var opBondAdaInp = document.getElementById('opBondAda');
  if (opBondAdaInp) {
    opBondAdaInp.addEventListener('input', function () {
      syncQuickBondPills(opBondAdaInp.value);
    });
  }

  var btnShowAdmin = document.getElementById('btnShowAdminTools');
  if (btnShowAdmin) {
    btnShowAdmin.addEventListener('click', function () {
      var d = document.getElementById('adminToolsDrawer');
      if (!d) return;
      var show = d.style.display === 'none';
      d.style.display = show ? 'block' : 'none';
      if (show) d.open = true;
    });
  }

  var btnGoOrders = document.getElementById('btnGoToOrdersAfterSetup');
  if (btnGoOrders) {
    btnGoOrders.addEventListener('click', function () {
      switchTab('orders');
    });
  }

  var opInitialSetupRouted = false;

  async function loadOperatorAccount() {
    if (!isOperatorUnlocked() || !state.authUser) {
      state.operatorAccount = null;
      return;
    }
    try {
      var res = await api('/api/operator/account');
      state.operatorAccount = res.account || null;
      state.isAdmin = Boolean(res.is_admin);
      var adminBtn = document.getElementById('btnShowAdminTools');
      if (adminBtn) adminBtn.style.display = state.isAdmin ? 'inline-block' : 'none';
      if (res.account && Array.isArray(res.account.printers)) {
        state.operatorPrinters = res.account.printers;
      }
      renderOperatorAccountUI();
      if (!opInitialSetupRouted && state.activeTab === 'orders' && state.operatorAccount && state.operatorAccount.setup_steps && !state.operatorAccount.setup_steps.ready) {
        opInitialSetupRouted = true;
        switchTab('fleet');
      }
    } catch (_) {
      state.operatorAccount = null;
    }
  }

  function updateWalletConnectedLine() {
    var line = document.getElementById('opWalletConnectedLine');
    if (!line) return;
    var acct = state.operatorAccount || {};
    var savedKey = state.connectedWalletKey || '';
    try { if (!savedKey) savedKey = localStorage.getItem('adosia_wallet_key') || ''; } catch (_) {}
    var addr = acct.cardano_address || (state.authUser && state.authUser.cardano_address) || '';
    if (!addr) {
      line.style.display = 'none';
      line.textContent = '';
      return;
    }
    var detected = getDetectedCip30Wallets();
    var match = detected.find(function (w) { return w.id === savedKey; });
    var wLabel = match ? match.name : (savedKey ? savedKey.toUpperCase() : 'Wallet');
    line.style.display = 'block';
    line.innerHTML = '<span style="color:#6ee7b7;font-weight:600">&#10003; ' + escapeHtml(wLabel) + '</span> <code class="mono" style="color:#94a3b8">' + escapeHtml(addr.slice(0, 14)) + '...' + escapeHtml(addr.slice(-6)) + '</code>';
  }

  function renderOperatorAccountUI() {
    var acct = state.operatorAccount;
    var kpiBonded = document.getElementById('opKpiBonded');
    if (kpiBonded) {
      var bAda = acct ? Number(acct.bond_ada || 0) : 0;
      kpiBonded.textContent = Math.round(bAda).toLocaleString() + ' ADA';
    }
    if (!acct) return;

    var st = acct.setup_steps || {};
    var isCooldown = acct.bond_status === 'Cooldown' && acct.bond_ada > 0;
    var isActiveBond = acct.bond_ada >= 200 && acct.bond_status === 'Active';

    var livePill = document.getElementById('opShopLivePill');
    if (livePill) livePill.style.display = st.ready ? 'inline-flex' : 'none';
    var savedBadge = document.getElementById('shopProfileSavedBadge');
    if (savedBadge) savedBadge.style.display = st.shop_done ? 'inline-flex' : 'none';
    var bondBadge = document.getElementById('shopBondActiveBadge');
    if (bondBadge) {
      if (isActiveBond) {
        bondBadge.style.display = 'inline-flex';
        bondBadge.className = 'badge green';
        bondBadge.textContent = Math.round(acct.bond_ada).toLocaleString() + ' ADA Active';
      } else if (isCooldown) {
        bondBadge.style.display = 'inline-flex';
        bondBadge.className = 'badge orange';
        bondBadge.textContent = 'Cooldown';
      } else {
        bondBadge.style.display = 'none';
      }
    }
    var pBadge = document.getElementById('shopPrintersCountBadge');
    if (pBadge) {
      var pc = Number(acct.printers_count || (state.operatorPrinters || []).length || 0);
      pBadge.style.display = pc > 0 ? 'inline-flex' : 'none';
      pBadge.textContent = pc + ' Added';
    }

    // Populate Shop Profile form
    var fShop = document.getElementById('opShopName');
    var fZip = document.getElementById('opShopZip');
    var fCur = document.getElementById('opShopCurrency');
    var fFsOn = document.getElementById('opFreeShipEnabled');
    var fFsTh = document.getElementById('opFreeShipThreshold');
    var fFsLbl = document.getElementById('opFreeShipCurLbl');
    var fBid = document.getElementById('opShopBid');
    var fSla = document.getElementById('opShopSla');
    var fStripe = document.getElementById('opStripeId');
    if (fShop && !fShop.value && acct.shop_name) fShop.value = acct.shop_name;
    var acctRegs = (Array.isArray(acct.regions) && acct.regions.length
      ? acct.regions
      : String(acct.region_code || 'US').split(',').map(function (s) { return s.trim().toUpperCase(); }).filter(Boolean))
      .map(function (r) {
        if (r === 'US-EAST' || r === 'US-CENTRAL' || r === 'US-WEST') return 'US';
        if (r === 'EU-WEST' || r === 'EU-CENTRAL') return 'EU';
        return r;
      });
    var regWrap = document.getElementById('opShopRegions');
    if (regWrap && acctRegs.length) {
      regWrap.querySelectorAll('input[name="region_opt"]').forEach(function (cb) {
        cb.checked = acctRegs.indexOf(String(cb.value).toUpperCase()) !== -1;
      });
    }
    if (fZip && !fZip.value && acct.postal_code) fZip.value = acct.postal_code;
    if (fCur && acct.shop_currency) fCur.value = acct.shop_currency;
    if (fFsLbl) fFsLbl.textContent = (fCur && fCur.value) || acct.shop_currency || 'USD';
    if (fFsOn) {
      fFsOn.checked = Boolean(acct.free_shipping_enabled);
      if (fFsTh) {
        fFsTh.disabled = !fFsOn.checked;
        if (acct.free_shipping_threshold > 0) fFsTh.value = String(acct.free_shipping_threshold);
      }
    }
    if (fBid && acct.price_multiplier) fBid.value = Number(acct.price_multiplier).toFixed(2);
    if (fSla && acct.turnaround_hours) fSla.value = String(acct.turnaround_hours);
    if (fStripe && !fStripe.value && acct.stripe_account_id) fStripe.value = acct.stripe_account_id;

    // Populate Bond form (never overwrite #opBondAda with cumulative bond total!)
    var fAddr = document.getElementById('opBondAddr');
    var fGasAda = document.getElementById('opRoyaltyGasAda');
    var fTx = document.getElementById('opBondTx');
    if (fAddr && !fAddr.value && acct.cardano_address) fAddr.value = acct.cardano_address;
    if (fGasAda && acct.royalty_wallet_ada > 0) fGasAda.value = String(Math.round(acct.royalty_wallet_ada));
    if (fTx && !fTx.value && acct.bond_tx_hash) fTx.value = acct.bond_tx_hash;

    configureBondInputMode(isActiveBond);
    updateWalletConnectedLine();

    var moonBtn = document.getElementById('btnAcctMoonpay');
    if (moonBtn && acct.moonpay_topup_url) moonBtn.href = acct.moonpay_topup_url;

    var walletBonds = Array.isArray(acct.wallet_bonds) ? acct.wallet_bonds : [];
    var activeWallets = walletBonds.filter(function (w) { return w.bond_status === 'Active' && Number(w.bond_ada || 0) > 0; });
    var cooldownWallets = walletBonds.filter(function (w) { return w.bond_status === 'Cooldown' && Number(w.bond_ada || 0) > 0; });
    var totalLockedAda = Number(acct.total_locked_ada != null ? acct.total_locked_ada : (acct.bond_ada || 0));
    var activeBondAda = Number(acct.active_bond_ada != null ? acct.active_bond_ada : (isActiveBond ? acct.bond_ada : 0));
    var cooldownBondAda = Number(acct.cooldown_bond_ada != null ? acct.cooldown_bond_ada : (isCooldown ? acct.bond_ada : 0));
    var hasMultiActive = activeWallets.length > 1;

    // Show "Retire Entire Shop (All Wallets)" in bottom bar when retiring all wallets at once
    var activeActionsWrap = document.getElementById('opActiveBondActions');
    var cdBtn = document.getElementById('btnAcctCooldown');
    var cancelCdBtn = document.getElementById('btnAcctCancelCooldown');
    var wdBtn = document.getElementById('btnAcctWithdraw');
    var wdChainBtn = document.getElementById('btnWithdrawOnChain');
    if (walletBonds.length > 0) {
      if (activeActionsWrap) activeActionsWrap.style.display = (activeWallets.length > 0 || cooldownWallets.length > 1) ? 'block' : 'none';
      if (cdBtn) {
        cdBtn.style.display = activeWallets.length > 0 ? 'inline-flex' : 'none';
        cdBtn.textContent = hasMultiActive
          ? ('Retire Entire Shop (Close All ' + activeWallets.length + ' Wallets)')
          : 'Retire Shop';
      }
      if (cancelCdBtn) {
        cancelCdBtn.style.display = cooldownWallets.length > 1 ? 'inline-flex' : 'none';
        cancelCdBtn.textContent = 'Cancel All Cooldowns';
      }
      if (wdBtn) wdBtn.style.display = 'none';
      if (wdChainBtn) wdChainBtn.style.display = 'none';
    } else {
      if (activeActionsWrap) activeActionsWrap.style.display = (isActiveBond || isCooldown) ? 'block' : 'none';
      if (cdBtn) {
        cdBtn.style.display = isActiveBond ? 'inline-flex' : 'none';
        cdBtn.textContent = 'Retire Shop';
      }
      if (cancelCdBtn) cancelCdBtn.style.display = isCooldown ? 'inline-flex' : 'none';
      if (wdBtn) {
        wdBtn.style.display = isCooldown ? 'inline-flex' : 'none';
        wdBtn.disabled = !acct.cooldown_ready;
        wdBtn.textContent = acct.cooldown_ready
          ? ('Withdraw ' + Math.round(acct.bond_ada).toLocaleString() + ' ADA')
          : 'Withdraw Locked Until Cooldown Ends';
      }
      if (wdChainBtn) {
        wdChainBtn.style.display = (isCooldown && acct.cooldown_ready) ? 'inline-flex' : 'none';
      }
    }
    loadCardanoContractInfo();

    // Total Bonded Summary Box
    var bondBox = document.getElementById('opBondStatusBox');
    if (bondBox) {
      if (totalLockedAda > 0 || isActiveBond || isCooldown) {
        var bondedCnt = Number(acct.bonded_wallets_count || (totalLockedAda > 0 ? 1 : 0));
        var wLabel = bondedCnt === 1 ? '1 Wallet' : (bondedCnt + ' Wallets');
        var breakdownBits = [];
        if (activeBondAda > 0) breakdownBits.push('<strong>' + activeBondAda.toLocaleString() + ' ADA Active</strong>');
        if (cooldownBondAda > 0) breakdownBits.push('<span style="color:#fbbf24">' + cooldownBondAda.toLocaleString() + ' ADA in Cooldown</span>');
        bondBox.style.display = 'block';
        if (activeBondAda >= 200) {
          bondBox.innerHTML =
            '<div class="op-bond-ok">' +
              '<strong>&#10003; ' + totalLockedAda.toLocaleString() + ' ADA Total Bonded (' + wLabel + ')</strong>' +
              '<span>' + breakdownBits.join(' &middot; ') + ' &middot; Order Cap: <strong>$' + Number(acct.available_cap_usd || 0).toLocaleString() + ' USD</strong> &middot; Slash: ' + Number(acct.slash_multiplier || 2).toFixed(2) + 'x</span>' +
            '</div>';
        } else {
          bondBox.innerHTML =
            '<div class="op-bond-empty">' +
              '<strong>' + totalLockedAda.toLocaleString() + ' ADA Locked (' + wLabel + ' &middot; Cooldown)</strong>' +
              '<span>' + breakdownBits.join(' &middot; ') + ' &middot; Withdraw each wallet below once its cooldown clears.</span>' +
            '</div>';
        }
      } else {
        bondBox.style.display = 'none';
        bondBox.innerHTML = '';
      }
    }

    // Update My Shop 3-tab status pills (Profile / ADA Bond / Printers)
    var pillProf = document.getElementById('shopTabPill-profile');
    if (pillProf) {
      var profDone = !!(acct.shop_name && acct.postal_code);
      pillProf.style.display = profDone ? 'inline-flex' : 'none';
      pillProf.className = 'shop-tab-pill ok';
      pillProf.innerHTML = '&#10003;';
    }
    var pillBond = document.getElementById('shopTabPill-bond');
    if (pillBond) {
      if (activeBondAda >= 200) {
        pillBond.style.display = 'inline-flex';
        pillBond.className = 'shop-tab-pill ok';
        pillBond.textContent = totalLockedAda.toLocaleString() + ' ADA';
      } else if (cooldownBondAda > 0 || isCooldown) {
        pillBond.style.display = 'inline-flex';
        pillBond.className = 'shop-tab-pill warn';
        pillBond.textContent = 'Cooldown';
      } else {
        pillBond.style.display = 'inline-flex';
        pillBond.className = 'shop-tab-pill';
        pillBond.textContent = 'Unbonded';
      }
    }
    var pillPrn = document.getElementById('shopTabPill-printers');
    if (pillPrn) {
      var prnCount = Array.isArray(acct.printers) ? acct.printers.length : 0;
      pillPrn.style.display = 'inline-flex';
      pillPrn.className = prnCount > 0 ? 'shop-tab-pill ok' : 'shop-tab-pill';
      pillPrn.textContent = String(prnCount);
    }

    // Wallet B (Designer Royalty & Gas Fund) live read-only status display
    var wbTotalAda = Number(acct.royalty_wallet_ada || 0);
    var wbAvailAda = Number(acct.available_royalty_ada != null ? acct.available_royalty_ada : wbTotalAda);
    var wbReservedAda = Math.max(0, wbTotalAda - wbAvailAda);
    var wbAddrStr = String(acct.royalty_wallet_address || acct.cardano_address || '').trim();
    var wbTotalEl = document.getElementById('opWalletBTotalAda');
    var wbResEl = document.getElementById('opWalletBReservedAda');
    var wbAvailEl = document.getElementById('opWalletBAvailAda');
    var wbBadgeEl = document.getElementById('opWalletBBadge');
    var wbAddrRow = document.getElementById('opWalletBAddrRow');
    var wbAddrLink = document.getElementById('opWalletBAddrLink');
    var wbAddrInp = document.getElementById('opWalletBAddrInput');
    if (wbTotalEl) wbTotalEl.textContent = wbTotalAda.toLocaleString(undefined, { minimumFractionDigits: 2, maximumFractionDigits: 2 }) + ' ADA';
    if (wbResEl) wbResEl.textContent = wbReservedAda.toLocaleString(undefined, { minimumFractionDigits: 2, maximumFractionDigits: 2 }) + ' ADA';
    if (wbAvailEl) {
      wbAvailEl.textContent = wbAvailAda.toLocaleString(undefined, { minimumFractionDigits: 2, maximumFractionDigits: 2 }) + ' ADA';
      wbAvailEl.className = 'num ' + (wbAvailAda >= 10 ? 'good' : 'warn');
    }
    if (wbBadgeEl) {
      if (!wbAddrStr) {
        wbBadgeEl.className = 'badge';
        wbBadgeEl.textContent = 'Not Set';
      } else if (wbAvailAda >= 25) {
        wbBadgeEl.className = 'badge green';
        wbBadgeEl.textContent = Math.round(wbAvailAda).toLocaleString() + ' ADA Ready';
      } else if (wbAvailAda > 0) {
        wbBadgeEl.className = 'badge orange';
        wbBadgeEl.textContent = 'Low Gas (' + wbAvailAda.toFixed(1) + ' ADA)';
      } else {
        wbBadgeEl.className = 'badge orange';
        wbBadgeEl.textContent = '0 ADA (Fund via CLI)';
      }
    }
    if (wbAddrRow && wbAddrLink) {
      if (wbAddrStr) {
        var isPreB = String(window._adosiaCardanoNetwork || 'preprod').toLowerCase() !== 'mainnet';
        var scanBaseB = isPreB ? 'https://preprod.cardanoscan.io' : 'https://cardanoscan.io';
        var shortB = wbAddrStr.length > 28 ? (wbAddrStr.slice(0, 14) + '...' + wbAddrStr.slice(-10)) : wbAddrStr;
        wbAddrRow.style.display = 'flex';
        wbAddrLink.innerHTML = '<a href="' + scanBaseB + '/address/' + encodeURIComponent(wbAddrStr) + '" target="_blank" rel="noopener" title="' + escapeHtml(wbAddrStr) + '">' + escapeHtml(shortB) + '</a>';
      } else {
        wbAddrRow.style.display = 'none';
      }
    }
    if (wbAddrInp && !wbAddrInp.value && wbAddrStr) {
      wbAddrInp.value = wbAddrStr;
    }

    // Per-Wallet Bond Breakdown Ledger
    var wbListEl = document.getElementById('opWalletBondsList');
    if (wbListEl) {
      if (!walletBonds.length) {
        wbListEl.style.display = 'none';
        wbListEl.innerHTML = '';
      } else {
        var isPreprod = String(window._adosiaCardanoNetwork || 'preprod').toLowerCase() !== 'mainnet';
        var scanBase = isPreprod ? 'https://preprod.cardanoscan.io' : 'https://cardanoscan.io';
        wbListEl.style.display = 'flex';
        wbListEl.innerHTML =
          '<div class="wallet-bonds-hdr">' +
            '<span>Bonded Wallets (' + walletBonds.length + ')</span>' +
            '<span>Each wallet closes &amp; withdraws back to itself</span>' +
          '</div>' +
          walletBonds.map(function (w) {
            var wAda = Number(w.bond_ada || 0);
            var wAddr = String(w.cardano_address || '');
            var wPkh = String(w.operator_pkh || '');
            var shortAddr = wAddr
              ? (wAddr.length > 26 ? (wAddr.slice(0, 14) + '...' + wAddr.slice(-10)) : wAddr)
              : ('pkh:' + wPkh.slice(0, 16) + '...');
            var st = String(w.bond_status || 'Active');
            var rowCls = st === 'Cooldown' ? ' is-cooldown' : (st === 'Retired' || wAda <= 0 ? ' is-retired' : '');
            var badgeHtml = '';
            if (st === 'Active' && wAda > 0) {
              badgeHtml = '<span class="badge green">Active</span>';
            } else if (st === 'Cooldown') {
              if (w.cooldown_ready) {
                badgeHtml = '<span class="badge green">Ready to Withdraw</span>';
              } else {
                var rSec = Number(w.cooldown_remaining_seconds || 0);
                var rD = Math.floor(rSec / 86400);
                var rH = Math.floor((rSec % 86400) / 3600);
                var rM = Math.floor((rSec % 3600) / 60);
                var rS = Math.floor(rSec % 60);
                var leftTxt = rD > 0
                  ? (rD + 'd ' + rH + 'h left')
                  : (rH > 0 ? (rH + 'h ' + rM + 'm left') : (rM + 'm ' + rS + 's left'));
                badgeHtml = '<span class="badge orange">Cooldown &middot; ' + leftTxt + '</span>';
              }
            } else {
              badgeHtml = '<span class="badge">Withdrawn</span>';
            }
            var txHtml = w.bond_tx_hash
              ? (' &middot; <a href="' + scanBase + '/transaction/' + encodeURIComponent(w.bond_tx_hash) + '" target="_blank" rel="noopener">Tx ' + escapeHtml(w.bond_tx_hash.slice(0, 10)) + '...</a>')
              : '';
            var addrLink = wAddr
              ? ('<a href="' + scanBase + '/address/' + encodeURIComponent(wAddr) + '" target="_blank" rel="noopener" title="' + escapeHtml(wAddr) + '">' + escapeHtml(shortAddr) + '</a>')
              : ('<span>' + escapeHtml(shortAddr) + '</span>');

            var btns = [];
            if (st === 'Active' && wAda > 0) {
              btns.push('<button type="button" class="btn btn-secondary btn-sm" data-wb-cooldown="' + escapeHtml(wPkh) + '" data-wb-addr="' + escapeHtml(wAddr) + '" data-wb-ada="' + wAda + '">Close Wallet</button>');
            } else if (st === 'Cooldown' && wAda > 0) {
              btns.push('<button type="button" class="btn btn-secondary btn-sm" data-wb-cancel="' + escapeHtml(wPkh) + '">Cancel</button>');
              if (w.cooldown_ready) {
                btns.push('<button type="button" class="btn btn-green btn-sm" data-wb-withdraw="' + escapeHtml(wPkh) + '" data-wb-addr="' + escapeHtml(wAddr) + '" data-wb-ada="' + wAda + '">Withdraw ' + wAda.toLocaleString() + ' ADA</button>');
              } else {
                btns.push('<button type="button" class="btn btn-secondary btn-sm" disabled title="Enforced on-chain by Plutus V3 cooldown">Locked Until Cooldown Ends</button>');
              }
            }

            return (
              '<div class="wallet-bond-row' + rowCls + '">' +
                '<div class="wallet-bond-main">' +
                  '<div class="wallet-bond-top">' +
                    '<span class="wallet-bond-amt num">' + wAda.toLocaleString() + ' ADA</span>' +
                    badgeHtml +
                  '</div>' +
                  '<div class="wallet-bond-addr mono">' + addrLink + txHtml + '</div>' +
                '</div>' +
                '<div class="wallet-bond-actions">' + btns.join('') + '</div>' +
              '</div>'
            );
          }).join('');

        // Wire per-wallet buttons
        wbListEl.querySelectorAll('[data-wb-cooldown]').forEach(function (b) {
          b.addEventListener('click', function () {
            triggerWalletCooldown(b.dataset.wbCooldown, b.dataset.wbAddr, Number(b.dataset.wbAda || 0), b);
          });
        });
        wbListEl.querySelectorAll('[data-wb-cancel]').forEach(function (b) {
          b.addEventListener('click', function () {
            triggerWalletCancelCooldown(b.dataset.wbCancel);
          });
        });
        wbListEl.querySelectorAll('[data-wb-withdraw]').forEach(function (b) {
          b.addEventListener('click', function () {
            triggerWalletWithdraw(b.dataset.wbWithdraw, b.dataset.wbAddr, Number(b.dataset.wbAda || 0), false, b);
          });
        });
      }
    }

    var goBtn = document.getElementById('btnGoToOrdersAfterSetup');
    if (goBtn) goBtn.style.display = st.ready ? 'inline-flex' : 'none';
  }

  async function loadPrinters() {
    var data = await api('/api/printers');
    state.printers = data.printers || [];
    if (state.authUser && isOperatorUnlocked()) {
      await loadOperatorAccount();
      await loadBountyPool();
      loadMyLicenses();
    } else {
      state.operatorPrinters = [];
      state.operatorAccount = null;
      var kpiBonded = document.getElementById('opKpiBonded');
      if (kpiBonded) kpiBonded.textContent = '0 ADA';
    }
    var vkeyEl = document.getElementById('oracleVkey');
    if (vkeyEl) vkeyEl.textContent = data.oracle_vkey || '';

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
      var cur = (p.shop_currency || 'USD').toUpperCase();
      var fsNote = (p.free_shipping_enabled && p.free_shipping_threshold > 0)
        ? (' · Free ship ' + p.free_shipping_threshold + ' ' + cur + '+')
        : '';
      opt.textContent = p.display_name + ' (' + p.region_code + ' · ' + cur + fsNote + ' · ' + mats + ')';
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
    var fleetNodes = state.authUser ? (state.operatorPrinters || []) : [];
    if (!fleetNodes.length) {
      wrap.innerHTML = '<div style="color:var(--text-3);font-size:0.84rem;padding:12px 0">No printers added yet. Pick your printer model and filaments above to add your first machine in 10 seconds.</div>';
      return;
    }
    fleetNodes.forEach(function (p) {
      var pMats = p.supported_materials || ALL_MATERIALS;
      var matToggleBtns = ALL_MATERIALS.map(function (m) {
        var on = pMats.indexOf(m) !== -1;
        return '<button type="button" class="mat-toggle-btn' + (on ? ' on' : '') + '" data-mat-node="' + escapeHtml(p.machine_id) + '" data-mat-code="' + m + '">' +
          (on ? '✓ ' : '+ ') + m +
        '</button>';
      }).join('') +
      '<button type="button" class="mat-toggle-btn is-ams' + (p.multi_color_capable ? ' on' : '') + '" data-ams-node="' + escapeHtml(p.machine_id) + '" title="Toggle AMS / MMU multi-color capability">' +
        (p.multi_color_capable ? '✓ AMS Multi-Color' : '+ AMS Multi-Color') +
      '</button>';

      var stCls = p.status === 'Active' ? 'green' : 'orange';
      var stLbl = p.status === 'AwaitingBond' ? 'Awaiting Account Bond' : p.status;
      var drvLbl = (p.printer_driver === 'manual' || p.printer_driver === 'sim')
        ? '1-Click STL ZIP'
        : (p.printer_driver.toUpperCase() + (p.printer_endpoint ? ' (' + p.printer_endpoint + ')' : ''));

      var el = document.createElement('div');
      el.className = 'fleet-node-card';
      el.innerHTML =
        '<div class="order-head" style="margin-bottom:0">' +
          '<div>' +
            '<strong style="font-size:0.96rem">' + escapeHtml(p.display_name) + '</strong>' +
            '<div style="font-size:0.76rem;color:var(--text-3);margin-top:2px">' +
              escapeHtml(p.printer_model || '3D Printer') + ' &middot; ' + escapeHtml((p.regions && p.regions.length ? p.regions : [p.region_code || 'US-EAST']).join(', ')) + ' &middot; ' + escapeHtml(drvLbl) + ' &middot; ' + (p.jobs_completed || 0) + ' ships' +
            '</div>' +
          '</div>' +
          '<div style="display:flex;gap:6px;align-items:center">' +
            '<span class="badge ' + stCls + '">' + escapeHtml(stLbl) + '</span>' +
          '</div>' +
        '</div>' +
        '<div class="fleet-mats-row">' + matToggleBtns + '</div>' +
        '<details class="pdp-drawer">' +
          '<summary class="pdp-drawer-sum">' +
            '<span class="pdp-drawer-title">Optional: Connect LAN Auto-Push Bridge or Remove</span>' +
            '<span class="pdp-drawer-val">' + escapeHtml(p.printer_driver === 'manual' ? 'Manual ZIP' : p.printer_driver.toUpperCase()) + '</span>' +
          '</summary>' +
          '<div class="pdp-drawer-body">' +
            '<div class="field-grid" style="margin-bottom:10px">' +
              '<div class="field-full">' +
                '<label class="f-lbl">Connection Mode</label>' +
                '<select data-hw-drv="' + escapeHtml(p.machine_id) + '">' +
                  '<option value="manual"' + (p.printer_driver === 'manual' || p.printer_driver === 'sim' ? ' selected' : '') + '>1-Click STL ZIP Download (Works with Any Slicer)</option>' +
                  '<option value="bambu"' + (p.printer_driver === 'bambu' ? ' selected' : '') + '>Bambu Lab LAN Mode (FTPS + MQTT)</option>' +
                  '<option value="anycubic_lan"' + (p.printer_driver === 'anycubic_lan' ? ' selected' : '') + '>Anycubic LAN Mode (Kobra 3 / S1)</option>' +
                  '<option value="prusalink"' + (p.printer_driver === 'prusalink' ? ' selected' : '') + '>PrusaLink REST API</option>' +
                  '<option value="moonraker"' + (p.printer_driver === 'moonraker' ? ' selected' : '') + '>Klipper / Moonraker</option>' +
                  '<option value="octoprint"' + (p.printer_driver === 'octoprint' ? ' selected' : '') + '>OctoPrint REST API</option>' +
                '</select>' +
              '</div>' +
              '<div>' +
                '<label class="f-lbl">LAN IP / URL (optional)</label>' +
                '<input type="text" data-hw-ep="' + escapeHtml(p.machine_id) + '" value="' + escapeHtml(p.printer_endpoint || '') + '" placeholder="192.168.1.42" />' +
              '</div>' +
              '<div>' +
                '<label class="f-lbl">Serial or API Key</label>' +
                '<input type="text" data-hw-key="' + escapeHtml(p.machine_id) + '" value="' + escapeHtml(p.bambu_serial || '') + '" placeholder="Serial / X-Api-Key" />' +
              '</div>' +
            '</div>' +
            '<div style="display:flex;gap:7px;flex-wrap:wrap;justify-content:space-between">' +
              '<div style="display:flex;gap:7px;flex-wrap:wrap">' +
                '<button class="btn btn-cta btn-sm" style="width:auto;padding:7px 12px" type="button" data-save-hw="' + escapeHtml(p.machine_id) + '">Save Bridge</button>' +
                '<button class="btn btn-secondary btn-sm" type="button" data-probe="' + escapeHtml(p.machine_id) + '">Test Connection</button>' +
              '</div>' +
              '<button class="btn btn-danger btn-sm" type="button" data-del-printer="' + escapeHtml(p.machine_id) + '">Remove Printer</button>' +
            '</div>' +
          '</div>' +
        '</details>';
      wrap.appendChild(el);
    });

    wrap.querySelectorAll('[data-mat-node]').forEach(function (btn) {
      btn.addEventListener('click', async function () {
        var mid = btn.dataset.matNode;
        var code = btn.dataset.matCode;
        var printer = (state.operatorPrinters || []).find(function (x) { return x.machine_id === mid; });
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
          toast(printer.display_name + ' now supports: ' + res.printer.supported_materials.join(', '), 'ok');
          loadPrinters();
        } catch (e) { toast(e.message, 'err'); }
      });
    });

    wrap.querySelectorAll('[data-ams-node]').forEach(function (btn) {
      btn.addEventListener('click', async function () {
        var mid = btn.dataset.amsNode;
        var printer = (state.operatorPrinters || []).find(function (x) { return x.machine_id === mid; });
        if (!printer) return;
        var nextMc = !printer.multi_color_capable;
        try {
          var res = await api('/api/printers/' + encodeURIComponent(mid) + '/materials', {
            method: 'POST',
            headers: { 'Content-Type': 'application/json' },
            body: JSON.stringify({ multi_color_capable: nextMc }),
          });
          toast(printer.display_name + (res.printer.multi_color_capable ? ' enabled for AMS Multi-Color prints!' : ' set to single-nozzle mode.'), 'ok');
          loadPrinters();
        } catch (e) { toast(e.message, 'err'); }
      });
    });

    wrap.querySelectorAll('[data-save-hw]').forEach(function (btn) {
      btn.addEventListener('click', async function () {
        var mid = btn.dataset.saveHw;
        var drv = wrap.querySelector('[data-hw-drv="' + mid + '"]').value;
        var ep = wrap.querySelector('[data-hw-ep="' + mid + '"]').value.trim();
        var keyVal = wrap.querySelector('[data-hw-key="' + mid + '"]').value.trim();
        var payload = { printer_driver: drv, printer_endpoint: ep };
        if (drv === 'bambu' || drv === 'anycubic_lan') payload.bambu_serial = keyVal;
        else payload.printer_api_key = keyVal;
        try {
          await api('/api/printers/' + encodeURIComponent(mid) + '/hardware', {
            method: 'POST',
            headers: { 'Content-Type': 'application/json' },
            body: JSON.stringify(payload),
          });
          toast('Saved hardware bridge settings.', 'ok');
          loadPrinters();
        } catch (e) { toast(e.message, 'err'); }
      });
    });

    wrap.querySelectorAll('[data-probe]').forEach(function (btn) {
      btn.addEventListener('click', async function () {
        try {
          var res = await api('/api/printers/' + encodeURIComponent(btn.dataset.probe) + '/test-connection', { method: 'POST' });
          toast('Connection OK: ' + (res.details || res.state), 'ok');
        } catch (e) { toast(e.message, 'err'); }
      });
    });

    wrap.querySelectorAll('[data-del-printer]').forEach(function (btn) {
      btn.addEventListener('click', async function () {
        var mid = btn.dataset.delPrinter;
        var ok = await openConfirmModal({
          title: 'Remove Printer',
          subtitle: 'Disconnect this printer from your shop fleet.',
          rows: [
            { label: 'Machine ID', value: mid, mono: true },
          ],
          note: 'You can re-add this printer at any time. Your account ADA bond is unaffected.',
          confirmLabel: 'Remove Printer',
          confirmTone: 'danger',
        });
        if (!ok) return;
        try {
          await api('/api/printers/' + encodeURIComponent(mid) + '/delete', { method: 'POST' });
          toast('Printer removed from your shop.', 'ok');
          loadPrinters();
        } catch (e) { toast(e.message, 'err'); }
      });
    });
  }

  // Save Shop Profile (currency, free-shipping threshold, region, payouts)
  var opShopCurSel = document.getElementById('opShopCurrency');
  if (opShopCurSel) {
    opShopCurSel.addEventListener('change', function () {
      var lbl = document.getElementById('opFreeShipCurLbl');
      if (lbl) lbl.textContent = opShopCurSel.value || 'USD';
    });
  }
  var opFreeShipCb = document.getElementById('opFreeShipEnabled');
  if (opFreeShipCb) {
    opFreeShipCb.addEventListener('change', function () {
      var th = document.getElementById('opFreeShipThreshold');
      if (th) th.disabled = !opFreeShipCb.checked;
    });
  }
  function getSelectedShopRegions() {
    var out = [];
    var wrap = document.getElementById('opShopRegions');
    if (wrap) {
      wrap.querySelectorAll('input[name="region_opt"]:checked').forEach(function (cb) {
        out.push(cb.value);
      });
    }
    return out;
  }

  var opProfForm = document.getElementById('opProfileForm');
  if (opProfForm) {
    opProfForm.addEventListener('submit', async function (e) {
      e.preventDefault();
      var fd = new FormData(opProfForm);
      var body = {};
      fd.forEach(function (v, k) {
        if (k !== 'region_opt') body[k] = v;
      });
      var selRegs = getSelectedShopRegions();
      if (!selRegs.length) {
        toast('Select at least one shipping region.', 'err');
        return;
      }
      body.regions = selRegs;
      body.region_code = selRegs.join(',');
      if (body.price_multiplier) body.price_multiplier = parseFloat(body.price_multiplier);
      if (body.turnaround_hours) body.turnaround_hours = parseInt(body.turnaround_hours, 10);
      var fsCb = document.getElementById('opFreeShipEnabled');
      var fsTh = document.getElementById('opFreeShipThreshold');
      body.free_shipping_enabled = Boolean(fsCb && fsCb.checked);
      body.free_shipping_threshold = body.free_shipping_enabled ? parseFloat((fsTh && fsTh.value) || '0') : 0;
      try {
        await api('/api/operator/profile', {
          method: 'POST',
          headers: { 'Content-Type': 'application/json' },
          body: JSON.stringify(body),
        });
        toast('Shop profile saved!', 'ok');
        await loadPrinters();
      } catch (err) { toast(err.message, 'err'); }
    });
  }

  // Step 2: Save CLI Bond Record (optional manual/CLI entry)
  var opBondFormEl = document.getElementById('opBondForm');
  if (opBondFormEl) {
    opBondFormEl.addEventListener('submit', async function (e) {
      e.preventDefault();
      var addrEl = document.getElementById('opBondAddr');
      var adaEl = document.getElementById('opBondAda');
      var txEl = document.getElementById('opBondTx');
      var body = {
        cardano_address: ((addrEl && addrEl.value) || '').trim(),
        bond_ada: parseFloat((adaEl && adaEl.value) || '0'),
        bond_tx_hash: ((txEl && txEl.value) || '').trim(),
      };
      try {
        var res = await api('/api/operator/bond', {
          method: 'POST',
          headers: { 'Content-Type': 'application/json' },
          body: JSON.stringify(body),
        });
        toast('Saved CLI bond record (Total: ' + res.account.total_locked_ada + ' ADA).', 'ok');
        await loadPrinters();
      } catch (err) { toast(err.message, 'err'); }
    });
  }

  function getSavedWalletKey() {
    var k = state.connectedWalletKey || '';
    try { if (!k) k = localStorage.getItem('adosia_wallet_key') || ''; } catch (_) {}
    return k;
  }

  async function getLiveCooldownPeriodText() {
    if (!window._adosiaCooldownMs) {
      try {
        var bp = await api('/api/cardano/blueprint');
        if (bp && bp.cooldown_ms) {
          window._adosiaCooldownMs = Number(bp.cooldown_ms);
          window._adosiaCardanoNetwork = bp.network_lower || 'preprod';
        }
      } catch (_) {}
    }
    var ms = Number(window._adosiaCooldownMs || 604800000);
    if (ms < 3600000) {
      var mins = Math.max(1, Math.round(ms / 60000));
      return mins + (mins === 1 ? ' minute' : ' minutes');
    }
    if (ms < 86400000) {
      var hrs = Math.max(1, Math.round(ms / 3600000));
      return hrs + (hrs === 1 ? ' hour' : ' hours');
    }
    var days = Math.max(1, Math.round(ms / 86400000));
    return days + (days === 1 ? ' day' : ' days');
  }

  function openConfirmModal(opts) {
    return new Promise(function (resolve) {
      var modal = document.getElementById('actionConfirmModal');
      var titleEl = document.getElementById('confirmModalTitle');
      var subEl = document.getElementById('confirmModalSub');
      var rowsEl = document.getElementById('confirmModalRows');
      var noteEl = document.getElementById('confirmModalNote');
      var cancelBtn = document.getElementById('btnConfirmCancel');
      var closeBtn = document.getElementById('btnCloseConfirmModal');
      var okBtn = document.getElementById('btnConfirmProceed');
      if (!modal || !okBtn) {
        resolve(true);
        return;
      }

      if (titleEl) titleEl.textContent = opts.title || 'Confirm Action';
      if (subEl) subEl.textContent = opts.subtitle || '';
      if (rowsEl) {
        var rows = opts.rows || [];
        rowsEl.style.display = rows.length ? 'flex' : 'none';
        rowsEl.innerHTML = rows.map(function (r) {
          var cls = 'confirm-row-v' + (r.mono ? ' mono' : '') + (r.tone ? (' ' + r.tone) : '');
          return '<div class="confirm-row"><span class="confirm-row-k">' + escapeHtml(r.label) + '</span><span class="' + cls + '">' + escapeHtml(r.value) + '</span></div>';
        }).join('');
      }
      if (noteEl) {
        if (opts.note) {
          noteEl.textContent = opts.note;
          noteEl.style.display = 'block';
        } else {
          noteEl.textContent = '';
          noteEl.style.display = 'none';
        }
      }
      okBtn.textContent = opts.confirmLabel || 'Confirm';
      okBtn.className = 'btn btn-sm ' + (opts.confirmTone === 'green' ? 'btn-green' : (opts.confirmTone === 'primary' ? 'btn-primary' : 'btn-danger'));

      var settled = false;
      function finish(val) {
        if (settled) return;
        settled = true;
        modal.classList.remove('open');
        document.removeEventListener('keydown', onKey);
        modal.removeEventListener('click', onBackdrop);
        okBtn.removeEventListener('click', onOk);
        if (cancelBtn) cancelBtn.removeEventListener('click', onCancel);
        if (closeBtn) closeBtn.removeEventListener('click', onCancel);
        resolve(val);
      }
      function onOk() { finish(true); }
      function onCancel() { finish(false); }
      function onBackdrop(e) { if (e.target === modal) finish(false); }
      function onKey(e) { if (e.key === 'Escape') finish(false); }

      okBtn.addEventListener('click', onOk);
      if (cancelBtn) cancelBtn.addEventListener('click', onCancel);
      if (closeBtn) closeBtn.addEventListener('click', onCancel);
      modal.addEventListener('click', onBackdrop);
      document.addEventListener('keydown', onKey);
      modal.classList.add('open');
    });
  }

  async function triggerWalletCooldown(pkh, addr, ada, btnEl) {
    var tail = addr ? (addr.slice(0, 12) + '...' + addr.slice(-10)) : (pkh.slice(0, 12) + '...');
    var cdPeriod = await getLiveCooldownPeriodText();
    var ok = await openConfirmModal({
      title: 'Close Bond Wallet',
      subtitle: 'Start the on-chain cooldown to unlock and withdraw this wallet\'s ADA bond.',
      rows: [
        { label: 'Bonded Amount', value: ada.toLocaleString() + ' ADA', tone: 'accent' },
        { label: 'Return Wallet', value: tail, mono: true },
        { label: 'Cooldown Period', value: cdPeriod, tone: 'warn' },
      ],
      note: 'Order routing for this bond pauses immediately so in-flight jobs clear. Once the ' + cdPeriod + ' cooldown completes on Cardano, 100% of your ' + ada.toLocaleString() + ' ADA returns directly to this wallet.',
      confirmLabel: 'Start Cooldown & Sign',
      confirmTone: 'danger',
    });
    if (!ok) return;
    var rec = document.getElementById('opWithdrawReceipt');
    var orig = btnEl ? btnEl.textContent : '';
    function setBusy(msg) {
      if (btnEl) {
        btnEl.disabled = true;
        btnEl.classList.add('is-busy');
        btnEl.innerHTML = '<span class="btn-spin" aria-hidden="true"></span><span>' + escapeHtml(msg) + '</span>';
      }
      if (rec) { rec.className = 'hw-status show'; rec.textContent = msg; }
    }
    try {
      var onChainTx = null;
      if (getDetectedCip30Wallets().length > 0 && window.AdosiaCardanoTx && typeof window.AdosiaCardanoTx.requestCooldownOnChain === 'function') {
        setBusy('Building Cooldown tx...');
        try {
          onChainTx = await window.AdosiaCardanoTx.requestCooldownOnChain({
            walletKey: getSavedWalletKey(),
            expectedPkh: pkh,
            expectedAddress: addr,
            onProgress: setBusy,
          });
        } catch (chainErr) {
          if (String(chainErr.message || '').indexOf('No live bond UTxO found') === -1) throw chainErr;
        }
      }
      await api('/api/operator/bond/cooldown', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({
          operator_pkh: pkh,
          unlock_time_ms: onChainTx ? onChainTx.unlockTimeMs : undefined,
          tx_hash: onChainTx ? onChainTx.txHash : '',
        }),
      });
      toast('Cooldown (' + cdPeriod + ') started for wallet ' + tail + ' (' + ada.toLocaleString() + ' ADA).', 'ok');
      if (rec && onChainTx && onChainTx.txHash) {
        rec.className = 'hw-status show ok';
        rec.innerHTML = 'On-chain Cooldown submitted for ' + ada.toLocaleString() + ' ADA (' + escapeHtml(cdPeriod) + ')! Tx: <a href="' + escapeHtml(onChainTx.explorerUrl) + '" target="_blank" rel="noopener" class="mono" style="color:#7dd3fc">' + escapeHtml(onChainTx.txHash.slice(0, 20)) + '...</a>';
      }
      await loadPrinters();
    } catch (err) {
      toast(err.message, 'err');
      if (rec) { rec.className = 'hw-status show err'; rec.textContent = err.message; }
    } finally {
      if (btnEl) { btnEl.disabled = false; btnEl.classList.remove('is-busy'); btnEl.textContent = orig; }
    }
  }

  async function triggerWalletCancelCooldown(pkh) {
    try {
      await api('/api/operator/bond/cancel-cooldown', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({ operator_pkh: pkh || '' }),
      });
      toast('Cooldown cancelled - wallet bond is Active again.', 'ok');
      await loadPrinters();
    } catch (err) { toast(err.message, 'err'); }
  }

  async function triggerWalletWithdraw(pkh, addr, ada, forceStaging, btnEl) {
    var tail = addr ? (addr.slice(0, 12) + '...' + addr.slice(-10)) : (pkh.slice(0, 12) + '...');
    var ok = await openConfirmModal({
      title: 'Withdraw ADA Bond',
      subtitle: 'Sign in your Cardano wallet to claim your unlocked bond principal.',
      rows: [
        { label: 'Withdraw Amount', value: ada.toLocaleString() + ' ADA', tone: 'good' },
        { label: 'Destination Wallet', value: tail, mono: true },
        { label: 'Status', value: 'Cooldown Complete', tone: 'good' },
      ],
      note: '100% of your ' + ada.toLocaleString() + ' ADA principal returns directly to this wallet. Your CIP-68 reputation NFT stays preserved on-chain.',
      confirmLabel: 'Withdraw ' + ada.toLocaleString() + ' ADA',
      confirmTone: 'green',
    });
    if (!ok) return;
    var rec = document.getElementById('opWithdrawReceipt');
    var orig = btnEl ? btnEl.textContent : '';
    function setBusy(txt) {
      if (btnEl) {
        btnEl.disabled = true;
        btnEl.classList.add('is-busy');
        btnEl.innerHTML = '<span class="btn-spin" aria-hidden="true"></span><span>' + escapeHtml(txt) + '</span>';
      }
      if (rec) { rec.className = 'hw-status show'; rec.textContent = txt; }
    }
    try {
      var onChainTx = null;
      if (!forceStaging && getDetectedCip30Wallets().length > 0 && window.AdosiaCardanoTx && typeof window.AdosiaCardanoTx.withdrawBondOnChain === 'function') {
        setBusy('Building Withdraw tx...');
        onChainTx = await window.AdosiaCardanoTx.withdrawBondOnChain({
          walletKey: getSavedWalletKey(),
          expectedPkh: pkh,
          expectedAddress: addr,
          onProgress: setBusy,
        });
      }
      var res = await api('/api/operator/bond/withdraw', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({
          operator_pkh: pkh,
          force_staging: !!forceStaging,
          tx_hash: onChainTx ? onChainTx.txHash : '',
        }),
      });
      toast('Withdrew ' + res.withdrawn_ada + ' ADA back to wallet ' + tail + '!', 'ok');
      if (rec) {
        rec.className = 'hw-status show ok';
        if (onChainTx && onChainTx.txHash) {
          rec.innerHTML = 'Withdrew ' + res.withdrawn_ada + ' ADA to ' + escapeHtml(tail) + '! Tx: <a href="' + escapeHtml(onChainTx.explorerUrl) + '" target="_blank" rel="noopener" class="mono" style="color:#7dd3fc">' + escapeHtml(onChainTx.txHash.slice(0, 20)) + '...</a>';
        } else {
          rec.textContent = 'Withdrew ' + res.withdrawn_ada + ' ADA to ' + (res.cardano_address || tail) + '.';
        }
      }
      await loadPrinters();
    } catch (err) {
      toast(err.message, 'err');
      if (rec) { rec.className = 'hw-status show err'; rec.textContent = err.message; }
    } finally {
      if (btnEl) { btnEl.disabled = false; btnEl.classList.remove('is-busy'); btnEl.textContent = orig; }
    }
  }

  var btnSyncMyBonds = document.getElementById('btnSyncMyBonds');
  if (btnSyncMyBonds) {
    btnSyncMyBonds.addEventListener('click', async function () {
      var orig = btnSyncMyBonds.textContent;
      btnSyncMyBonds.disabled = true;
      btnSyncMyBonds.classList.add('is-busy');
      btnSyncMyBonds.innerHTML = '<span class="btn-spin" aria-hidden="true"></span><span>Syncing...</span>';
      try {
        var extra = {};
        if (getDetectedCip30Wallets().length > 0 && window.AdosiaCardanoTx && typeof window.AdosiaCardanoTx.getConnectedWalletInfo === 'function') {
          try {
            var wInfo = await window.AdosiaCardanoTx.getConnectedWalletInfo(getSavedWalletKey());
            extra.connected_pkh = wInfo.operatorPkh || '';
            extra.connected_address = wInfo.walletAddress || '';
          } catch (_) {}
        }
        var res = await api('/api/operator/bond/sync', {
          method: 'POST',
          headers: { 'Content-Type': 'application/json' },
          body: JSON.stringify(extra),
        });
        toast('Synced ' + (res.synced_wallets || 0) + ' wallet bond(s) from Cardano (Total: ' + ((res.account && res.account.total_locked_ada) || 0) + ' ADA).', 'ok');
        await loadPrinters();
      } catch (err) {
        toast(err.message, 'err');
      } finally {
        btnSyncMyBonds.disabled = false;
        btnSyncMyBonds.classList.remove('is-busy');
        btnSyncMyBonds.textContent = orig;
      }
    });
  }

  async function runSyncWalletB(customAddr, triggerBtn) {
    var statusEl = document.getElementById('opWalletBStatus');
    var orig = triggerBtn ? triggerBtn.textContent : '';
    if (triggerBtn) {
      triggerBtn.disabled = true;
      triggerBtn.classList.add('is-busy');
      triggerBtn.innerHTML = '<span class="btn-spin" aria-hidden="true"></span><span>Syncing...</span>';
    }
    if (statusEl) {
      statusEl.className = 'hw-status show';
      statusEl.textContent = 'Checking live Wallet B balance on Cardano...';
    }
    try {
      var res = await api('/api/operator/wallet-b/sync', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify(customAddr ? { royalty_wallet_address: customAddr } : {}),
      });
      toast('Wallet B synced from Cardano: ' + Number(res.royalty_wallet_ada || 0).toFixed(2) + ' ADA.', 'ok');
      if (statusEl) {
        statusEl.className = 'hw-status show ok';
        statusEl.textContent = 'Live Wallet B balance on Cardano ' + String(res.network || 'preprod') + ': ' + Number(res.royalty_wallet_ada || 0).toFixed(2) + ' ADA.';
      }
      await loadPrinters();
    } catch (err) {
      toast(err.message, 'err');
      if (statusEl) {
        statusEl.className = 'hw-status show err';
        statusEl.textContent = err.message;
      }
    } finally {
      if (triggerBtn) {
        triggerBtn.disabled = false;
        triggerBtn.classList.remove('is-busy');
        triggerBtn.textContent = orig;
      }
    }
  }

  var btnSyncWalletB = document.getElementById('btnSyncWalletB');
  if (btnSyncWalletB) {
    btnSyncWalletB.addEventListener('click', function () {
      var inp = document.getElementById('opWalletBAddrInput');
      runSyncWalletB(inp ? inp.value.trim() : '', btnSyncWalletB);
    });
  }
  var opWalletBForm = document.getElementById('opWalletBForm');
  if (opWalletBForm) {
    opWalletBForm.addEventListener('submit', function (e) {
      e.preventDefault();
      var inp = document.getElementById('opWalletBAddrInput');
      var btn = document.getElementById('btnSaveWalletBAddr');
      runSyncWalletB(inp ? inp.value.trim() : '', btn);
    });
  }

  var btnAcctCd = document.getElementById('btnAcctCooldown');
  if (btnAcctCd) {
    btnAcctCd.addEventListener('click', async function () {
      var acctNow = state.operatorAccount || {};
      var activeWbs = (acctNow.wallet_bonds || []).filter(function (w) { return w.bond_status === 'Active' && Number(w.bond_ada || 0) > 0; });
      var totalBonded = Math.round(Number(acctNow.active_bond_ada || acctNow.bond_ada || 0));
      var cdPeriod = await getLiveCooldownPeriodText();
      var primaryAddr = (activeWbs[0] && activeWbs[0].cardano_address) || acctNow.cardano_address || '';
      var addrShort = primaryAddr ? (primaryAddr.slice(0, 12) + '...' + primaryAddr.slice(-10)) : 'Your bonded wallet';
      var rows = [
        { label: 'Total Bonded', value: totalBonded.toLocaleString() + ' ADA', tone: 'accent' },
        { label: activeWbs.length > 1 ? 'Wallets Closing' : 'Return Wallet', value: activeWbs.length > 1 ? (activeWbs.length + ' active wallets') : addrShort, mono: activeWbs.length <= 1 },
        { label: 'Cooldown Period', value: cdPeriod, tone: 'warn' },
      ];
      var noteTxt = activeWbs.length > 1
        ? ('All shop printers pause immediately. After the ' + cdPeriod + ' cooldown, each wallet withdraws 100% of its bonded ADA back to its own address.')
        : ('All shop printers pause immediately so in-flight orders clear. After the ' + cdPeriod + ' cooldown completes on Cardano, 100% of your ' + totalBonded.toLocaleString() + ' ADA (initial + top-ups) unlocks to withdraw.');
      var ok = await openConfirmModal({
        title: activeWbs.length > 1 ? 'Retire Entire Shop' : 'Retire Shop & Unlock Bond',
        subtitle: 'Confirm to start the on-chain cooldown in your Cardano wallet.',
        rows: rows,
        note: noteTxt,
        confirmLabel: 'Retire Shop & Sign',
        confirmTone: 'danger',
      });
      if (!ok) return;
      var rec = document.getElementById('opWithdrawReceipt');
      var origLabel = btnAcctCd.textContent;
      function setCdBusy(msg) {
        btnAcctCd.disabled = true;
        btnAcctCd.classList.add('is-busy');
        btnAcctCd.innerHTML = '<span class="btn-spin" aria-hidden="true"></span><span>' + escapeHtml(msg) + '</span>';
        if (rec) {
          rec.className = 'hw-status show';
          rec.textContent = msg;
        }
      }
      try {
        var onChainTx = null;
        var hasWallet = getDetectedCip30Wallets().length > 0;
        if (hasWallet && window.AdosiaCardanoTx && typeof window.AdosiaCardanoTx.requestCooldownOnChain === 'function') {
          setCdBusy('Building Plutus V3 Cooldown tx...');
          try {
            onChainTx = await window.AdosiaCardanoTx.requestCooldownOnChain({
              walletKey: getSavedWalletKey(),
              onProgress: function (m) { setCdBusy(m); },
            });
          } catch (chainErr) {
            if (String(chainErr.message || '').indexOf('No live bond UTxO found') === -1) {
              throw chainErr;
            }
          }
        }
        await api('/api/operator/bond/cooldown', {
          method: 'POST',
          headers: { 'Content-Type': 'application/json' },
          body: JSON.stringify({
            unlock_time_ms: onChainTx ? onChainTx.unlockTimeMs : undefined,
            tx_hash: onChainTx ? onChainTx.txHash : '',
          }),
        });
        toast('Cooldown (' + cdPeriod + ') started for your shop (' + totalBonded.toLocaleString() + ' ADA).', 'ok');
        if (rec && onChainTx && onChainTx.txHash) {
          var extraNote = activeWbs.length > 1
            ? ' (Note: switch wallets in Eternl and sign cooldown for each additional bonded wallet too.)'
            : '';
          rec.className = 'hw-status show ok';
          rec.innerHTML = 'On-chain Cooldown started (' + escapeHtml(cdPeriod) + ')! Tx: <a href="' + escapeHtml(onChainTx.explorerUrl) + '" target="_blank" rel="noopener" class="mono" style="color:#7dd3fc">' + escapeHtml(onChainTx.txHash.slice(0, 20)) + '...</a>' + escapeHtml(extraNote);
        }
        await loadPrinters();
      } catch (err) {
        toast(err.message, 'err');
        if (rec) {
          rec.className = 'hw-status show err';
          rec.textContent = err.message;
        }
      } finally {
        btnAcctCd.disabled = false;
        btnAcctCd.classList.remove('is-busy');
        btnAcctCd.textContent = origLabel;
      }
    });
  }

  var btnAcctCancelCd = document.getElementById('btnAcctCancelCooldown');
  if (btnAcctCancelCd) {
    btnAcctCancelCd.addEventListener('click', async function () {
      try {
        await api('/api/operator/bond/cancel-cooldown', {
          method: 'POST',
          headers: { 'Content-Type': 'application/json' },
          body: JSON.stringify({}),
        });
        toast('Cooldown cancelled! Your shop and printers are active again.', 'ok');
        await loadPrinters();
      } catch (err) { toast(err.message, 'err'); }
    });
  }

  async function triggerOperatorWithdraw(forceStaging) {
    var acctNow = state.operatorAccount || {};
    var amt = Math.round(Number(acctNow.bond_ada || acctNow.total_locked_ada || 0));
    var ok = await openConfirmModal({
      title: 'Withdraw ADA Bond',
      subtitle: 'Return 100% of your unlocked bond principal to your Cardano wallet.',
      rows: [
        { label: 'Withdraw Amount', value: amt.toLocaleString() + ' ADA', tone: 'good' },
        { label: 'Status', value: 'Cooldown Complete', tone: 'good' },
      ],
      note: 'Your shop will retire and 100% of your bonded ADA will return to your wallet.',
      confirmLabel: 'Withdraw ' + amt.toLocaleString() + ' ADA',
      confirmTone: 'green',
    });
    if (!ok) return;
    var rec = document.getElementById('opWithdrawReceipt');
    try {
      var res = await api('/api/operator/bond/withdraw', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({ force_staging: !!forceStaging }),
      });
      toast('Retired shop and returned ' + res.withdrawn_ada + ' ADA bond!', 'ok');
      if (rec) {
        rec.className = 'hw-status show ok';
        rec.textContent = 'Withdrew ' + res.withdrawn_ada + ' ADA to ' + (res.cardano_address || 'your Cardano wallet') + '.';
      }
      await loadPrinters();
    } catch (err) {
      toast(err.message, 'err');
      if (rec) {
        rec.className = 'hw-status show err';
        rec.textContent = err.message;
      }
    }
  }

  var btnAcctWd = document.getElementById('btnAcctWithdraw');
  if (btnAcctWd) btnAcctWd.addEventListener('click', function () { triggerOperatorWithdraw(false); });

  // ---------------------------------------------------------------------------
  // Live Cardano Plutus V3 CIP-30 Wallet Transaction Wiring (Koios + Lucid)
  // ---------------------------------------------------------------------------

  async function loadCardanoContractInfo() {
    var box = document.getElementById('opContractInfo');
    if (!box || box.dataset.loaded === '1') return;
    try {
      var bp = await api('/api/cardano/blueprint');
      if (!bp || !bp.ready) return;
      window._adosiaCardanoNetwork = bp.network_lower || 'preprod';
      window._adosiaCooldownMs = Number(bp.cooldown_ms || 604800000);
      var cdLabel = window._adosiaCooldownMs < 3600000
        ? (Math.round(window._adosiaCooldownMs / 60000) + 'm')
        : (Math.round(window._adosiaCooldownMs / 86400000) + 'd');
      window._adosiaCooldownLabel = cdLabel;
      box.dataset.loaded = '1';
      box.className = 'hw-status show';
      box.innerHTML =
        '<strong>Cardano ' + escapeHtml(bp.network) + ' Plutus V3 Contract Live (Koios)</strong> &middot; ' +
        'Cooldown: <strong>' + escapeHtml(cdLabel) + '</strong> &middot; ' +
        'Policy: <code class="mono">' + escapeHtml((bp.policy_id || '').slice(0, 16)) + '...</code> &middot; ' +
        'Script: <code class="mono">' + escapeHtml((bp.bond_script_address || '').slice(0, 22)) + '...</code>';
    } catch (_) {}
  }

  var pendingWalletCallback = null;

  function getDetectedCip30Wallets() {
    var known = [
      { id: 'eternl', label: 'Eternl' },
      { id: 'lace', label: 'Lace' },
      { id: 'vespr', label: 'Vespr' },
      { id: 'nami', label: 'Nami' },
      { id: 'yoroi', label: 'Yoroi' },
      { id: 'typhon', label: 'Typhon' },
      { id: 'flint', label: 'Flint' },
      { id: 'gerowallet', label: 'GeroWallet' },
    ];
    var found = [];
    if (!window.cardano) return found;
    known.forEach(function (item) {
      var apiObj = window.cardano[item.id];
      if (apiObj && typeof apiObj.enable === 'function') {
        found.push({
          id: item.id,
          name: item.label,
          icon: typeof apiObj.icon === 'string' ? apiObj.icon : '',
        });
      }
    });
    return found;
  }

  async function runLockBondOnChain(walletKey) {
    var btnLockOnChain = document.getElementById('btnLockBondOnChain');
    var rec = document.getElementById('opWithdrawReceipt');
    if (!window.AdosiaCardanoTx) {
      toast('Cardano transaction builder is still loading. Try again in a second.', 'err');
      return;
    }
    var alreadyBonded = isOperatorActivelyBonded();
    var minReq = alreadyBonded ? 10 : 200;
    var bondAda = parseFloat((document.getElementById('opBondAda') && document.getElementById('opBondAda').value) || '0');
    if (!bondAda || bondAda < minReq) {
      toast(alreadyBonded ? 'Enter a top-up amount (at least 10 ADA) before clicking Top Up.' : 'Minimum initial account bond is 200 ADA.', 'err');
      var inpFocus = document.getElementById('opBondAda');
      if (inpFocus) inpFocus.focus();
      return;
    }
    var acct = state.operatorAccount || {};
    var accountId = (acct.shop_name || (state.authUser && state.authUser.user_id) || 'ADOSIA-SHOP').toUpperCase().replace(/[^A-Z0-9-]+/g, '-').slice(0, 24);
    var shopRegs = getSelectedShopRegions();
    var regionCode = acct.region_code || (shopRegs.length ? shopRegs.join(',') : 'US');
    var prevBtnText = btnLockOnChain ? btnLockOnChain.textContent : 'Lock Bond';
    var bondInputEl = document.getElementById('opBondAda');
    var quickPills = document.querySelectorAll('.quick-bond-pill');

    function setBondBusy(stepText) {
      if (btnLockOnChain) {
        btnLockOnChain.disabled = true;
        btnLockOnChain.classList.add('is-busy');
        btnLockOnChain.innerHTML = '<span class="btn-spin" aria-hidden="true"></span><span>' + escapeHtml(stepText) + '</span>';
      }
      if (bondInputEl) bondInputEl.disabled = true;
      quickPills.forEach(function (p) { p.disabled = true; });
      if (rec) {
        rec.className = 'hw-status show';
        rec.textContent = stepText;
      }
    }

    setBondBusy('Connecting ' + walletKey.toUpperCase() + '...');
    try {
      state.connectedWalletKey = walletKey;
      try { localStorage.setItem('adosia_wallet_key', walletKey); } catch (_) {}
      var activeWb = (acct.wallet_bonds || []).find(function (w) {
        return w.bond_status === 'Active' && Number(w.bond_ada || 0) > 0;
      });
      var txRes = await window.AdosiaCardanoTx.lockBondOnChain({
        walletKey: walletKey,
        accountId: accountId,
        regionCode: regionCode,
        bondAda: bondAda,
        activeBondPkh: activeWb ? activeWb.operator_pkh : '',
        activeBondAddress: activeWb ? activeWb.cardano_address : '',
        expectTopUp: !!(activeWb && Number(activeWb.bond_ada || 0) > 0),
        onProgress: function (msg) { setBondBusy(msg); },
      });
      var fAddr = document.getElementById('opBondAddr');
      var fTx = document.getElementById('opBondTx');
      if (fAddr) fAddr.value = txRes.walletAddress || '';
      if (fTx) fTx.value = txRes.txHash || '';
      if (state.authUser && !state.authUser.cardano_address && txRes.walletAddress) {
        try {
          var ch = await api('/api/auth/wallet-challenge', { method: 'POST' });
          var wRes = await api('/api/auth/wallet-link', {
            method: 'POST',
            headers: { 'Content-Type': 'application/json' },
            body: JSON.stringify({
              cardano_address: txRes.walletAddress,
              challenge_token: ch.challenge_token,
              grant_operator: true,
            }),
          });
          if (wRes && wRes.user) state.authUser = wRes.user;
        } catch (_) {}
      }
      await api('/api/operator/bond', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({
          cardano_address: txRes.walletAddress,
          operator_pkh: txRes.operatorPkh,
          bond_ada: txRes.bondAda,
          cip68_asset_id: txRes.refUnit || '',
          bond_tx_hash: txRes.txHash,
        }),
      });
      toast('Submitted ' + txRes.action + ' on Cardano ' + txRes.network + '!', 'ok');
      if (rec) {
        rec.className = 'hw-status show ok';
        rec.innerHTML = 'On-chain ' + escapeHtml(txRes.action) + ' submitted (' + txRes.bondAda + ' ADA)! Tx: <a href="' + escapeHtml(txRes.explorerUrl) + '" target="_blank" rel="noopener" class="mono" style="color:#7dd3fc">' + escapeHtml(txRes.txHash.slice(0, 20)) + '...</a>';
      }
      if (bondInputEl) {
        bondInputEl.value = '';
        syncQuickBondPills('');
      }
      await loadPrinters();
      if (state.operatorAccount && state.operatorAccount.setup_steps && !state.operatorAccount.setup_steps.printers_done) {
        setOperatorWizardStep(3);
      }
    } catch (err) {
      toast(err.message, 'err');
      if (rec) {
        rec.className = 'hw-status show err';
        rec.textContent = err.message;
      }
    } finally {
      if (btnLockOnChain) {
        btnLockOnChain.disabled = false;
        btnLockOnChain.classList.remove('is-busy');
        updateBondCtaLabel();
      }
      if (bondInputEl) bondInputEl.disabled = false;
      quickPills.forEach(function (p) { p.disabled = false; });
    }
  }

  var btnLockOnChain = document.getElementById('btnLockBondOnChain');
  if (btnLockOnChain) {
    btnLockOnChain.addEventListener('click', async function () {
      var detected = getDetectedCip30Wallets();
      var savedKey = state.connectedWalletKey || '';
      try { if (!savedKey) savedKey = localStorage.getItem('adosia_wallet_key') || ''; } catch (_) {}
      var savedInstalled = detected.find(function (w) { return w.id === savedKey; });
      if (savedInstalled) {
        await runLockBondOnChain(savedInstalled.id);
        return;
      }
      if (detected.length === 1) {
        await runLockBondOnChain(detected[0].id);
        return;
      }
      if (detected.length > 1) {
        pendingWalletCallback = function (chosenKey) {
          runLockBondOnChain(chosenKey);
        };
        openWalletModal();
        return;
      }
      var rec = document.getElementById('opWithdrawReceipt');
      var msg = 'No Cardano browser wallet detected. Install Eternl, Lace, Vespr, or Nami and refresh this page.';
      toast(msg, 'err');
      if (rec) {
        rec.className = 'hw-status show err';
        rec.textContent = msg;
      }
    });
  }

  var btnWithdrawChain = document.getElementById('btnWithdrawOnChain');
  if (btnWithdrawChain) {
    btnWithdrawChain.addEventListener('click', async function () {
      var rec = document.getElementById('opWithdrawReceipt');
      if (!window.AdosiaCardanoTx) return;
      btnWithdrawChain.disabled = true;
      if (rec) {
        rec.className = 'hw-status show';
        rec.textContent = 'Building Plutus V3 Withdraw transaction and waiting for wallet signature...';
      }
      try {
        var txRes = await window.AdosiaCardanoTx.withdrawBondOnChain({
          walletKey: state.connectedWalletKey || localStorage.getItem('adosia_wallet_key') || '',
        });
        await api('/api/operator/bond/withdraw', {
          method: 'POST',
          headers: { 'Content-Type': 'application/json' },
          body: JSON.stringify({ force_staging: false }),
        });
        toast('Bond withdrawn on Cardano ' + txRes.network + '!', 'ok');
        if (rec) {
          rec.className = 'hw-status show ok';
          rec.innerHTML = 'On-chain Withdraw submitted! Tx: <a href="' + escapeHtml(txRes.explorerUrl) + '" target="_blank" rel="noopener" class="mono" style="color:#7dd3fc">' + escapeHtml(txRes.txHash.slice(0, 20)) + '...</a>';
        }
        await loadPrinters();
      } catch (err) {
        toast(err.message, 'err');
        if (rec) {
          rec.className = 'hw-status show err';
          rec.textContent = err.message;
        }
      } finally {
        btnWithdrawChain.disabled = false;
      }
    });
  }

  var btnDepositChain = document.getElementById('btnDepositPoolOnChain');
  if (btnDepositChain) {
    btnDepositChain.addEventListener('click', async function () {
      var box = document.getElementById('bpDepositOnChainStatus');
      if (!window.AdosiaCardanoTx) {
        toast('Cardano transaction builder is still loading. Try again in a second.', 'err');
        return;
      }
      var ticker = ((document.getElementById('bpAssetTicker') && document.getElementById('bpAssetTicker').value) || 'ADA').trim().toUpperCase();
      var amt = parseFloat(document.getElementById('bpDepositAda').value || '100');
      var rpp = parseFloat((document.getElementById('bpRewardPerPrint') && document.getElementById('bpRewardPerPrint').value) || '5');
      var dec = parseInt((document.getElementById('bpAssetDecimals') && document.getElementById('bpAssetDecimals').value) || '6', 10);
      var pid = ((document.getElementById('bpAssetPolicyId') && document.getElementById('bpAssetPolicyId').value) || '').trim();
      var aname = ((document.getElementById('bpAssetName') && document.getElementById('bpAssetName').value) || '').trim();
      var dname = ((document.getElementById('bpAssetDisplayName') && document.getElementById('bpAssetDisplayName').value) || ticker).trim();
      var notes = (document.getElementById('bpDepositNotes').value || '').trim();
      if (ticker !== 'ADA' && pid.length !== 56) {
        toast('Enter the 56-hex Cardano Policy ID for ' + ticker + ' to deposit on-chain (or use Advanced -> Record Pool Deposit for staging tests).', 'err');
        return;
      }
      btnDepositChain.disabled = true;
      if (box) {
        box.className = 'hw-status show';
        box.textContent = 'Building Plutus V3 ' + ticker + ' Bounty Pool deposit transaction and waiting for wallet signature...';
      }
      try {
        var txRes = await window.AdosiaCardanoTx.depositBountyPoolOnChain({
          walletKey: state.connectedWalletKey || localStorage.getItem('adosia_wallet_key') || '',
          amount: amt,
          amountAda: ticker === 'ADA' ? amt : 0,
          ticker: ticker,
          policyId: pid,
          assetNameHex: aname,
          decimals: isNaN(dec) ? 6 : dec,
          rewardPerPrint: rpp,
        });
        document.getElementById('bpDepositTx').value = txRes.txHash || '';
        await api('/api/bounty-pool/deposit', {
          method: 'POST',
          headers: { 'Content-Type': 'application/json' },
          body: JSON.stringify({
            ticker: ticker,
            display_name: dname,
            policy_id: pid,
            asset_name: aname,
            decimals: isNaN(dec) ? 6 : dec,
            amount: amt,
            amount_ada: ticker === 'ADA' ? amt : 0,
            reward_per_print: rpp,
            cardano_address: txRes.walletAddress,
            tx_hash: txRes.txHash,
            notes: notes || ('On-chain ' + txRes.network + ' ' + ticker + ' deposit'),
          }),
        });
        toast('Deposited ' + fmtTokenAmt(amt) + ' ' + ticker + ' (' + fmtTokenAmt(rpp) + '/print) on Cardano ' + txRes.network + '!', 'ok');
        if (box) {
          box.className = 'hw-status show ok';
          box.innerHTML = 'Deposited ' + escapeHtml(fmtTokenAmt(amt)) + ' ' + escapeHtml(ticker) + ' on-chain! Tx: <a href="' + escapeHtml(txRes.explorerUrl) + '" target="_blank" rel="noopener" class="mono" style="color:#7dd3fc">' + escapeHtml(txRes.txHash.slice(0, 20)) + '...</a>';
        }
        await loadBountyPool();
      } catch (err) {
        toast(err.message, 'err');
        if (box) {
          box.className = 'hw-status show err';
          box.textContent = err.message;
        }
      } finally {
        btnDepositChain.disabled = false;
      }
    });
  }

  // Step 3: Dead-Simple 10-Second Add Printer
  var printerFormEl = document.getElementById('printerForm');
  if (printerFormEl) {
    printerFormEl.addEventListener('submit', async function (e) {
      e.preventDefault();
      var fd = new FormData(printerFormEl);
      var body = { printer_driver: 'manual' };
      var mats = [];
      fd.forEach(function (v, k) {
        if (k === 'mat_opt') mats.push(v);
        else if (k === 'multi_color_capable') body.multi_color_capable = true;
        else body[k] = v;
      });
      body.supported_materials = mats;
      body.multi_color_capable = Boolean(body.multi_color_capable);
      try {
        var res = await api('/api/printers', {
          method: 'POST',
          headers: { 'Content-Type': 'application/json' },
          body: JSON.stringify(body),
        });
        toast('Added ' + res.printer.display_name + ' to your shop!', 'ok');
        printerFormEl.reset();
        await loadPrinters();
      } catch (err) {
        toast(err.message, 'err');
      }
    });
  }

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
        color_mode: state.colorMode || 'single',
        accent_color: state.colorMode && state.colorMode !== 'single' ? state.accentColor.id : '',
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
    if (rail === 'riverark' && state.activeOrderResp && state.activeOrderResp.payment && state.activeOrderResp.payment.bolt11_qr && window.riverarkQR) {
      window.riverarkQR.draw(document.getElementById('qrCanvas'), state.activeOrderResp.payment.bolt11_qr);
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

  var btnDesPickIconEl = document.getElementById('btnDesPickIcon');
  if (btnDesPickIconEl) {
    btnDesPickIconEl.addEventListener('click', function () {
      var inp = document.getElementById('desIconInput');
      if (inp) inp.click();
    });
  }
  var desIconInpEl = document.getElementById('desIconInput');
  if (desIconInpEl) {
    desIconInpEl.addEventListener('change', function (e) {
      if (e.target.files && e.target.files[0]) uploadCornerBadgeIcon(e.target.files[0]);
    });
  }
  var btnUpOpIconEl = document.getElementById('btnUploadOpIcon');
  if (btnUpOpIconEl) {
    btnUpOpIconEl.addEventListener('click', function () {
      var inp = document.getElementById('opIconInput');
      if (inp) inp.click();
    });
  }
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
        'Save $' + dr.riverark_savings_usd.toFixed(2) + ' when you pay with Bitcoin or Cash App' +
        (waiver > 0 ? ' - includes $0 Creator Fee (-$' + waiver.toFixed(2) + ') on RiverArk designs!' : '!');
    }
    document.getElementById('cardRailBreakdown').textContent =
      'Order $' + dr.base_usd.toFixed(2) + ' + $' + dr.card_processing_usd.toFixed(2) + ' ($1.00 + 2% card & chargeback protection fee).';
    document.getElementById('riverarkSavingsNote').textContent =
      'Save $' + dr.riverark_savings_usd.toFixed(2) + ' vs Card: 2% off (-$' + (dr.riverark_discount_usd || 0).toFixed(2) + ')' +
      (waiver > 0 ? ' + $0 RiverArk Creator Fee (-$' + waiver.toFixed(2) + ')' : '') +
      ' + $0 card fee - pay with Bitcoin, Cash App, or Strike';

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
      if (target === 'qc') loadBountyPool();
    });
  });

  var selectedBatchOrderIds = {};

  function updateQueueBatchBar() {
    var bar = document.getElementById('queueBatchBar');
    var cntEl = document.getElementById('queueBatchCount');
    var dlBtn = document.getElementById('btnDownloadBatchOrdersZip');
    var eligible = (state.orders || []).filter(function (o) {
      return o.payment_status === 'paid' && o.fulfillment_status !== 'shipped' &&
        o.fulfillment_status !== 'slashed_missed_deadline' && o.fulfillment_status !== 'refunded_by_operator';
    });
    if (bar) bar.style.display = eligible.length ? 'flex' : 'none';
    var chosen = eligible.filter(function (o) { return !!selectedBatchOrderIds[o.order_id]; });
    var totalG = chosen.reduce(function (a, o) { return a + Number(o.filament_grams || 0); }, 0);
    if (cntEl) {
      cntEl.textContent = chosen.length
        ? (chosen.length + ' order' + (chosen.length > 1 ? 's' : '') + ' selected for combined bed plate (~' + Math.round(totalG) + 'g)')
        : 'Select 1 or more paid orders to nest onto one build plate';
    }
    if (dlBtn) {
      dlBtn.disabled = chosen.length === 0;
      dlBtn.textContent = chosen.length
        ? ('Download Combined Bed Plate (' + chosen.length + ' .ZIP)')
        : 'Download Combined Bed Plate (.ZIP)';
    }
  }

  var btnSelSameMat = document.getElementById('btnBatchSelectSameMat');
  if (btnSelSameMat) {
    btnSelSameMat.addEventListener('click', function () {
      var eligible = (state.orders || []).filter(function (o) {
        return o.payment_status === 'paid' && o.fulfillment_status !== 'shipped' &&
          o.fulfillment_status !== 'slashed_missed_deadline' && o.fulfillment_status !== 'refunded_by_operator';
      });
      if (!eligible.length) return;
      var anchor = eligible.find(function (o) { return !!selectedBatchOrderIds[o.order_id]; }) || eligible[0];
      var targetMat = String(anchor.material || 'PETG').toUpperCase();
      var targetCol = String(anchor.color || 'obsidian').toLowerCase();
      selectedBatchOrderIds = {};
      var matched = 0;
      eligible.forEach(function (o) {
        if (String(o.material || 'PETG').toUpperCase() === targetMat && String(o.color || 'obsidian').toLowerCase() === targetCol) {
          selectedBatchOrderIds[o.order_id] = true;
          matched += 1;
        }
      });
      document.querySelectorAll('[data-batch-order]').forEach(function (cb) {
        cb.checked = !!selectedBatchOrderIds[cb.dataset.batchOrder];
      });
      updateQueueBatchBar();
      toast('Selected ' + matched + ' ' + targetMat + ' (' + targetCol + ') order' + (matched > 1 ? 's' : '') + ' for one bed plate.', 'ok');
    });
  }

  var btnClearBatch = document.getElementById('btnBatchClearOrders');
  if (btnClearBatch) {
    btnClearBatch.addEventListener('click', function () {
      selectedBatchOrderIds = {};
      document.querySelectorAll('[data-batch-order]').forEach(function (cb) { cb.checked = false; });
      updateQueueBatchBar();
    });
  }

  var btnDlBatchOrders = document.getElementById('btnDownloadBatchOrdersZip');
  if (btnDlBatchOrders) {
    btnDlBatchOrders.addEventListener('click', async function () {
      var ids = Object.keys(selectedBatchOrderIds).filter(function (k) { return selectedBatchOrderIds[k]; });
      if (!ids.length) return;
      btnDlBatchOrders.disabled = true;
      try {
        await downloadZipFromPost('/api/orders/batch-stl-bundle', { order_ids: ids }, 'adosia-bed-plate-' + ids.length + '-orders.zip');
        toast('Downloaded combined bed plate ZIP for ' + ids.length + ' orders + sorting sheet!', 'ok');
      } catch (e) { toast(e.message, 'err'); }
      finally { updateQueueBatchBar(); }
    });
  }

  function renderOrders() {
    var wrap = document.getElementById('ordersList');
    updateQueueBatchBar();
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
      var canBatch = paid && !shipped && !slashed && !refunded;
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
      var batchChkHtml = canBatch
        ? '<label class="order-batch-check" title="Include on combined print bed plate"><input type="checkbox" data-batch-order="' + escapeHtml(o.order_id) + '"' + (selectedBatchOrderIds[o.order_id] ? ' checked' : '') + ' />Bed</label>'
        : '';

      var card = document.createElement('div');
      card.className = 'order-card';
      card.innerHTML =
        '<div class="order-head">' +
          '<div>' +
            batchChkHtml +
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
                '<div style="font-size:0.75rem;color:var(--text-2);margin-top:3px">CIP-68 + ' + (o.royalty_ada || 0) + ' ADA Royalty + ' + (Number(o.oracle_fee_ada || 1).toFixed(2).replace(/\.00$/, '')) + ' ADA Adosia Delivery Fee Signed</div>' +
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
                      '<button class="btn btn-green btn-sm" data-ship="' + escapeHtml(o.order_id) + '">Mark Shipped (' + (Number(o.oracle_fee_ada || 1).toFixed(2).replace(/\.00$/, '')) + ' ADA Fee)</button>' +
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
                  : '<div style="color:var(--text-3)">Awaiting payment (Visa / Apple Pay, Bitcoin, or Cash App).</div>'
            ) +
          '</div>' +
        '</div>';
      wrap.appendChild(card);
    });

    wrap.querySelectorAll('[data-batch-order]').forEach(function (cb) {
      cb.addEventListener('change', function () {
        if (cb.checked) selectedBatchOrderIds[cb.dataset.batchOrder] = true;
        else delete selectedBatchOrderIds[cb.dataset.batchOrder];
        updateQueueBatchBar();
      });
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
          toast('Shipped ' + oid + ' & signed atomic Plutus V3 CIP-68 + Designer Royalty + 1 ADA Adosia Delivery Fee proof!', 'ok');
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
    var acct = state.operatorAccount || {};
    var st = acct.setup_steps || {};
    if (st.ready) {
      strip.style.display = 'none';
      strip.innerHTML = '';
      return;
    }
    var missing = [];
    if (!st.shop_done) missing.push('Shop Profile');
    if (!st.bond_done) missing.push('ADA Bond');
    if (!st.printers_done) missing.push('Printer');
    strip.style.display = 'flex';
    strip.innerHTML =
      '<span>Finish setting up <strong>' + escapeHtml(missing.join(', ')) + '</strong> in My Shop to start receiving orders.</span>' +
      '<button type="button" class="btn btn-cta btn-sm" style="width:auto;padding:6px 14px" id="btnReadyGoShop">Open My Shop &rarr;</button>';
    var goShop = document.getElementById('btnReadyGoShop');
    if (goShop) goShop.addEventListener('click', function () { switchTab('fleet'); });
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
          '<div>&bull; <strong>Direct USD Payouts:</strong> Receive 100% direct USD via Stripe Connect &amp; riverArk (Verified Cash App &amp; Bitcoin).</div>' +
          '<div>&bull; <strong>Refundable Cardano Bond:</strong> Lock one non-custodial ADA bond (min 200 ADA) for your entire shop and reclaim 100% of your principal whenever you retire.</div>' +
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
          await loadPrinters();
          switchTab(getDefaultOperatorTab());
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

  // ---------------------------------------------------------------------------
  // Lifetime Digital .STL Download Licensing (Personal & Commercial)
  // ---------------------------------------------------------------------------

  var pdpSelectedLicenseTier = 'personal';
  var activeLicItem = null;
  var activeLicCartItems = null;
  var activeLicTier = 'personal';
  var activeLicOrder = null;
  var licPollTimer = null;

  function renderPdpDigitalLicenseCard(item) {
    var box = document.getElementById('pdpDigitalLicenseBox');
    var tiersWrap = document.getElementById('pdpLicenseTiers');
    var addCartLbl = document.getElementById('btnAddStlCartLbl');
    var buyLbl = document.getElementById('btnBuyStlLicenseLbl');
    var ed = document.getElementById('pdpOwnerLicenseEditor');
    if (!item) return;

    var pUsd = Number(item.personal_download_usd || 0);
    var cUsd = Number(item.commercial_license_usd || 0);
    if (ed) {
      var canEdit = Boolean(state.isAdmin || (state.authUser && item.designer_user_id && item.designer_user_id === state.authUser.user_id));
      ed.style.display = canEdit ? 'block' : 'none';
      if (canEdit) {
        var ep = document.getElementById('pdpEditPersUsd');
        var ec = document.getElementById('pdpEditCommUsd');
        if (ep) ep.value = pUsd > 0 ? String(pUsd) : '';
        if (ec) ec.value = cUsd > 0 ? String(cUsd) : '';
      }
    }

    var quickStlBtn = document.getElementById('btnQuickBuyStl');
    var quickStlPrice = document.getElementById('btnQuickStlPrice');
    if (!box || !tiersWrap) return;
    if (pUsd <= 0 && cUsd <= 0) {
      box.style.display = 'none';
      if (quickStlBtn) quickStlBtn.style.display = 'none';
      return;
    }
    box.style.display = 'flex';
    if (pdpSelectedLicenseTier === 'personal' && pUsd <= 0) pdpSelectedLicenseTier = 'commercial';
    if (pdpSelectedLicenseTier === 'commercial' && cUsd <= 0) pdpSelectedLicenseTier = 'personal';
    var chosenPrice = pdpSelectedLicenseTier === 'commercial' ? cUsd : pUsd;
    if (quickStlBtn) quickStlBtn.style.display = 'inline-flex';
    if (quickStlPrice) quickStlPrice.textContent = '$' + chosenPrice.toFixed(2);

    var pills = [];
    if (pUsd > 0) {
      pills.push(
        '<button type="button" class="stl-tier-pill' + (pdpSelectedLicenseTier === 'personal' ? ' active' : '') + '" data-pdp-lictier="personal">' +
          '<strong>Personal Lifetime</strong>' +
          '<span class="stl-tier-price num">$' + pUsd.toFixed(2) + '</span>' +
          '<small>Non-commercial home printing</small>' +
        '</button>'
      );
    }
    if (cUsd > 0) {
      pills.push(
        '<button type="button" class="stl-tier-pill' + (pdpSelectedLicenseTier === 'commercial' ? ' active' : '') + '" data-pdp-lictier="commercial">' +
          '<strong>Commercial Lifetime</strong>' +
          '<span class="stl-tier-price num">$' + cUsd.toFixed(2) + '</span>' +
          '<small>Maker / print shop sales rights</small>' +
        '</button>'
      );
    }
    tiersWrap.innerHTML = pills.join('');
    tiersWrap.querySelectorAll('[data-pdp-lictier]').forEach(function (btn) {
      btn.addEventListener('click', function () {
        pdpSelectedLicenseTier = btn.dataset.pdpLictier;
        renderPdpDigitalLicenseCard(item);
      });
    });
    var pickerSub = document.getElementById('stlPickerSubtitle');
    if (pickerSub && item.name) {
      pickerSub.textContent = item.name + ' - Instant .ZIP download + license certificate (Bitcoin, Cash App, Card, or ADO)';
    }
    if (addCartLbl) {
      addCartLbl.textContent = '+ Add ' + (pdpSelectedLicenseTier === 'commercial' ? 'Commercial' : 'Personal') + ' .STL - $' + chosenPrice.toFixed(2);
    }
    if (buyLbl) {
      buyLbl.textContent = 'Buy Now';
    }
  }

  function openStlPickerModal(item) {
    var m = document.getElementById('stlPickerModal');
    if (!m || !item) return;
    renderPdpDigitalLicenseCard(item);
    m.classList.add('open');
  }
  function closeStlPickerModal() {
    var m = document.getElementById('stlPickerModal');
    if (m) m.classList.remove('open');
  }
  var btnCloseStlPicker = document.getElementById('btnCloseStlPickerModal');
  if (btnCloseStlPicker) btnCloseStlPicker.addEventListener('click', closeStlPickerModal);
  var stlPickerBackdrop = document.getElementById('stlPickerModal');
  if (stlPickerBackdrop) {
    stlPickerBackdrop.addEventListener('click', function (e) {
      if (e.target === e.currentTarget) closeStlPickerModal();
    });
  }

  var btnBuyStlEl = document.getElementById('btnBuyStlLicense');
  if (btnBuyStlEl) {
    btnBuyStlEl.addEventListener('click', function () {
      var item = currentItem();
      closeStlPickerModal();
      if (item) openLicenseCheckoutModal(item, pdpSelectedLicenseTier);
    });
  }
  var btnAddStlCardEl = document.getElementById('btnAddStlToCartCard');
  if (btnAddStlCardEl) {
    btnAddStlCardEl.addEventListener('click', function () {
      var item = currentItem();
      if (item && addStlToCart(item, pdpSelectedLicenseTier)) {
        closeStlPickerModal();
        document.getElementById('cartDrawerBackdrop').classList.add('open');
      }
    });
  }
  var btnQuickStlEl = document.getElementById('btnQuickBuyStl');
  if (btnQuickStlEl) {
    btnQuickStlEl.addEventListener('click', function () {
      var item = currentItem();
      if (item) openStlPickerModal(item);
    });
  }

  var btnSavePdpLicEl = document.getElementById('btnSavePdpLicensePricing');
  if (btnSavePdpLicEl) {
    btnSavePdpLicEl.addEventListener('click', async function () {
      var item = currentItem();
      if (!item) return;
      try {
        var res = await api('/api/designs/license-pricing', {
          method: 'POST',
          headers: { 'Content-Type': 'application/json' },
          body: JSON.stringify({
            design_key: itemKey(item),
            personal_download_usd: parseFloat((document.getElementById('pdpEditPersUsd') && document.getElementById('pdpEditPersUsd').value) || '0') || 0,
            commercial_license_usd: parseFloat((document.getElementById('pdpEditCommUsd') && document.getElementById('pdpEditCommUsd').value) || '0') || 0,
          }),
        });
        state.selectedItemObj = res.item;
        invalidateCatalogCache();
        renderPdpDigitalLicenseCard(res.item);
        toast('Saved .STL download pricing!', 'ok');
      } catch (err) { toast(err.message, 'err'); }
    });
  }

  function stopLicPolling() {
    if (licPollTimer) {
      clearInterval(licPollTimer);
      licPollTimer = null;
    }
  }

  function closeLicenseCheckoutModal() {
    stopLicPolling();
    var m = document.getElementById('licenseCheckoutModal');
    if (m) m.classList.remove('open');
  }

  function renderLicModalTierStep() {
    if (!activeLicItem) return;
    var pUsd = Number(activeLicItem.personal_download_usd || 0);
    var cUsd = Number(activeLicItem.commercial_license_usd || 0);
    if (activeLicTier === 'personal' && pUsd <= 0) activeLicTier = 'commercial';
    if (activeLicTier === 'commercial' && cUsd <= 0) activeLicTier = 'personal';
    var wrap = document.getElementById('licTierPicker');
    var pills = [];
    if (pUsd > 0) {
      pills.push(
        '<button type="button" class="stl-tier-pill' + (activeLicTier === 'personal' ? ' active' : '') + '" data-mod-lictier="personal">' +
          '<strong>Personal Lifetime</strong>' +
          '<span class="stl-tier-price num">$' + pUsd.toFixed(2) + '</span>' +
          '<small>Non-commercial printing</small>' +
        '</button>'
      );
    }
    if (cUsd > 0) {
      pills.push(
        '<button type="button" class="stl-tier-pill' + (activeLicTier === 'commercial' ? ' active' : '') + '" data-mod-lictier="commercial">' +
          '<strong>Commercial Lifetime</strong>' +
          '<span class="stl-tier-price num">$' + cUsd.toFixed(2) + '</span>' +
          '<small>Unlimited physical sales</small>' +
        '</button>'
      );
    }
    if (wrap) {
      wrap.innerHTML = pills.join('');
      wrap.querySelectorAll('[data-mod-lictier]').forEach(function (btn) {
        btn.addEventListener('click', function () {
          activeLicTier = btn.dataset.modLictier;
          renderLicModalTierStep();
        });
      });
    }
    var note = document.getElementById('licRightsNote');
    if (note) {
      note.innerHTML = activeLicTier === 'commercial'
        ? '<strong>Commercial Maker Lifetime License:</strong> Perpetual rights to download and commercially print &amp; sell physical copies of this design. Includes a signed license certificate inside the .ZIP and permanent access in your panel.'
        : '<strong>Personal Lifetime License:</strong> Perpetual rights to download and 3D print this design for personal, non-commercial use. Includes permanent download access in your panel.';
    }
  }

  function showLicDoneStep(lic, batchLicenses) {
    stopLicPolling();
    document.getElementById('licStepSelect').style.display = 'none';
    document.getElementById('licStepPay').style.display = 'none';
    document.getElementById('licStepDone').style.display = 'block';

    var list = (Array.isArray(batchLicenses) && batchLicenses.length) ? batchLicenses : [lic];

    // Remove any paid .STL designs from the shopping cart automatically
    var paidKeys = {};
    list.forEach(function (r) { if (r && r.design_key) paidKeys[r.design_key] = true; });
    if (Object.keys(paidKeys).length) {
      var beforeLen = state.cart.length;
      state.cart = state.cart.filter(function (c) {
        return !(c.cart_kind === 'stl' && paidKeys[c.design_key]);
      });
      if (state.cart.length !== beforeLen) {
        saveCart();
        renderCartDrawer();
      }
    }

    var titleEl = document.getElementById('licDoneTitle');
    var listEl = document.getElementById('licDoneList');
    var dl = document.getElementById('btnLicDownloadZip');

    if (list.length > 1) {
      if (titleEl) titleEl.textContent = list.length + ' Lifetime .STL Licenses Unlocked';
      document.getElementById('licDoneMeta').innerHTML =
        'All ' + list.length + ' .STL downloads are unlocked and saved permanently under <strong>My STL Licenses</strong> in your panel.';
      if (dl) dl.style.display = 'none';
      if (listEl) {
        listEl.style.display = 'flex';
        listEl.innerHTML = list.map(function (r) {
          var tLbl = r.license_tier === 'commercial' ? 'Commercial Lifetime' : 'Personal Lifetime';
          return '<div class="lic-done-item">' +
            '<div class="lic-done-item-info">' +
              '<strong>' + escapeHtml(r.item_name || r.design_key) + '</strong>' +
              '<span>' + escapeHtml(tLbl) + ' &middot; ' + escapeHtml(r.license_id) + '</span>' +
            '</div>' +
            '<a class="btn btn-cta btn-sm" style="width:auto;padding:6px 11px;white-space:nowrap" href="' + escapeHtml(r.download_url || '#') + '">Download .ZIP</a>' +
          '</div>';
        }).join('');
      }
    } else {
      var one = list[0] || lic;
      if (titleEl) titleEl.textContent = 'Lifetime License Unlocked';
      var tierLbl = one.license_tier === 'commercial' ? 'Commercial Maker Lifetime License' : 'Personal Lifetime License';
      document.getElementById('licDoneMeta').innerHTML =
        '<strong>' + escapeHtml(one.item_name) + '</strong><br/>' +
        escapeHtml(tierLbl) + ' &middot; ID <code class="mono">' + escapeHtml(one.license_id) + '</code><br/>' +
        'Saved permanently under <strong>My STL Licenses</strong> in your panel.';
      if (listEl) { listEl.style.display = 'none'; listEl.innerHTML = ''; }
      if (dl) {
        dl.style.display = 'inline-flex';
        dl.href = one.download_url || '#';
      }
    }
    loadMyLicenses();
  }

  function openLicenseCheckoutModal(item, preferredTier) {
    if (!item) return;
    stopLicPolling();
    activeLicItem = item;
    activeLicCartItems = null;
    activeLicTier = preferredTier || (Number(item.personal_download_usd || 0) > 0 ? 'personal' : 'commercial');
    activeLicOrder = null;

    var prevEl = document.getElementById('licCartItemsPreview');
    if (prevEl) { prevEl.style.display = 'none'; prevEl.innerHTML = ''; }
    var pickerEl = document.getElementById('licTierPicker');
    if (pickerEl) pickerEl.style.display = '';

    document.getElementById('licModalTitle').textContent = item.name;
    document.getElementById('licModalSub').textContent =
      'Direct payout to ' + (item.designer_handle || 'Designer') + ' · Lifetime .STL + certificate';
    document.getElementById('licStepSelect').style.display = 'block';
    document.getElementById('licStepPay').style.display = 'none';
    document.getElementById('licStepDone').style.display = 'none';

    var nInp = document.getElementById('licBuyerName');
    var eInp = document.getElementById('licBuyerEmail');
    if (nInp && state.authUser) nInp.value = state.authUser.display_name || '';
    if (eInp && state.authUser) eInp.value = state.authUser.email || '';

    renderLicModalTierStep();
    document.getElementById('licenseCheckoutModal').classList.add('open');
  }

  function openLicenseCartCheckoutModal(stlItems) {
    if (!Array.isArray(stlItems) || !stlItems.length) return;
    if (stlItems.length === 1) {
      var one = stlItems[0];
      openLicenseCheckoutModal({
        item_type: one.item_type || 'single',
        kit_id: one.kit_id || '',
        model_id: one.model_id || '',
        pack_id: one.item_type === 'pack' ? one.model_id : '',
        name: one.name,
        designer_handle: one.designer_handle || 'RiverArk Official',
        personal_download_usd: one.personal_download_usd,
        commercial_license_usd: one.commercial_license_usd,
      }, one.license_tier);
      return;
    }

    stopLicPolling();
    activeLicItem = null;
    activeLicCartItems = stlItems.slice();
    activeLicOrder = null;

    var totalUsd = round2(activeLicCartItems.reduce(function (acc, it) {
      return acc + Number(it.unit_price_usd || 0);
    }, 0));

    document.getElementById('licModalTitle').textContent = 'Checkout ' + activeLicCartItems.length + ' Lifetime .STL Downloads';
    document.getElementById('licModalSub').textContent = '1 unified payment · Instant .ZIP downloads + certificates';
    document.getElementById('licStepSelect').style.display = 'block';
    document.getElementById('licStepPay').style.display = 'none';
    document.getElementById('licStepDone').style.display = 'none';

    var pickerEl = document.getElementById('licTierPicker');
    if (pickerEl) pickerEl.style.display = 'none';

    var prevEl = document.getElementById('licCartItemsPreview');
    if (prevEl) {
      prevEl.style.display = 'flex';
      prevEl.innerHTML = activeLicCartItems.map(function (it) {
        var tLbl = it.license_tier === 'commercial' ? 'Commercial' : 'Personal';
        return '<div class="lic-cart-preview-row">' +
          '<div style="min-width:0;flex:1">' +
            '<strong>' + escapeHtml(it.name) + '</strong> ' +
            '<span class="badge ' + (it.license_tier === 'commercial' ? 'green' : 'blue') + '" style="font-size:0.62rem;padding:1px 6px">' + tLbl + '</span>' +
          '</div>' +
          '<span class="num" style="color:#7dd3fc;font-weight:700">$' + Number(it.unit_price_usd || 0).toFixed(2) + '</span>' +
        '</div>';
      }).join('') +
      '<div class="lic-cart-preview-total"><span>Total (' + activeLicCartItems.length + ' .STL files)</span><span class="num">$' + totalUsd.toFixed(2) + ' USD</span></div>';
    }

    var note = document.getElementById('licRightsNote');
    if (note) {
      note.innerHTML = '<strong>Lifetime Digital Licenses:</strong> Every .STL in this checkout unlocks immediately after payment with a signed license certificate and permanent download access in your panel.';
    }

    var nInp = document.getElementById('licBuyerName');
    var eInp = document.getElementById('licBuyerEmail');
    if (nInp && state.authUser) nInp.value = state.authUser.display_name || '';
    if (eInp && state.authUser) eInp.value = state.authUser.email || '';

    document.getElementById('licenseCheckoutModal').classList.add('open');
  }

  var btnStartLicEl = document.getElementById('btnStartLicCheckout');
  if (btnStartLicEl) {
    btnStartLicEl.addEventListener('click', async function () {
      if (!activeLicItem && !(activeLicCartItems && activeLicCartItems.length)) return;
      btnStartLicEl.disabled = true;
      try {
        var bName = (document.getElementById('licBuyerName') && document.getElementById('licBuyerName').value.trim()) || '';
        var bEmail = (document.getElementById('licBuyerEmail') && document.getElementById('licBuyerEmail').value.trim()) || '';
        var res;
        if (activeLicCartItems && activeLicCartItems.length > 1) {
          res = await api('/api/licenses/cart-checkout', {
            method: 'POST',
            headers: { 'Content-Type': 'application/json' },
            body: JSON.stringify({
              items: activeLicCartItems.map(function (it) {
                return { design_key: it.design_key, license_tier: it.license_tier || 'personal' };
              }),
              buyer_name: bName,
              buyer_email: bEmail,
            }),
          });
        } else {
          res = await api('/api/licenses/checkout', {
            method: 'POST',
            headers: { 'Content-Type': 'application/json' },
            body: JSON.stringify({
              design_key: itemKey(activeLicItem),
              license_tier: activeLicTier,
              buyer_name: bName,
              buyer_email: bEmail,
            }),
          });
        }
        activeLicOrder = res;
        var lic = res.license;
        var pay = res.payment || {};
        var dr = pay.dual_rail || {};
        var batchCnt = Number(res.batch_count || (res.licenses && res.licenses.length) || 1);
        var payTotalUsd = Number(res.batch_total_usd != null ? res.batch_total_usd : (lic.price_usd || 0));
        document.getElementById('licStepSelect').style.display = 'none';
        document.getElementById('licStepPay').style.display = 'block';
        document.getElementById('licPayHeader').innerHTML =
          '<span><strong>' + (batchCnt > 1 ? (batchCnt + ' Lifetime .STL Licenses') : (lic.license_tier === 'commercial' ? 'Commercial Lifetime' : 'Personal Lifetime')) + '</strong></span>' +
          '<strong class="num" style="color:#7dd3fc">$' + payTotalUsd.toFixed(2) + ' ' + escapeHtml(lic.currency || 'USD') + '</strong>';

        if (pay.bolt11_qr && window.riverarkQR && typeof window.riverarkQR.draw === 'function') {
          window.riverarkQR.draw(document.getElementById('licQrCanvas'), pay.bolt11_qr);
        }
        var ca = document.getElementById('btnLicCashApp');
        var st = document.getElementById('btnLicStrike');
        var cpInv = document.getElementById('btnLicCopyInv');
        if (ca) ca.href = pay.cash_app_url || '#';
        if (st) st.href = pay.strike_url || pay.lightning_url || '#';
        if (cpInv) {
          cpInv.onclick = function () {
            if (pay.bolt11 && navigator.clipboard) {
              navigator.clipboard.writeText(pay.bolt11);
              toast('Copied Bitcoin Lightning invoice to clipboard.', 'ok');
            }
          };
        }
        var sbBtn = document.getElementById('btnLicConfirmSandbox');
        if (sbBtn) sbBtn.style.display = pay.sandbox ? 'block' : 'none';
        var cardNote = document.getElementById('licCardNote');
        var cardBtn = document.getElementById('btnLicPayCard');
        var underCardMin = payTotalUsd < 2.0;
        if (cardNote) {
          cardNote.textContent = underCardMin
            ? 'Orders under $2.00 settle instantly when you pay with Bitcoin, Cash App, or ADO Token (zero card minimums), or add more .STLs to your Shopping Cart for Card / Apple Pay.'
            : ('Card / Apple Pay total: $' + Number(dr.card_total_usd || payTotalUsd).toFixed(2) + ' ' + (lic.currency || 'USD') +
              ' (settles directly to creator via Stripe Connect).');
        }
        if (cardBtn) {
          cardBtn.disabled = underCardMin;
          cardBtn.style.opacity = underCardMin ? '0.45' : '1';
          cardBtn.textContent = underCardMin
            ? 'Card / Apple Pay Requires $2.00 Minimum'
            : ('Pay $' + Number(dr.card_total_usd || payTotalUsd).toFixed(2) + ' with Card / Apple Pay');
        }

        // Populate ADO (Adosia Token) payment tab
        var ado = pay.ado || {};
        var adoSum = document.getElementById('licAdoSummary');
        var adoAddrBox = document.getElementById('licAdoAddrBox');
        var adoAddrTxt = document.getElementById('licAdoAddrText');
        var adoWalletBtn = document.getElementById('btnLicPayAdoWallet');
        var adoSbBtn = document.getElementById('btnLicPayAdoSandbox');
        var adoManual = document.getElementById('licAdoManualDrawer');
        var adoSt = document.getElementById('licAdoStatus');
        if (adoSt) { adoSt.className = 'hw-status'; adoSt.textContent = ''; }
        var adoAmt = Number(ado.amount_ado || 0);
        if (adoSum) {
          adoSum.innerHTML =
            '<div style="display:flex;justify-content:space-between;align-items:baseline;gap:10px">' +
              '<span>Total in Adosia Tokens (Cardano ' + escapeHtml(ado.network_title || 'Preprod') + ')</span>' +
              '<strong class="ado-amt num">' + adoAmt.toLocaleString() + ' ADO</strong>' +
            '</div>' +
            '<div style="font-size:0.75rem;color:#94a3b8">' +
              'Rate: $' + Number(ado.usd_rate || 0.02).toFixed(4) + '/ADO &middot; Instant .STL .ZIP download + license certificate once confirmed.' +
            '</div>';
        }
        if (adoAddrBox && adoAddrTxt) {
          if (ado.deposit_address) {
            var da = String(ado.deposit_address);
            adoAddrBox.style.display = 'flex';
            adoAddrTxt.textContent = da.length > 26 ? (da.slice(0, 14) + '...' + da.slice(-10)) : da;
            adoAddrTxt.title = da;
            adoAddrTxt.dataset.fullAddr = da;
          } else {
            adoAddrBox.style.display = 'none';
          }
        }
        if (adoWalletBtn) {
          adoWalletBtn.style.display = ado.enabled ? 'block' : 'none';
          adoWalletBtn.textContent = 'Pay ' + adoAmt.toLocaleString() + ' ADO with Cardano Wallet';
        }
        if (adoManual) adoManual.style.display = ado.enabled ? 'block' : 'none';
        if (adoSbBtn) adoSbBtn.style.display = ado.enabled ? 'none' : 'block';

        // Switch to riverArk tab by default
        setLicPayRail('ra');

        // Poll for live riverArk payment settlement
        stopLicPolling();
        licPollTimer = setInterval(async function () {
          if (!activeLicOrder || !activeLicOrder.license) return;
          try {
            var poll = await api('/api/licenses/' + encodeURIComponent(activeLicOrder.license.license_id) + '/status');
            if (poll && poll.license && poll.license.payment_status === 'paid') {
              showLicDoneStep(poll.license, poll.licenses);
            }
          } catch (_) {}
        }, 3000);
      } catch (err) {
        toast(err.message, 'err');
      } finally {
        btnStartLicEl.disabled = false;
      }
    });
  }

  function setLicPayRail(rail) {
    var bRa = document.getElementById('btnLicRailRa');
    var bCard = document.getElementById('btnLicRailCard');
    var bAdo = document.getElementById('btnLicRailAdo');
    var dRa = document.getElementById('licRailRaBody');
    var dCard = document.getElementById('licRailCardBody');
    var dAdo = document.getElementById('licRailAdoBody');
    if (bRa) bRa.classList.toggle('active', rail === 'ra');
    if (bCard) bCard.classList.toggle('active', rail === 'card');
    if (bAdo) bAdo.classList.toggle('active', rail === 'ado');
    if (dRa) dRa.style.display = rail === 'ra' ? 'block' : 'none';
    if (dCard) dCard.style.display = rail === 'card' ? 'block' : 'none';
    if (dAdo) dAdo.style.display = rail === 'ado' ? 'block' : 'none';
  }
  var btnLicRailRa = document.getElementById('btnLicRailRa');
  var btnLicRailCard = document.getElementById('btnLicRailCard');
  var btnLicRailAdo = document.getElementById('btnLicRailAdo');
  if (btnLicRailRa) btnLicRailRa.addEventListener('click', function () { setLicPayRail('ra'); });
  if (btnLicRailCard) btnLicRailCard.addEventListener('click', function () { setLicPayRail('card'); });
  if (btnLicRailAdo) btnLicRailAdo.addEventListener('click', function () { setLicPayRail('ado'); });

  var btnCopyAdoAddr = document.getElementById('btnCopyAdoAddr');
  if (btnCopyAdoAddr) {
    btnCopyAdoAddr.addEventListener('click', function () {
      var el = document.getElementById('licAdoAddrText');
      var full = (el && el.dataset.fullAddr) || '';
      if (full && navigator.clipboard) {
        navigator.clipboard.writeText(full).then(function () { toast('ADO deposit address copied!', 'ok'); });
      }
    });
  }

  async function verifyAndUnlockAdoLicense(txHash, isSandbox, triggerBtn) {
    if (!activeLicOrder || !activeLicOrder.license) return;
    var stEl = document.getElementById('licAdoStatus');
    var orig = triggerBtn ? triggerBtn.textContent : '';
    if (triggerBtn) {
      triggerBtn.disabled = true;
      triggerBtn.classList.add('is-busy');
      triggerBtn.innerHTML = '<span class="btn-spin" aria-hidden="true"></span><span>Verifying ADO payment...</span>';
    }
    try {
      var res = await api('/api/licenses/' + encodeURIComponent(activeLicOrder.license.license_id) + '/pay-ado', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({ tx_hash: txHash || '', sandbox: !!isSandbox }),
      });
      if (res && res.license && res.license.payment_status === 'paid') {
        showLicDoneStep(res.license, res.licenses);
        toast('ADO payment verified - .STL download unlocked!', 'ok');
      }
    } catch (err) {
      toast(err.message, 'err');
      if (stEl) {
        stEl.className = 'hw-status show err';
        stEl.textContent = err.message;
      }
    } finally {
      if (triggerBtn) {
        triggerBtn.disabled = false;
        triggerBtn.classList.remove('is-busy');
        triggerBtn.textContent = orig;
      }
    }
  }

  var btnLicPayAdoWallet = document.getElementById('btnLicPayAdoWallet');
  if (btnLicPayAdoWallet) {
    btnLicPayAdoWallet.addEventListener('click', async function () {
      if (!activeLicOrder || !activeLicOrder.license || !activeLicOrder.payment || !activeLicOrder.payment.ado) return;
      var ado = activeLicOrder.payment.ado;
      var stEl = document.getElementById('licAdoStatus');
      var orig = btnLicPayAdoWallet.textContent;
      function setBusy(msg) {
        btnLicPayAdoWallet.disabled = true;
        btnLicPayAdoWallet.classList.add('is-busy');
        btnLicPayAdoWallet.innerHTML = '<span class="btn-spin" aria-hidden="true"></span><span>' + escapeHtml(msg) + '</span>';
        if (stEl) { stEl.className = 'hw-status show'; stEl.textContent = msg; }
      }
      try {
        if (!window.AdosiaCardanoTx || typeof window.AdosiaCardanoTx.sendAdoTokensOnChain !== 'function') {
          throw new Error('Cardano wallet module is still loading. Try again in a moment.');
        }
        setBusy('Connecting Cardano wallet...');
        var txRes = await window.AdosiaCardanoTx.sendAdoTokensOnChain({
          walletKey: getSavedWalletKey(),
          depositAddress: ado.deposit_address,
          adoUnit: ado.unit,
          adoRawUnits: ado.raw_units,
          licenseId: activeLicOrder.license.license_id,
          onProgress: setBusy,
        });
        if (stEl) {
          stEl.className = 'hw-status show ok';
          stEl.innerHTML = 'ADO tx submitted! Waiting for Cardano confirmation... <a href="' + escapeHtml(txRes.explorerUrl) + '" target="_blank" rel="noopener" class="mono" style="color:#7dd3fc">' + escapeHtml(txRes.txHash.slice(0, 18)) + '...</a>';
        }
        var txInp = document.getElementById('licAdoTxInput');
        if (txInp) txInp.value = txRes.txHash;
        // Poll Koios verification for up to ~60s until tx lands in a block
        var verified = false;
        for (var attempt = 0; attempt < 8; attempt++) {
          setBusy('Waiting for block confirmation (' + (attempt + 1) + '/8)...');
          await new Promise(function (r) { setTimeout(r, attempt === 0 ? 6000 : 8000); });
          try {
            var res = await api('/api/licenses/' + encodeURIComponent(activeLicOrder.license.license_id) + '/pay-ado', {
              method: 'POST',
              headers: { 'Content-Type': 'application/json' },
              body: JSON.stringify({ tx_hash: txRes.txHash }),
            });
            if (res && res.license && res.license.payment_status === 'paid') {
              verified = true;
              showLicDoneStep(res.license, res.licenses);
              toast('ADO payment confirmed - .STL download unlocked!', 'ok');
              break;
            }
          } catch (_) {}
        }
        if (!verified && stEl) {
          stEl.className = 'hw-status show';
          stEl.textContent = 'Transaction submitted (' + txRes.txHash.slice(0, 16) + '...). Click "Verify & Unlock" below once it confirms on Cardano.';
        }
      } catch (err) {
        toast(err.message, 'err');
        if (stEl) { stEl.className = 'hw-status show err'; stEl.textContent = err.message; }
      } finally {
        btnLicPayAdoWallet.disabled = false;
        btnLicPayAdoWallet.classList.remove('is-busy');
        btnLicPayAdoWallet.textContent = orig;
      }
    });
  }

  var btnLicPayAdoSandbox = document.getElementById('btnLicPayAdoSandbox');
  if (btnLicPayAdoSandbox) {
    btnLicPayAdoSandbox.addEventListener('click', function () {
      verifyAndUnlockAdoLicense('', true, btnLicPayAdoSandbox);
    });
  }

  var btnLicVerifyAdoTx = document.getElementById('btnLicVerifyAdoTx');
  if (btnLicVerifyAdoTx) {
    btnLicVerifyAdoTx.addEventListener('click', function () {
      var txInp = document.getElementById('licAdoTxInput');
      var txh = txInp ? txInp.value.trim() : '';
      if (!txh) { toast('Paste your 64-character Cardano tx hash first.', 'err'); return; }
      verifyAndUnlockAdoLicense(txh, false, btnLicVerifyAdoTx);
    });
  }

  var btnLicSb = document.getElementById('btnLicConfirmSandbox');
  if (btnLicSb) {
    btnLicSb.addEventListener('click', async function () {
      if (!activeLicOrder || !activeLicOrder.license) return;
      btnLicSb.disabled = true;
      try {
        var res = await api('/api/licenses/' + encodeURIComponent(activeLicOrder.license.license_id) + '/confirm-sandbox', { method: 'POST' });
        showLicDoneStep(res.license, res.licenses);
        toast('Lifetime .STL license unlocked!', 'ok');
      } catch (err) { toast(err.message, 'err'); }
      finally { btnLicSb.disabled = false; }
    });
  }

  var btnLicCard = document.getElementById('btnLicPayCard');
  if (btnLicCard) {
    btnLicCard.addEventListener('click', async function () {
      if (!activeLicOrder || !activeLicOrder.license) return;
      btnLicCard.disabled = true;
      try {
        var res = await api('/api/licenses/' + encodeURIComponent(activeLicOrder.license.license_id) + '/pay-card', {
          method: 'POST',
          headers: { 'Content-Type': 'application/json' },
          body: JSON.stringify({ method: 'card' }),
        });
        if (res.license && res.license.payment_status === 'paid') {
          showLicDoneStep(res.license, res.licenses);
          toast('Card payment complete! Download unlocked.', 'ok');
        } else {
          toast('Stripe PaymentIntent created. Complete card confirmation to unlock download.', 'ok');
        }
      } catch (err) { toast(err.message, 'err'); }
      finally { btnLicCard.disabled = false; }
    });
  }

  var btnCloseLic = document.getElementById('btnCloseLicModal');
  if (btnCloseLic) btnCloseLic.addEventListener('click', closeLicenseCheckoutModal);
  var licModalBackdrop = document.getElementById('licenseCheckoutModal');
  if (licModalBackdrop) {
    licModalBackdrop.addEventListener('click', function (e) {
      if (e.target === e.currentTarget) closeLicenseCheckoutModal();
    });
  }

  function renderLicenseRowsHtml(list) {
    if (!list || !list.length) {
      return '<div style="padding:14px 0;color:#94a3b8;font-size:0.83rem">No lifetime .STL licenses purchased under this account yet.</div>';
    }
    return list.map(function (lic) {
      var isComm = lic.license_tier === 'commercial';
      return '<div class="my-lic-row">' +
        '<div class="my-lic-info">' +
          '<strong>' + escapeHtml(lic.item_name) + '</strong>' +
          '<small><span class="badge ' + (isComm ? 'green' : 'blue') + '" style="margin-right:6px">' + (isComm ? 'Commercial Lifetime' : 'Personal Lifetime') + '</span>by ' + escapeHtml(lic.designer_handle || 'Designer') + ' &middot; ' + escapeHtml(lic.license_id) + '</small>' +
        '</div>' +
        '<a class="btn btn-cta btn-sm" style="width:auto;padding:7px 12px;white-space:nowrap" href="' + escapeHtml(lic.download_url || '#') + '">Download .ZIP</a>' +
      '</div>';
    }).join('');
  }

  async function loadMyLicenses() {
    if (!state.authUser) return [];
    try {
      var res = await api('/api/my-licenses');
      var list = res.licenses || [];
      var opCard = document.getElementById('opLicensedLibraryCard');
      var opList = document.getElementById('opLicensedLibraryList');
      var opCnt = document.getElementById('opLicCountBadge');
      if (opCard && opList) {
        opCard.style.display = list.length ? 'block' : 'none';
        opList.innerHTML = renderLicenseRowsHtml(list);
        if (opCnt) opCnt.textContent = list.length + (list.length === 1 ? ' License' : ' Licenses');
      }
      return list;
    } catch (_) {
      return [];
    }
  }

  async function openMyLicensesModal() {
    closeAccountDropdown();
    var modal = document.getElementById('myLicensesModal');
    var listEl = document.getElementById('myLicensesList');
    if (!modal || !listEl) return;
    modal.classList.add('open');
    listEl.innerHTML = '<div style="padding:14px 0;color:#94a3b8;font-size:0.83rem">Loading your licensed .STL files...</div>';
    var list = await loadMyLicenses();
    listEl.innerHTML = renderLicenseRowsHtml(list);
  }

  var btnCloseMyLic = document.getElementById('btnCloseMyLicModal');
  if (btnCloseMyLic) {
    btnCloseMyLic.addEventListener('click', function () {
      document.getElementById('myLicensesModal').classList.remove('open');
    });
  }
  var myLicBackdrop = document.getElementById('myLicensesModal');
  if (myLicBackdrop) {
    myLicBackdrop.addEventListener('click', function (e) {
      if (e.target === e.currentTarget) document.getElementById('myLicensesModal').classList.remove('open');
    });
  }

  // ---------------------------------------------------------------------------
  // Curated Design Packs (Creator Builder + Marketplace Shelf)
  // ---------------------------------------------------------------------------

  var selectedPackDesigns = [];
  var desPackPickerTimer = null;
  var desPackLastResults = [];

  async function populatePackDesignSelect() {
    var listEl = document.getElementById('desPackSearchResults');
    var metaEl = document.getElementById('desPackMatchMeta');
    if (!listEl) return;
    var qVal = (document.getElementById('desPackSearchInput') && document.getElementById('desPackSearchInput').value.trim()) || '';
    var catVal = (document.getElementById('desPackCatFilter') && document.getElementById('desPackCatFilter').value) || 'all';
    var typeVal = (document.getElementById('desPackTypeFilter') && document.getElementById('desPackTypeFilter').value) || 'all';
    try {
      var qs = new URLSearchParams({ q: qVal, category: catVal, type: typeVal, limit: '40' });
      var data = await api('/api/catalog/search-index?' + qs.toString());
      desPackLastResults = data.items || [];
      if (metaEl) {
        metaEl.textContent = 'Showing ' + desPackLastResults.length + ' of ' + Number(data.total_matching || 0).toLocaleString() + ' matching (' + Number(data.total_catalog || 0).toLocaleString() + ' total designs)';
      }
      renderPackPickerList();
    } catch (err) {
      listEl.innerHTML = '<div class="catalog-picker-empty">Failed to search catalog: ' + escapeHtml(err.message) + '</div>';
    }
    // Keep Test-Print Bed picker warmed up as well
    if (document.getElementById('opQcSearchResults') && !opQcLastResults.length) {
      refreshOpQcCatalogPicker();
    }
  }

  function renderPackPickerList() {
    var listEl = document.getElementById('desPackSearchResults');
    if (!listEl) return;
    if (!desPackLastResults.length) {
      listEl.innerHTML = '<div class="catalog-picker-empty">No matching designs found. Try another keyword or category.</div>';
      return;
    }
    listEl.innerHTML = desPackLastResults.map(function (it) {
      var isAdded = selectedPackDesigns.some(function (x) { return x.key === it.design_key; });
      var tClass = it.item_type === 'kit' ? 'kit' : '';
      var tLbl = it.item_type === 'kit' ? ('KIT · ' + (it.part_count || 1) + ' parts') : 'PART';
      var thumb = it.thumb_url ? ('<img src="' + escapeHtml(it.thumb_url) + '" alt="" loading="lazy" />') : '';
      return '<div class="catalog-picker-row' + (isAdded ? ' is-added' : '') + '">' +
        '<div class="catalog-picker-thumb">' + thumb + '</div>' +
        '<div class="catalog-picker-info">' +
          '<div class="catalog-picker-name" title="' + escapeHtml(it.name) + '">' + escapeHtml(it.name) + '</div>' +
          '<div class="catalog-picker-sub"><span class="catalog-picker-type ' + tClass + '">' + escapeHtml(tLbl) + '</span><span>' + escapeHtml(it.category || '') + '</span></div>' +
        '</div>' +
        '<button type="button" class="btn ' + (isAdded ? 'btn-secondary' : 'btn-cta') + ' btn-xs" data-pack-toggle="' + escapeHtml(it.design_key) + '" data-pack-name="' + escapeHtml(it.name) + '">' +
          (isAdded ? '&#10003; Added' : '+ Add') +
        '</button>' +
      '</div>';
    }).join('');

    listEl.querySelectorAll('[data-pack-toggle]').forEach(function (btn) {
      btn.addEventListener('click', function () {
        var k = btn.dataset.packToggle;
        var nm = btn.dataset.packName || k;
        var idx = selectedPackDesigns.findIndex(function (x) { return x.key === k; });
        if (idx >= 0) {
          selectedPackDesigns.splice(idx, 1);
        } else {
          selectedPackDesigns.push({ key: k, name: nm });
        }
        renderPackDesignChips();
        renderPackPickerList();
      });
    });
  }

  function renderPackDesignChips() {
    var wrap = document.getElementById('desPackChips');
    var cntEl = document.getElementById('desPackSelectedCount');
    var clrBtn = document.getElementById('btnClearPackDesigns');
    if (cntEl) {
      cntEl.textContent = selectedPackDesigns.length + ' selected (min 2)';
    }
    if (clrBtn) {
      clrBtn.style.display = selectedPackDesigns.length ? 'inline-block' : 'none';
    }
    if (!wrap) return;
    wrap.innerHTML = selectedPackDesigns.map(function (entry, idx) {
      return '<span class="test-bed-chip">' + escapeHtml(entry.name) +
        '<button type="button" data-rm-packidx="' + idx + '" aria-label="Remove">&times;</button></span>';
    }).join('');
    wrap.querySelectorAll('[data-rm-packidx]').forEach(function (b) {
      b.addEventListener('click', function () {
        selectedPackDesigns.splice(parseInt(b.dataset.rmPackidx, 10), 1);
        renderPackDesignChips();
        renderPackPickerList();
      });
    });
  }

  ['desPackSearchInput', 'desPackCatFilter', 'desPackTypeFilter'].forEach(function (elId) {
    var el = document.getElementById(elId);
    if (!el) return;
    var evt = elId === 'desPackSearchInput' ? 'input' : 'change';
    el.addEventListener(evt, function () {
      clearTimeout(desPackPickerTimer);
      desPackPickerTimer = setTimeout(populatePackDesignSelect, elId === 'desPackSearchInput' ? 160 : 0);
    });
  });

  var btnAddVisiblePack = document.getElementById('btnAddVisiblePackDesigns');
  if (btnAddVisiblePack) {
    btnAddVisiblePack.addEventListener('click', function () {
      var added = 0;
      desPackLastResults.slice(0, 25).forEach(function (it) {
        if (!selectedPackDesigns.some(function (x) { return x.key === it.design_key; })) {
          selectedPackDesigns.push({ key: it.design_key, name: it.name });
          added++;
        }
      });
      renderPackDesignChips();
      renderPackPickerList();
      if (added) toast('Added ' + added + ' design' + (added === 1 ? '' : 's') + ' to pack.', 'ok');
    });
  }

  var btnClearPack = document.getElementById('btnClearPackDesigns');
  if (btnClearPack) {
    btnClearPack.addEventListener('click', function () {
      selectedPackDesigns = [];
      renderPackDesignChips();
      renderPackPickerList();
    });
  }

  var desPackFormEl = document.getElementById('desPackForm');
  if (desPackFormEl) {
    desPackFormEl.addEventListener('submit', async function (e) {
      e.preventDefault();
      if (selectedPackDesigns.length < 2) {
        toast('Add at least 2 designs to create a Design Pack.', 'err');
        return;
      }
      try {
        await api('/api/design-packs', {
          method: 'POST',
          headers: { 'Content-Type': 'application/json' },
          body: JSON.stringify({
            name: document.getElementById('desPackName').value.trim(),
            description: document.getElementById('desPackDesc').value.trim(),
            design_keys: selectedPackDesigns.map(function (x) { return x.key; }),
            personal_download_usd: parseFloat(document.getElementById('desPackPersUsd').value || '0') || 0,
            commercial_license_usd: parseFloat(document.getElementById('desPackCommUsd').value || '0') || 0,
          }),
        });
        toast('Design Pack published to Marketplace & Agent Catalog!', 'ok');
        desPackFormEl.reset();
        selectedPackDesigns = [];
        renderPackDesignChips();
        renderPackPickerList();
        loadDesignPacks();
      } catch (err) { toast(err.message, 'err'); }
    });
  }

  async function loadDesignPacks() {
    var shelf = document.getElementById('designPacksShelf');
    if (!shelf) return;
    try {
      var res = await api('/api/design-packs');
      var packs = res.packs || [];
      if (!packs.length) {
        shelf.style.display = 'none';
        shelf.innerHTML = '';
        return;
      }
      shelf.style.display = 'block';
      shelf.innerHTML =
        '<div class="design-packs-head">' +
          '<h3>Lifetime .STL Design Packs</h3>' +
          '<span class="badge blue">' + packs.length + (packs.length === 1 ? ' Pack' : ' Packs') + '</span>' +
        '</div>' +
        '<div class="design-packs-grid">' +
          packs.map(function (pk, idx) {
            var pUsd = Number(pk.personal_download_usd || 0);
            var cUsd = Number(pk.commercial_license_usd || 0);
            var minP = pUsd > 0 ? pUsd : cUsd;
            return '<div class="design-pack-card">' +
              '<div style="display:flex;justify-content:space-between;align-items:center;gap:8px">' +
                '<span class="badge blue">DESIGN PACK &middot; ' + (pk.design_count || 0) + ' DESIGNS</span>' +
                '<span style="font-size:0.7rem;color:#94a3b8">by ' + escapeHtml(pk.designer_handle || 'Designer') + '</span>' +
              '</div>' +
              '<h4>' + escapeHtml(pk.name) + '</h4>' +
              '<p>' + escapeHtml(pk.description || (pk.design_names || []).join(', ')) + '</p>' +
              '<div class="design-pack-foot">' +
                '<div>' +
                  '<strong class="num" style="font-size:1.02rem;color:#fff">From $' + minP.toFixed(2) + '</strong>' +
                  '<div style="font-size:0.68rem;color:#7dd3fc">' + (pUsd > 0 ? 'Personal' : '') + (pUsd > 0 && cUsd > 0 ? ' &middot; ' : '') + (cUsd > 0 ? 'Commercial' : '') + '</div>' +
                '</div>' +
                '<div style="display:flex;gap:6px">' +
                  '<button class="btn-stl-chip" type="button" data-addpack-idx="' + idx + '">' +
                    '<svg viewBox="0 0 20 20" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round"><path d="M2.5 3.5h2.2l1.6 8.2a1.2 1.2 0 0 0 1.2 1h7.6a1.2 1.2 0 0 0 1.2-.95l1.2-5.75H5.2"/><circle cx="8" cy="16.2" r="1.15" fill="currentColor" stroke="none"/><circle cx="14.5" cy="16.2" r="1.15" fill="currentColor" stroke="none"/></svg>' +
                    '+ STL' +
                  '</button>' +
                  '<button class="btn btn-secondary btn-sm" type="button" data-buypack-idx="' + idx + '">Buy Now</button>' +
                '</div>' +
              '</div>' +
            '</div>';
          }).join('') +
        '</div>';
      shelf.querySelectorAll('[data-addpack-idx]').forEach(function (btn) {
        btn.addEventListener('click', function () {
          var pk = packs[parseInt(btn.dataset.addpackIdx, 10)];
          if (pk) {
            addStlToCart(Object.assign({ item_type: 'pack' }, pk), Number(pk.personal_download_usd || 0) > 0 ? 'personal' : 'commercial');
            document.getElementById('cartDrawerBackdrop').classList.add('open');
          }
        });
      });
      shelf.querySelectorAll('[data-buypack-idx]').forEach(function (btn) {
        btn.addEventListener('click', function () {
          var pk = packs[parseInt(btn.dataset.buypackIdx, 10)];
          if (pk) openLicenseCheckoutModal(pk);
        });
      });
    } catch (_) {}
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
      toast('Sign in first to connect a Cardano wallet.', 'err');
      openAuthModal('operator');
      return;
    }
    var modal = document.getElementById('walletModal');
    var wrap = document.getElementById('cip30DetectedWrap');
    var chip = document.getElementById('walletCurrentChip');
    var manualDet = document.getElementById('walletManualDetails');
    var addrInp = document.getElementById('walletAddrInput');
    var handleInp = document.getElementById('walletHandleInput');
    if (addrInp) addrInp.value = state.authUser.cardano_address || '';
    if (handleInp) handleInp.value = state.authUser.default_designer_handle || '';

    var activeKey = state.connectedWalletKey || '';
    try { if (!activeKey) activeKey = localStorage.getItem('adosia_wallet_key') || ''; } catch (_) {}

    if (chip) {
      if (state.authUser.cardano_address) {
        var addr = state.authUser.cardano_address;
        chip.style.display = 'flex';
        chip.innerHTML = '<span>&#10003; Active Wallet</span><code class="mono">' + escapeHtml(addr.slice(0, 14)) + '...' + escapeHtml(addr.slice(-6)) + '</code>';
      } else {
        chip.style.display = 'none';
      }
    }

    var found = getDetectedCip30Wallets();
    if (found.length) {
      if (manualDet) manualDet.open = false;
      wrap.innerHTML = found.map(function (w) {
        var isCurr = activeKey === w.id && Boolean(state.authUser.cardano_address);
        var iconHtml = w.icon
          ? '<img src="' + escapeHtml(w.icon) + '" alt="' + escapeHtml(w.name) + '" />'
          : escapeHtml(w.name.slice(0, 2).toUpperCase());
        return '<button class="wallet-row-btn" type="button" data-cip30="' + escapeHtml(w.id) + '">' +
          '<span class="wallet-row-left">' +
            '<span class="wallet-row-icon">' + iconHtml + '</span>' +
            '<span class="wallet-row-name">' + escapeHtml(w.name) + '</span>' +
          '</span>' +
          '<span class="wallet-row-tag' + (isCurr ? ' active' : '') + '">' + (isCurr ? 'Connected' : 'Detected') + '</span>' +
        '</button>';
      }).join('');
      wrap.querySelectorAll('[data-cip30]').forEach(function (btn) {
        btn.addEventListener('click', function () { connectCip30Wallet(btn.dataset.cip30); });
      });
    } else {
      if (manualDet) manualDet.open = true;
      wrap.innerHTML = '<div class="wallet-empty-box">No Cardano browser extension (Eternl, Lace, Vespr, or Nami) detected in this window. Install one to sign transactions in one click, or enter an address below.</div>';
    }
    modal.classList.add('open');
  }

  function cardanoHexToBech32(hexStr) {
    var clean = String(hexStr || '').trim().replace(/^0x/i, '');
    if (!clean || clean.length % 2 !== 0 || !/^[0-9a-fA-F]+$/.test(clean)) return '';
    var bytes = [];
    for (var i = 0; i < clean.length; i += 2) {
      bytes.push(parseInt(clean.slice(i, i + 2), 16));
    }
    if (!bytes.length) return '';
    var header = bytes[0];
    var addrType = (header >> 4) & 0x0f;
    var netId = header & 0x0f;
    var hrp = (addrType === 14 || addrType === 15)
      ? (netId === 1 ? 'stake' : 'stake_test')
      : (netId === 1 ? 'addr' : 'addr_test');

    // Convert 8-bit bytes -> 5-bit groups (BIP-173)
    var data = [];
    var acc = 0;
    var bits = 0;
    for (var j = 0; j < bytes.length; j++) {
      acc = (acc << 8) | bytes[j];
      bits += 8;
      while (bits >= 5) {
        bits -= 5;
        data.push((acc >> bits) & 31);
      }
    }
    if (bits > 0) data.push((acc << (5 - bits)) & 31);

    function polymod(values) {
      var GEN = [0x3b6a57b2, 0x26508e6d, 0x1ea119fa, 0x3d4233dd, 0x2a1462b3];
      var chk = 1;
      for (var p = 0; p < values.length; p++) {
        var top = chk >> 25;
        chk = ((chk & 0x1ffffff) << 5) ^ values[p];
        for (var k = 0; k < 5; k++) {
          if ((top >> k) & 1) chk ^= GEN[k];
        }
      }
      return chk;
    }
    var hrpExp = [];
    for (var h = 0; h < hrp.length; h++) hrpExp.push(hrp.charCodeAt(h) >> 5);
    hrpExp.push(0);
    for (var h2 = 0; h2 < hrp.length; h2++) hrpExp.push(hrp.charCodeAt(h2) & 31);
    var mod = polymod(hrpExp.concat(data).concat([0, 0, 0, 0, 0, 0])) ^ 1;
    var chkSum = [];
    for (var c = 0; c < 6; c++) chkSum.push((mod >> (5 * (5 - c))) & 31);

    var CHARSET = 'qpzry9x8gf2tvdw0s3jn54khce6mua7l';
    return hrp + '1' + data.concat(chkSum).map(function (v) { return CHARSET[v]; }).join('');
  }

  async function connectCip30Wallet(walletKey) {
    try {
      var walletApi = await window.cardano[walletKey].enable();
      state.connectedWalletKey = walletKey;
      try { localStorage.setItem('adosia_wallet_key', walletKey); } catch (_) {}
      var ch = await api('/api/auth/wallet-challenge', { method: 'POST' });
      var rawHex = '';
      try {
        var used = await walletApi.getUsedAddresses();
        rawHex = (used && used[0]) || (await walletApi.getChangeAddress()) || '';
        if (!rawHex && typeof walletApi.getUnusedAddresses === 'function') {
          var unused = await walletApi.getUnusedAddresses();
          rawHex = (unused && unused[0]) || '';
        }
      } catch (_) {}
      var bech32Addr = (rawHex.indexOf('addr1') === 0 || rawHex.indexOf('addr_test1') === 0)
        ? rawHex
        : cardanoHexToBech32(rawHex);
      if (!bech32Addr) {
        throw new Error(walletKey.toUpperCase() + ' did not return an address. Make sure your wallet is unlocked and has an account selected.');
      }
      var addrInp = document.getElementById('walletAddrInput');
      if (addrInp) addrInp.value = bech32Addr;
      var bondAddrInp = document.getElementById('opBondAddr');
      if (bondAddrInp) bondAddrInp.value = bech32Addr;
      var desPayAddrInp = document.getElementById('desPayoutCardanoAddr');
      if (desPayAddrInp) desPayAddrInp.value = bech32Addr;
      var desPubAddrInp = document.getElementById('desAddress');
      if (desPubAddrInp) desPubAddrInp.value = bech32Addr;
      var res = await api('/api/auth/wallet-link', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({
          cardano_address: bech32Addr,
          challenge_token: ch.challenge_token,
          default_designer_handle: (document.getElementById('walletHandleInput') && document.getElementById('walletHandleInput').value.trim()) || '',
          grant_operator: true,
        }),
      });
      state.authUser = res.user;
      renderAuthUI();
      updateWalletConnectedLine();
      loadDesignerPayouts();
      document.getElementById('walletModal').classList.remove('open');
      toast('Connected ' + walletKey.toUpperCase() + ' (' + bech32Addr.slice(0, 16) + '...)', 'ok');
      loadPrinters();
      if (typeof pendingWalletCallback === 'function') {
        var cb = pendingWalletCallback;
        pendingWalletCallback = null;
        cb(walletKey);
      }
    } catch (err) {
      pendingWalletCallback = null;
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
      await loadPrinters();
      if (role === 'designer') switchTab('designer');
      else if (role === 'operator') switchTab(getDefaultOperatorTab());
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
  var btnMenuMyLic = document.getElementById('btnMenuMyLicenses');
  if (btnMenuMyLic) btnMenuMyLic.addEventListener('click', openMyLicensesModal);
  document.getElementById('btnMenuDesigner').addEventListener('click', function () {
    closeAccountDropdown();
    switchTab('designer');
  });
  document.getElementById('btnMenuOperator').addEventListener('click', function () {
    closeAccountDropdown();
    switchTab(getDefaultOperatorTab());
  });
  document.getElementById('btnMenuWallet').addEventListener('click', function () {
    pendingWalletCallback = null;
    openWalletModal();
  });
  document.getElementById('btnConnectWallet').addEventListener('click', function () {
    pendingWalletCallback = null;
    openWalletModal();
  });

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
    pendingWalletCallback = null;
    document.getElementById('walletModal').classList.remove('open');
  });
  document.getElementById('walletModal').addEventListener('click', function (e) {
    if (e.target === e.currentTarget) {
      pendingWalletCallback = null;
      document.getElementById('walletModal').classList.remove('open');
    }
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
      updateWalletConnectedLine();
      document.getElementById('walletModal').classList.remove('open');
      toast('Cardano wallet saved!', 'ok');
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
      var lines = String(text).split('\n').filter(function (l) { return l.trim().length > 0; });
      pop.innerHTML = lines.map(function (line) {
        var idx = line.indexOf(':');
        if (idx > 0 && idx < 28) {
          var head = line.slice(0, idx).trim();
          var rest = line.slice(idx + 1).trim();
          return '<div class="tip-line"><strong class="tip-hd">' + escapeHtml(head) + ':</strong> ' + escapeHtml(rest) + '</div>';
        }
        return '<div class="tip-line">' + escapeHtml(line) + '</div>';
      }).join('');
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

  async function openProductFromPath(pathname, replaceMode) {
    var m = String(pathname || '').match(/^\/p\/(kit|single|pack)\/([^/?#]+)/);
    if (!m) return false;
    var kind = m[1];
    var slug = decodeURIComponent(m[2]);
    try {
      var res = await api('/api/item/' + kind + '/' + encodeURIComponent(slug));
      if (!res || !res.item) return false;
      if (kind === 'pack') {
        openLicenseCheckoutModal(Object.assign({ item_type: 'pack', pack_id: res.slug || slug }, res.item));
        return true;
      }
      var it = res.item;
      if (it.quote && it.quote.material) {
        state.material = it.quote.material;
        syncMaterialButtons();
      }
      state.selectedKey = itemKey(it);
      state.selectedItemObj = it;
      state.activePartIndex = -1;
      _suppressUrlSync = true;
      switchTab('studio');
      _suppressUrlSync = false;
      syncBrowserUrlForProduct(it, !!replaceMode);
      return true;
    } catch (_) {
      return false;
    }
  }

  window.addEventListener('popstate', function () {
    var p = window.location.pathname || '/';
    if (p.indexOf('/p/') === 0) {
      openProductFromPath(p, true);
    } else if (state.activeTab === 'studio') {
      _suppressUrlSync = true;
      switchTab('marketplace');
      _suppressUrlSync = false;
      document.title = DEFAULT_PAGE_TITLE;
    }
  });

  // Boot
  initFloatingTooltips();
  renderSwatches();
  syncMaterialButtons();
  updateSlicerSummary();
  renderCartBadge();
  loadAuthSession().then(function () {
    try {
      var params0 = new URLSearchParams(window.location.search);
      var reqCat = params0.get('category');
      if (reqCat) state.categoryFilter = reqCat;
    } catch (_) {}
    loadCatalog();
    loadDesignPacks();
    loadPrinters();
    restorePendingCheckout();
    try {
      var initProd = window.__ADOSIA_INITIAL_PRODUCT__;
      if (initProd && initProd.item) {
        if (initProd.kind === 'pack') {
          openLicenseCheckoutModal(Object.assign({ item_type: 'pack', pack_id: initProd.slug }, initProd.item));
        } else {
          var pItem = initProd.item;
          if (pItem.quote && pItem.quote.material) {
            state.material = pItem.quote.material;
            syncMaterialButtons();
          }
          state.selectedKey = itemKey(pItem);
          state.selectedItemObj = pItem;
          state.activePartIndex = -1;
          _suppressUrlSync = true;
          switchTab('studio');
          _suppressUrlSync = false;
          if (pItem.name) document.title = pItem.name + ' - 3D Printed On-Demand | Adosia Space Fab';
        }
        return;
      }
      if (window.location.pathname && window.location.pathname.indexOf('/p/') === 0) {
        openProductFromPath(window.location.pathname, true);
        return;
      }
      var params = new URLSearchParams(window.location.search);
      var reqTab = params.get('tab');
      if (reqTab && ['marketplace', 'studio', 'verification', 'custom-stl', 'designer', 'orders', 'fleet'].indexOf(reqTab) !== -1) {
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

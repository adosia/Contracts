(function () {
  'use strict';

  var COLORS = [
    { id: 'obsidian', name: 'Obsidian Black', hex: '#3f3f46' },
    { id: 'chalk', name: 'Arctic White', hex: '#e4e4e7' },
    { id: 'signal', name: 'Signal Orange', hex: '#f97316' },
    { id: 'titanium', name: 'Titanium Grey', hex: '#71717a' },
    { id: 'cobalt', name: 'Cardano Cobalt', hex: '#3b82f6' },
    { id: 'sage', name: 'Olive Sage', hex: '#65a30d' },
  ];

  var COLOR_PALETTE_CYCLE = ['#f97316', '#3b82f6', '#65a30d', '#71717a', '#e4e4e7', '#3f3f46'];
  var THUMB_CACHE = {};

  var state = {
    mode: 'buyer',           // 'buyer' | 'operator'
    activeTab: 'marketplace',
    items: [],
    allItems: [],
    categories: [],
    printers: [],
    orders: [],
    attestations: [],
    searchQuery: '',
    categoryFilter: 'all',
    typeFilter: 'all',
    sortBy: 'featured',
    maxPrice: '',
    maxHours: '',
    selectedKey: null,
    activePartIndex: -1,
    material: 'PETG',
    color: COLORS[2],
    layerHeight: '0.20',
    infillPct: 20,
    supports: false,
    shippingMethod: 'usps_ground',
    quantity: 1,
    selectedPrinterId: null,
    cart: loadCartFromStorage(),
    activeOrder: null,
    pollTimer: null,
    tickTimer: null,
    quoteEndsAtMs: 0,
    quoteTotalSec: 60,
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

  function currentItem() {
    return (
      state.allItems.find(function (x) { return itemKey(x) === state.selectedKey; }) ||
      state.items.find(function (x) { return itemKey(x) === state.selectedKey; }) ||
      null
    );
  }

  // ---------------------------------------------------------------------------
  // Mode & Tab Navigation (Buyer Marketplace vs. Operator Portal)
  // ---------------------------------------------------------------------------

  function switchTab(tabId) {
    state.activeTab = tabId;
    var isOp = (tabId === 'orders' || tabId === 'fleet');
    state.mode = isOp ? 'operator' : 'buyer';

    document.getElementById('buyerNav').style.display = isOp ? 'none' : 'flex';
    document.getElementById('operatorNav').style.display = isOp ? 'flex' : 'none';
    var modeBtn = document.getElementById('btnModeToggle');
    modeBtn.textContent = isOp ? '← Back to Storefront' : 'Operator Portal';
    modeBtn.classList.toggle('is-operator', isOp);

    document.querySelectorAll('.tab-btn').forEach(function (b) {
      b.classList.toggle('active', b.dataset.tab === tabId);
    });
    document.querySelectorAll('.tab-panel').forEach(function (p) {
      p.classList.toggle('active', p.id === 'tab-' + tabId);
    });

    if (tabId === 'orders') loadOrdersAndAttestations();
    if (tabId === 'fleet') loadPrinters();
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
  document.getElementById('brandHome').addEventListener('click', function () { switchTab('marketplace'); });
  document.getElementById('brandHome').addEventListener('keydown', function (e) {
    if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); switchTab('marketplace'); }
  });
  document.getElementById('btnBackToMarket').addEventListener('click', function () { switchTab('marketplace'); });
  document.getElementById('btnHeroStudio').addEventListener('click', function () { switchTab('studio'); });
  document.getElementById('btnHeroUpload').addEventListener('click', function () {
    document.getElementById('stlFileInput').click();
  });

  // Reset Marketplace Filters
  document.getElementById('btnResetFilters').addEventListener('click', function () {
    state.searchQuery = '';
    state.categoryFilter = 'all';
    state.typeFilter = 'all';
    state.sortBy = 'featured';
    state.maxPrice = '';
    state.maxHours = '';
    document.getElementById('marketSearch').value = '';
    document.getElementById('marketSort').value = 'featured';
    document.getElementById('marketMaxPrice').value = '';
    document.getElementById('marketMaxHours').value = '';
    loadCatalog();
  });

  // Global Keyboard Shortcuts ('/' focuses search, 'Escape' closes modals/drawers)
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
  // Marketplace Search, Filters & Auto-Rendered 3D WebGL Thumbnails
  // ---------------------------------------------------------------------------

  var searchTimer = null;
  document.getElementById('marketSearch').addEventListener('input', function (e) {
    state.searchQuery = e.target.value;
    clearTimeout(searchTimer);
    searchTimer = setTimeout(loadCatalog, 150);
  });
  document.getElementById('marketSort').addEventListener('change', function (e) {
    state.sortBy = e.target.value;
    loadCatalog();
  });
  document.getElementById('marketMaxPrice').addEventListener('change', function (e) {
    state.maxPrice = e.target.value;
    loadCatalog();
  });
  document.getElementById('marketMaxHours').addEventListener('change', function (e) {
    state.maxHours = e.target.value;
    loadCatalog();
  });

  function renderCategoryChips() {
    var wrap = document.getElementById('marketCategoryChips');
    wrap.innerHTML = '';
    var chips = [
      { label: 'All Designs', cat: 'all', type: 'all' },
      { label: 'Featured Multi-Part Kits', cat: 'all', type: 'kit' },
    ];
    state.categories.forEach(function (cat) {
      chips.push({ label: cat, cat: cat, type: 'all' });
    });
    chips.push({ label: 'Single Parts', cat: 'all', type: 'single' });

    chips.forEach(function (c) {
      var isActive = (state.categoryFilter === c.cat && state.typeFilter === c.type);
      var btn = document.createElement('button');
      btn.type = 'button';
      btn.className = 'cat-chip' + (isActive ? ' active' : '');
      btn.textContent = c.label;
      btn.addEventListener('click', function () {
        state.categoryFilter = c.cat;
        state.typeFilter = c.type;
        loadCatalog();
      });
      wrap.appendChild(btn);
    });
  }

  async function ensureThumbnail(item, idx, imgEl) {
    var key = itemKey(item);
    if (THUMB_CACHE[key]) {
      imgEl.src = THUMB_CACHE[key];
      imgEl.style.display = 'block';
      return;
    }
    try {
      var urls = item.item_type === 'kit'
        ? item.parts.map(function (p) { return p.stl_url; })
        : ['/api/models/' + encodeURIComponent(item.model_id) + '/stl'];
      var bufs = await Promise.all(urls.map(function (u) {
        return fetch(u).then(function (r) { return r.arrayBuffer(); });
      }));
      var accentHex = COLOR_PALETTE_CYCLE[idx % COLOR_PALETTE_CYCLE.length];
      var dataUrl = window.AdosiaSTLViewer.renderThumbnail(bufs, accentHex);
      if (dataUrl) {
        THUMB_CACHE[key] = dataUrl;
        imgEl.src = dataUrl;
        imgEl.style.display = 'block';
        if (imgEl.nextElementSibling) imgEl.nextElementSibling.style.display = 'none';
      }
    } catch (_) {}
  }

  function renderMarketplaceGrid() {
    var grid = document.getElementById('marketGrid');
    grid.innerHTML = '';

    var kitsCount = state.allItems.filter(function (x) { return x.item_type === 'kit'; }).length;
    var singleCount = state.allItems.length - kitsCount;
    document.getElementById('heroCatalogStat').innerHTML =
      '<span class="dot orange"></span> ' + kitsCount + ' Multi-Part Kits &middot; ' + singleCount + ' Single Parts';

    var hasFilters = Boolean(
      state.searchQuery.trim() ||
      state.categoryFilter !== 'all' ||
      state.typeFilter !== 'all' ||
      state.maxPrice ||
      state.maxHours
    );
    var resCountEl = document.getElementById('marketResultCount');
    if (resCountEl) {
      resCountEl.textContent = 'Showing ' + state.items.length + ' of ' + state.allItems.length + ' designs';
    }
    var resetBtn = document.getElementById('btnResetFilters');
    if (resetBtn) {
      resetBtn.style.display = hasFilters ? 'inline-block' : 'none';
    }

    if (!state.items.length) {
      grid.innerHTML =
        '<div class="panel" style="grid-column:1/-1;text-align:center;padding:42px 24px">' +
          '<strong style="font-size:1rem">No designs match your current filters.</strong>' +
          '<div style="color:var(--text-2);font-size:0.84rem;margin-top:6px">Clear your search or budget filters, or upload a custom .STL directly into the 3D Studio.</div>' +
        '</div>';
      return;
    }

    state.items.forEach(function (item, idx) {
      var isKit = item.item_type === 'kit';
      var q = item.quote;
      var key = itemKey(item);
      var card = document.createElement('article');
      card.className = 'product-card' + (isKit ? ' is-kit' : '');

      var topLeftBadge = isKit
        ? '<span class="badge orange">' + item.total_pieces + '-PC KIT &middot; 10% OFF</span>'
        : '<span class="badge">SINGLE PART</span>';
      var topRightBadge = '<span class="badge">' + escapeHtml(item.recommended_material || state.material) + '</span>';

      var descLine = isKit
        ? escapeHtml(item.tagline || item.description || (item.part_count + ' interlocking STL parts'))
        : ('Watertight STL mesh &middot; ' + item.size_x_mm + ' &times; ' + item.size_y_mm + ' &times; ' + item.size_z_mm + ' mm (' + item.volume_cm3 + ' cm&sup3;)');

      card.innerHTML =
        '<div class="thumb-stage">' +
          '<img alt="' + escapeHtml(item.name) + '" style="display:' + (THUMB_CACHE[key] ? 'block' : 'none') + '" src="' + (THUMB_CACHE[key] || '') + '" />' +
          '<div class="thumb-placeholder" style="display:' + (THUMB_CACHE[key] ? 'none' : 'grid') + '">Rendering WebGL 3D preview...</div>' +
          '<div class="thumb-badges">' + topLeftBadge + topRightBadge + '</div>' +
          '<div class="thumb-hover-pill">Inspect in 3D Studio &rarr;</div>' +
        '</div>' +
        '<div class="product-body">' +
          '<div class="product-cat">' + escapeHtml(item.category) + '</div>' +
          '<div class="product-title">' + escapeHtml(item.name) + '</div>' +
          '<div class="product-tagline">' + descLine + '</div>' +
          '<div class="product-specs num">' +
            '<span class="spec-pill">' + q.filament_grams + 'g</span>' +
            '<span class="spec-pill">' + q.print_hours + ' hrs</span>' +
            (isKit ? '<span class="spec-pill">' + item.part_count + ' STLs</span>' : '') +
          '</div>' +
          '<div class="product-footer">' +
            '<div class="product-price num">$' + q.total_usd.toFixed(2) + '<small>USD</small></div>' +
            '<div class="product-actions">' +
              '<button class="btn btn-secondary btn-sm" data-inspect="' + escapeHtml(key) + '" type="button">3D Studio</button>' +
              '<button class="btn btn-cta btn-sm" style="width:auto;padding:7px 12px" data-addcart="' + escapeHtml(key) + '" type="button">+ Cart</button>' +
            '</div>' +
          '</div>' +
        '</div>';

      function openInStudio() {
        state.selectedKey = key;
        state.activePartIndex = -1;
        switchTab('studio');
      }
      card.querySelector('.thumb-stage').addEventListener('click', openInStudio);
      card.querySelector('.product-title').addEventListener('click', openInStudio);
      card.querySelector('[data-inspect]').addEventListener('click', openInStudio);
      card.querySelector('[data-addcart]').addEventListener('click', function () {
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
        });
      });

      grid.appendChild(card);

      var imgEl = card.querySelector('.thumb-stage img');
      if (!THUMB_CACHE[key]) {
        ensureThumbnail(item, idx, imgEl);
      }
    });
  }

  function round2(n) { return Math.round(n * 100) / 100; }

  // ---------------------------------------------------------------------------
  // Multi-Item Procurement Cart / BOM Drawer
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
    toast('Added ' + entry.quantity + '× ' + entry.name + ' to Procurement Cart.', 'ok');
  }

  function renderCartBadge() {
    var count = state.cart.reduce(function (acc, c) { return acc + (c.quantity || 1); }, 0);
    document.getElementById('cartBadgeCount').textContent = String(count);
  }

  function estimateCartShipping(totalGrams, method) {
    var parcel = Math.max(50, totalGrams + 95);
    var blocks = Math.max(0, (parcel - 150) / 100);
    if (method === 'local_pickup') return 0;
    if (method === 'usps_priority') return round2(9.50 + blocks * 0.65);
    if (method === 'ups_ground') return round2(8.75 + blocks * 0.50);
    return round2(5.25 + blocks * 0.45);
  }

  function renderCartDrawer() {
    var list = document.getElementById('cartItemsList');
    var cfg = document.getElementById('cartConfigSection');
    var sumBox = document.getElementById('cartSummaryBox');
    var btn = document.getElementById('btnCartCheckout');

    if (!state.cart.length) {
      list.innerHTML = '<div style="color:var(--text-3);font-size:0.86rem;text-align:center;padding:30px 10px">Your Procurement Cart is empty.<br/>Add multi-part kits or custom STLs from the Marketplace or 3D Studio.</div>';
      cfg.style.display = 'none';
      sumBox.innerHTML = '<div class="p-row total"><span>Total</span><span class="num">$0.00 USD</span></div>';
      btn.disabled = true;
      btn.style.opacity = '0.5';
      return;
    }

    cfg.style.display = 'flex';
    btn.disabled = false;
    btn.style.opacity = '1';
    list.innerHTML = '';

    var printTotal = 0;
    var gramsTotal = 0;
    var hoursTotal = 0;

    state.cart.forEach(function (c, idx) {
      var lineUsd = round2(c.unit_print_usd * c.quantity);
      printTotal += lineUsd;
      gramsTotal += c.unit_grams * c.quantity;
      hoursTotal += c.unit_hours * c.quantity;

      var thumbKey = c.item_type + ':' + c.model_id;
      var thumbHtml = THUMB_CACHE[thumbKey]
        ? '<img class="cart-thumb" src="' + THUMB_CACHE[thumbKey] + '" alt="' + escapeHtml(c.name) + '" />'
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
              '<button type="button" data-dec="' + idx + '">−</button>' +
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
    var shipUsd = estimateCartShipping(gramsTotal, shipMethod);
    var handlingUsd = 3.50;
    var grandTotal = round2(printTotal + handlingUsd + shipUsd);

    document.getElementById('cartWeightLbl').textContent = Math.round(gramsTotal + 95) + 'g combined box';
    sumBox.innerHTML =
      '<div class="p-row"><span>Parts &amp; Kits (' + gramsTotal.toFixed(0) + 'g &middot; ' + hoursTotal.toFixed(1) + 'h)</span><span class="num">$' + printTotal.toFixed(2) + '</span></div>' +
      '<div class="p-row"><span>Single-Box Prep &amp; Packing</span><span class="num">$' + handlingUsd.toFixed(2) + '</span></div>' +
      '<div class="p-row"><span>Combined Shipping</span><span class="num">' + (shipUsd === 0 ? 'Free' : '$' + shipUsd.toFixed(2)) + '</span></div>' +
      '<div class="p-row total"><span>Total (1 riverArk USD Invoice)</span><span class="num">$' + grandTotal.toFixed(2) + '</span></div>';
    btn.textContent = 'Pay $' + grandTotal.toFixed(2) + ' USD with riverArk';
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

  document.getElementById('btnCartCheckout').addEventListener('click', async function () {
    if (!state.cart.length) return;
    var printerId = document.getElementById('cartPrinterSelect').value || state.selectedPrinterId;
    if (!printerId) {
      toast('Select an Active ADA-bonded printer.', 'err');
      return;
    }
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
          shipping_method: document.getElementById('cartShipSelect').value || 'usps_ground',
          machine_id: printerId,
          buyer_name: document.getElementById('cartBuyerName').value || document.getElementById('buyerName').value || 'Community Buyer',
          shipping_address: document.getElementById('cartShippingAddress').value || document.getElementById('shippingAddress').value || '',
          shipping_zip: document.getElementById('cartShippingZip').value || document.getElementById('shippingZip').value || '33101',
        }),
      });
      document.getElementById('cartDrawerBackdrop').classList.remove('open');
      state.cart = [];
      saveCart();
      renderCartDrawer();
      openCheckoutModal(res);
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
      state.material = btn.dataset.mat;
      syncMaterialButtons();
      loadCatalog();
    });
  });

  document.querySelectorAll('#layerSeg .seg-btn').forEach(function (btn) {
    btn.addEventListener('click', function () {
      state.layerHeight = btn.dataset.lh;
      document.querySelectorAll('#layerSeg .seg-btn').forEach(function (b) { b.classList.toggle('active', b === btn); });
      loadCatalog();
    });
  });

  document.getElementById('infillRange').addEventListener('input', function (e) {
    state.infillPct = parseInt(e.target.value, 10) || 20;
    document.getElementById('infillLabel').textContent = state.infillPct + '% Infill';
  });
  document.getElementById('infillRange').addEventListener('change', loadCatalog);

  document.getElementById('btnSupports').addEventListener('click', function (e) {
    state.supports = !state.supports;
    e.target.classList.toggle('active', state.supports);
    e.target.textContent = 'Tree Supports: ' + (state.supports ? 'On' : 'Off');
    loadCatalog();
  });

  document.getElementById('qtyInput').addEventListener('change', function (e) {
    state.quantity = Math.max(1, parseInt(e.target.value, 10) || 1);
    loadCatalog();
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
    });
    document.getElementById('cartDrawerBackdrop').classList.add('open');
  });

  // Load Unified Catalog
  async function loadCatalog() {
    var baseParams = {
      material: state.material,
      layer_height: state.layerHeight,
      infill_pct: String(state.infillPct),
      supports: state.supports ? '1' : '0',
      quantity: String(state.quantity),
      shipping_method: state.shippingMethod,
      sort: state.sortBy,
    };
    var filteredParams = Object.assign({}, baseParams, {
      q: state.searchQuery,
      category: state.categoryFilter === 'all' ? '' : state.categoryFilter,
      type: state.typeFilter,
      max_price: state.maxPrice,
      max_hours: state.maxHours,
    });

    var [filtered, allData] = await Promise.all([
      api('/api/catalog?' + new URLSearchParams(filteredParams).toString()),
      api('/api/catalog?' + new URLSearchParams(baseParams).toString()),
    ]);

    state.items = filtered.items || [];
    state.allItems = allData.items || [];
    state.categories = allData.categories || [];
    renderCategoryChips();

    if (!currentItem() && state.allItems.length) {
      state.selectedKey = itemKey(state.allItems[0]);
      state.activePartIndex = -1;
    }

    renderMarketplaceGrid();
    renderCatalogStrip();
    if (state.activeTab === 'studio') {
      renderSelectedItem();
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
    state.allItems.forEach(function (item) {
      var isKit = item.item_type === 'kit';
      var card = document.createElement('div');
      card.className = 'model-card' + (isKit ? ' kit-card' : '') + (itemKey(item) === state.selectedKey ? ' selected' : '');
      var topBadge = isKit
        ? '<span class="badge orange">' + item.total_pieces + '-PC KIT</span>'
        : '<span class="badge">SINGLE</span>';
      var subLine = isKit
        ? escapeHtml(item.tagline || (item.part_count + ' interlocking parts'))
        : (item.size_x_mm + '×' + item.size_y_mm + '×' + item.size_z_mm + ' mm');

      card.innerHTML =
        '<div class="m-top"><span class="m-cat">' + escapeHtml(item.category) + '</span>' + topBadge + '</div>' +
        '<div class="m-name">' + escapeHtml(item.name) + '</div>' +
        '<div class="m-dims num">' + subLine + '</div>' +
        '<div class="m-foot">' +
          '<span class="m-price num">$' + item.quote.total_usd.toFixed(2) + '</span>' +
          '<span class="m-grams num">' + item.quote.filament_grams + 'g &middot; ' + item.quote.print_hours + 'h</span>' +
        '</div>';
      card.addEventListener('click', function () {
        if (state.selectedKey !== itemKey(item)) {
          state.selectedKey = itemKey(item);
          state.activePartIndex = -1;
          renderCatalogStrip();
          renderSelectedItem(true);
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
    document.getElementById('stageModelName').textContent = item.name;
    var typeTag = document.getElementById('stageTypeTag');
    if (isKit) {
      typeTag.style.display = 'inline-flex';
      typeTag.textContent = item.total_pieces + '-PART KIT · 10% BUNDLE';
    } else {
      typeTag.style.display = 'none';
    }

    document.getElementById('stageEngineTag').textContent =
      q.slicer_engine === 'analytical' ? 'Analytical Slicer' : (q.slicer_engine + ' CLI');
    document.getElementById('slicerBadge').innerHTML =
      '<span class="dot"></span> ' + (q.slicer_engine === 'analytical' ? 'Slicer Ready' : (q.slicer_engine + ' Live'));
    document.getElementById('matLabel').textContent = q.material_label || state.material;

    if (isKit && state.activePartIndex >= 0 && item.parts[state.activePartIndex]) {
      var fp = item.parts[state.activePartIndex];
      document.getElementById('hudDims').textContent = fp.size_x_mm + ' × ' + fp.size_y_mm + ' × ' + fp.size_z_mm;
      document.getElementById('hudVol').textContent = fp.volume_cm3;
    } else {
      document.getElementById('hudDims').textContent = item.size_x_mm + ' × ' + item.size_y_mm + ' × ' + item.size_z_mm;
      document.getElementById('hudVol').textContent = item.volume_cm3;
    }
    document.getElementById('hudGrams').textContent = q.filament_grams;
    document.getElementById('hudHours').textContent = q.print_hours;

    if (isKit) {
      insp.classList.add('show');
      var row = document.getElementById('kitPartsRow');
      row.innerHTML = '';

      var allBtn = document.createElement('button');
      allBtn.type = 'button';
      allBtn.className = 'part-pill' + (state.activePartIndex === -1 ? ' active' : '');
      allBtn.textContent = 'Full Build Plate (' + item.part_count + ' unique STL parts)';
      allBtn.addEventListener('click', function () {
        state.activePartIndex = -1;
        renderSelectedItem(true);
      });
      row.appendChild(allBtn);

      item.parts.forEach(function (p, idx) {
        var b = document.createElement('button');
        b.type = 'button';
        b.className = 'part-pill' + (state.activePartIndex === idx ? ' active' : '');
        b.textContent = p.quantity + '× ' + p.name;
        b.addEventListener('click', function () {
          state.activePartIndex = idx;
          renderSelectedItem(true);
        });
        row.appendChild(b);
      });

      var descEl = document.getElementById('kitDesc');
      if (state.activePartIndex >= 0 && item.parts[state.activePartIndex]) {
        var ap = item.parts[state.activePartIndex];
        descEl.innerHTML = '<strong>' + ap.quantity + '× ' + escapeHtml(ap.name) + ':</strong> ' + escapeHtml(ap.role) +
          ' <span class="mono" style="color:var(--text-3)">(' + ap.size_x_mm + '×' + ap.size_y_mm + '×' + ap.size_z_mm + ' mm)</span>';
      } else {
        descEl.innerHTML = '<strong>' + escapeHtml(item.difficulty) + ' &middot; Recommended ' + escapeHtml(item.recommended_material) + ':</strong> ' +
          escapeHtml(item.description) +
          (item.assembly_notes ? '<div style="margin-top:4px;color:var(--text-3)"><strong>Assembly:</strong> ' + escapeHtml(item.assembly_notes) + '</div>' : '');
      }
    } else {
      insp.classList.remove('show');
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
      ? '<div class="p-row" style="color:#34d399"><span>Multi-Part Kit Discount (10%)</span><span class="num">−$' + q.bundle_discount_usd.toFixed(2) + '</span></div>'
      : '';
    document.getElementById('priceSummary').innerHTML =
      '<div class="p-row"><span>Filament (' + escapeHtml(q.material) + ' &middot; ' + q.filament_grams + 'g)</span><span class="num">$' + q.material_usd.toFixed(2) + '</span></div>' +
      '<div class="p-row"><span>Machine Time (' + q.layer_height + 'mm &middot; ' + q.print_hours + 'h)</span><span class="num">$' + q.machine_usd.toFixed(2) + '</span></div>' +
      discountRow +
      '<div class="p-row"><span>Prep &amp; Packing (1 box)</span><span class="num">$' + q.handling_usd.toFixed(2) + '</span></div>' +
      '<div class="p-row"><span>' + escapeHtml(q.shipping_label) + '</span><span class="num">$' + q.shipping_usd.toFixed(2) + '</span></div>' +
      '<div class="p-row total"><span>Total (Non-Refundable USD)</span><span class="num">$' + q.total_usd.toFixed(2) + '</span></div>';

    document.getElementById('checkoutBtn').textContent =
      (isKit ? 'Instant Buy Kit — $' : 'Instant Buy — $') + q.total_usd.toFixed(2) + ' USD with riverArk';
  }

  // Drag & Drop .STL upload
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
      state.activePartIndex = -1;
      lastRendered3DKey = null;
      toast('Loaded ' + res.model.name + ' (' + res.model.volume_cm3 + ' cm³) — ready for USD checkout!', 'ok');
      await loadCatalog();
      switchTab('studio');
    } catch (e) {
      toast('STL upload failed: ' + e.message, 'err');
    }
  }

  // ---------------------------------------------------------------------------
  // Printers, Fleet & Operator Console
  // ---------------------------------------------------------------------------

  async function loadPrinters() {
    var data = await api('/api/printers');
    state.printers = data.printers || [];
    document.getElementById('oracleVkey').textContent = data.oracle_vkey || '';
    var activePrinters = state.printers.filter(function (p) { return p.status === 'Active'; });
    var totalBond = activePrinters.reduce(function (acc, p) { return acc + (p.bond_ada || 0); }, 0);
    document.getElementById('heroFleetStat').innerHTML =
      '<span class="dot blue"></span> ' + activePrinters.length + ' Active Bonded Printers (' + Math.round(totalBond).toLocaleString() + ' ADA Bonded)';
    var kpiBonded = document.getElementById('opKpiBonded');
    if (kpiBonded) kpiBonded.textContent = Math.round(totalBond).toLocaleString() + ' ADA';

    if (!state.selectedPrinterId && state.printers.length) {
      state.selectedPrinterId = (activePrinters[0] || state.printers[0]).machine_id;
    }
    renderPrinterSelector();
    renderCartPrinterSelect();
    renderFleetList();
  }

  function renderCartPrinterSelect() {
    var sel = document.getElementById('cartPrinterSelect');
    sel.innerHTML = '';
    state.printers.filter(function (p) { return p.status === 'Active'; }).forEach(function (p) {
      var opt = document.createElement('option');
      opt.value = p.machine_id;
      opt.textContent = p.display_name + ' (' + p.bond_ada + ' ADA · $' + p.available_cap_usd + ' cap · ' + p.region_code + ')';
      if (p.machine_id === state.selectedPrinterId) opt.selected = true;
      sel.appendChild(opt);
    });
  }

  function renderPrinterSelector() {
    var wrap = document.getElementById('printerSelector');
    wrap.innerHTML = '';
    state.printers.forEach(function (p) {
      var utilPct = p.max_active_usd > 0 ? Math.min(100, Math.round((p.available_cap_usd / p.max_active_usd) * 100)) : 0;
      var shipRate = (p.jobs_completed + p.jobs_missed) > 0
        ? Math.round((p.jobs_completed / (p.jobs_completed + p.jobs_missed)) * 100) + '%'
        : 'New';
      var el = document.createElement('div');
      el.className = 'printer-opt' + (p.machine_id === state.selectedPrinterId ? ' selected' : '');
      el.innerHTML =
        '<div class="printer-opt-top">' +
          '<span class="printer-opt-name">' + escapeHtml(p.display_name) + '</span>' +
          '<span class="badge ' + (p.status === 'Active' ? 'blue' : 'danger') + '">' + p.bond_ada + ' ADA</span>' +
        '</div>' +
        '<div class="printer-opt-sub num">' +
          '<span>' + escapeHtml(p.region_code) + ' &middot; ' + escapeHtml(p.printer_driver.toUpperCase()) + '</span>' +
          '<span>' + shipRate + ' (' + p.jobs_completed + ' ships) &middot; <strong>$' + p.available_cap_usd + ' cap</strong></span>' +
        '</div>' +
        '<div class="cap-bar"><span style="width:' + utilPct + '%"></span></div>';
      el.addEventListener('click', function () {
        state.selectedPrinterId = p.machine_id;
        renderPrinterSelector();
        renderCartPrinterSelect();
      });
      wrap.appendChild(el);
    });
  }

  function renderFleetList() {
    var wrap = document.getElementById('fleetList');
    wrap.innerHTML = '';
    state.printers.forEach(function (p) {
      var el = document.createElement('div');
      el.className = 'order-card';
      el.innerHTML =
        '<div class="order-head">' +
          '<div>' +
            '<strong style="font-size:0.94rem">' + escapeHtml(p.display_name) + '</strong> ' +
            '<span class="mono" style="font-size:0.75rem;color:var(--text-3)">' + escapeHtml(p.machine_id) + '</span>' +
            '<div style="font-size:0.78rem;color:var(--text-2);margin-top:3px">' +
              escapeHtml(p.printer_model || '3D Printer') + ' &middot; Driver: <strong>' + escapeHtml(p.printer_driver.toUpperCase()) + '</strong>' +
              (p.printer_endpoint ? ' (' + escapeHtml(p.printer_endpoint) + ')' : '') +
            '</div>' +
          '</div>' +
          '<div style="display:flex;gap:6px;align-items:center">' +
            '<span class="badge ' + (p.status === 'Active' ? 'green' : 'orange') + '">' + escapeHtml(p.status) + '</span>' +
            '<span class="badge blue">' + p.bond_ada + ' ADA Bond</span>' +
          '</div>' +
        '</div>' +
        '<div class="order-body-grid" style="margin-top:12px">' +
          '<div class="ship-box">' +
            '<div class="ship-box-title">Cardano ADA Bond &amp; CIP-68 Rep</div>' +
            '<div class="num"><strong>' + p.bond_ada + ' ADA</strong> ($' + p.bond_usd + ') &middot; ' + (p.staking_yield_enabled ? 'Earning Staking Yield' : 'Unstaked') + '</div>' +
            '<div style="color:var(--text-2);margin-top:2px" class="num">' + p.jobs_completed + ' verified ships &middot; ' + p.jobs_missed + ' missed &middot; Max cap $' + p.max_active_usd + '</div>' +
          '</div>' +
          '<div class="ship-box">' +
            '<div class="ship-box-title">riverArk USD Rail</div>' +
            '<div><strong>' + escapeHtml(p.settlement_rail) + '</strong></div>' +
            '<div style="color:var(--text-2);margin-top:2px">Available cap: <strong class="num">$' + p.available_cap_usd + ' USD</strong></div>' +
          '</div>' +
        '</div>' +
        '<div style="margin-top:12px;display:flex;gap:8px;flex-wrap:wrap">' +
          '<button class="btn btn-secondary btn-sm" data-probe="' + escapeHtml(p.machine_id) + '">Test Live Printer</button>' +
          '<button class="btn btn-secondary btn-sm" data-topup="' + escapeHtml(p.machine_id) + '">+200 ADA TopUp</button>' +
          (p.status === 'Active' ? '<button class="btn btn-danger btn-sm" data-cooldown="' + escapeHtml(p.machine_id) + '">7-Day Cooldown</button>' : '') +
        '</div>';
      wrap.appendChild(el);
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
    document.getElementById('hwFieldsBambu').style.display = drv === 'bambu' ? 'grid' : 'none';
    document.getElementById('hwFieldsRest').style.display = (drv === 'octoprint' || drv === 'moonraker') ? 'grid' : 'none';
    document.getElementById('hwTestStatus').className = 'hw-status';
  }
  driverSel.addEventListener('change', syncHardwareFields);
  syncHardwareFields();

  function collectPrinterFormBody() {
    var form = document.getElementById('printerForm');
    var fd = new FormData(form);
    var body = {};
    fd.forEach(function (v, k) { body[k] = v; });
    body.bond_ada = parseFloat(body.bond_ada);
    if (body.printer_driver === 'octoprint' || body.printer_driver === 'moonraker') {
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
      loadPrinters();
    } catch (err) {
      toast(err.message, 'err');
    }
  });

  // Studio Instant Checkout
  document.getElementById('checkoutBtn').addEventListener('click', async function () {
    var item = currentItem();
    if (!item || !state.selectedPrinterId) {
      toast('Select a kit/model and an ADA-bonded printer.', 'err');
      return;
    }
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
        quantity: state.quantity,
        machine_id: state.selectedPrinterId,
        buyer_name: document.getElementById('buyerName').value || 'Community Buyer',
        shipping_address: document.getElementById('shippingAddress').value || '',
        shipping_zip: document.getElementById('shippingZip').value || '33101',
      };
      var res = await api('/api/orders', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify(payload),
      });
      openCheckoutModal(res);
    } catch (e) {
      toast(e.message, 'err');
    }
  });

  function openCheckoutModal(resp) {
    state.activeOrder = resp.order;
    var pay = resp.payment;
    document.getElementById('modalPayAmt').textContent = '$' + resp.order.total_usd.toFixed(2) + ' USD';
    document.getElementById('modalOrderMeta').textContent =
      resp.order.model_name + ' → ' + resp.order.machine_id;

    window.riverarkQR.draw(document.getElementById('qrCanvas'), pay.bolt11_qr);
    document.getElementById('btnCashApp').href = pay.cash_app_url;
    document.getElementById('btnStrike').href = pay.strike_url;
    document.getElementById('btnLightning').href = pay.lightning_url;
    document.getElementById('btnCopyInv').onclick = function () {
      navigator.clipboard && navigator.clipboard.writeText(pay.bolt11);
      toast('Copied BOLT11 invoice to clipboard.', 'ok');
    };

    document.getElementById('btnSimPay').style.display = pay.sandbox ? 'inline-flex' : 'none';
    document.getElementById('btnRenewInv').style.display = 'none';

    state.quoteTotalSec = Math.max(15, pay.remaining_seconds || 60);
    state.quoteEndsAtMs = Date.now() + state.quoteTotalSec * 1000;
    document.getElementById('checkoutModal').classList.add('open');
    startPolling();
  }

  function closeCheckoutModal() {
    document.getElementById('checkoutModal').classList.remove('open');
    clearInterval(state.pollTimer);
    clearInterval(state.tickTimer);
    state.activeOrder = null;
  }

  function startPolling() {
    clearInterval(state.pollTimer);
    clearInterval(state.tickTimer);

    function tick() {
      var left = Math.max(0, Math.ceil((state.quoteEndsAtMs - Date.now()) / 1000));
      var pct = Math.max(0, Math.min(100, (left / state.quoteTotalSec) * 100));
      document.getElementById('modalPayBar').style.width = pct + '%';
      var el = document.getElementById('modalCountdown');
      if (left > 0) {
        el.textContent = 'Quote locked for ' + left + 's · Non-refundable Strike USD settlement';
      } else {
        el.textContent = 'Quote expired';
        document.getElementById('btnRenewInv').style.display = 'inline-flex';
        clearInterval(state.tickTimer);
      }
    }
    tick();
    state.tickTimer = setInterval(tick, 1000);

    state.pollTimer = setInterval(async function () {
      if (!state.activeOrder) return;
      try {
        var st = await api('/api/orders/' + encodeURIComponent(state.activeOrder.order_id) + '/status');
        if (st.order.payment_status === 'paid') {
          var oid = st.order.order_id;
          closeCheckoutModal();
          toast('USD settled via riverArk! Order ' + oid + ' dispatched to ' + st.order.machine_id + '.', 'ok');
          loadPrinters();
          loadOrdersAndAttestations();
        } else if (st.order.payment_status === 'timed_out' || st.order.payment_status === 'cancelled') {
          document.getElementById('btnRenewInv').style.display = 'inline-flex';
        }
      } catch (_) {}
    }, 3000);
  }

  document.getElementById('btnCloseModal').addEventListener('click', closeCheckoutModal);
  document.getElementById('btnSimPay').addEventListener('click', async function () {
    if (!state.activeOrder) return;
    try {
      var st = await api('/api/orders/' + encodeURIComponent(state.activeOrder.order_id) + '/simulate-pay', { method: 'POST' });
      closeCheckoutModal();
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

  // Fulfillment Orders & Attestations (Operator Portal)
  async function loadOrdersAndAttestations() {
    var [ordData, attData] = await Promise.all([api('/api/orders'), api('/api/attestations')]);
    state.orders = ordData.orders || [];
    state.attestations = attData.attestations || [];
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
    renderOrders();
    renderAttestations();
  }

  function renderOrders() {
    var wrap = document.getElementById('ordersList');
    if (!state.orders.length) {
      wrap.innerHTML = '<div style="color:var(--text-3);font-size:0.85rem;padding:20px 0">No print orders yet — create one from the Marketplace or Print Studio.</div>';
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
            parts.map(function (p) { return p.quantity + '× ' + escapeHtml(p.name); }).join(' · ') + '</div>'
        : '';
      var rescueTag = o.rescued_from
        ? '<span class="badge green" style="margin-left:4px">RESCUED FROM ' + escapeHtml(o.rescued_from) + '</span>'
        : '';

      var card = document.createElement('div');
      card.className = 'order-card';
      card.innerHTML =
        '<div class="order-head">' +
          '<div>' +
            '<strong style="font-size:0.95rem">' + escapeHtml(o.model_name) + '</strong> ' +
            (o.item_type === 'kit' ? '<span class="badge orange" style="margin-right:4px">KIT</span>' : '') +
            (o.item_type === 'bundle' ? '<span class="badge blue" style="margin-right:4px">CART BOM</span>' : '') +
            '<span class="mono" style="font-size:0.75rem;color:var(--text-3)">' + escapeHtml(o.order_id) + '</span>' +
            rescueTag +
            '<div style="font-size:0.78rem;color:var(--text-2);margin-top:2px">' +
              escapeHtml(o.material) + ' (' + escapeHtml(o.color || 'obsidian') + ') &middot; ' +
              escapeHtml(o.layer_height || '0.20') + 'mm &middot; ' + (o.infill_pct || 20) + '% infill &middot; ' + o.filament_grams + 'g' +
            '</div>' +
            partsSummary +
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
          '<div class="step ' + (slashed ? 'err' : (shipped ? 'done' : '')) + '">4. CIP-68 Proof</div>' +
        '</div>' +

        '<div class="order-body-grid">' +
          '<div class="ship-box">' +
            '<div class="ship-box-title">Ship To (' + escapeHtml((o.shipping_method || 'usps_ground').replace('_', ' ').toUpperCase()) + ')</div>' +
            '<div><strong>' + escapeHtml(o.buyer_name) + '</strong></div>' +
            '<div style="color:var(--text-2)">' + escapeHtml(o.shipping_address || 'Address on file') + ' ' + escapeHtml(o.shipping_zip) + '</div>' +
            (o.print_job_id ? '<div class="mono" style="font-size:0.72rem;color:var(--text-3);margin-top:4px">Job: ' + escapeHtml(o.print_job_id) + '</div>' : '') +
          '</div>' +
          '<div class="ship-box">' +
            '<div class="ship-box-title">Carrier &amp; Buyer Protection</div>' +
            (shipped
              ? '<div style="color:#34d399;font-weight:600">' + escapeHtml(o.carrier) + ': ' +
                  (o.tracking_url
                    ? '<a href="' + escapeHtml(o.tracking_url) + '" target="_blank" rel="noopener" style="color:#6ee7b7">' + escapeHtml(o.tracking_number) + '</a>'
                    : escapeHtml(o.tracking_number)) +
                '</div><div style="font-size:0.75rem;color:var(--text-2);margin-top:3px">CIP-68 Reputation +1 Signed</div>'
              : refunded
                ? '<div style="color:#60a5fa;font-weight:600">Operator Self-Refunded via Strike</div><div class="mono" style="font-size:0.74rem;color:var(--text-2);margin-top:2px">' + escapeHtml(o.refund_reference) + ' (No ADA slash)</div>'
              : slashed
                ? '<div style="color:#f87171;font-weight:600">Missed deadline — ADA bond donated to Cardano Treasury</div>'
                : paid
                  ? '<div style="display:flex;gap:6px;margin-bottom:8px">' +
                      '<select data-carrier="' + escapeHtml(o.order_id) + '" style="width:86px;padding:6px"><option>USPS</option><option>UPS</option><option>FEDEX</option></select>' +
                      '<input data-track="' + escapeHtml(o.order_id) + '" type="text" placeholder="Tracking #" style="padding:6px 8px" />' +
                    '</div>' +
                    '<div style="display:flex;gap:6px;flex-wrap:wrap">' +
                      '<button class="btn btn-green btn-sm" data-ship="' + escapeHtml(o.order_id) + '">Confirm Ship &amp; Sign Proof</button>' +
                      '<a class="btn btn-secondary btn-sm" href="/api/orders/' + encodeURIComponent(o.order_id) + '/packing-slip" target="_blank" rel="noopener">Packing Slip</a>' +
                      '<a class="btn btn-secondary btn-sm" href="/track/' + encodeURIComponent(o.order_id) + '" target="_blank" rel="noopener">Track Page</a>' +
                      '<button class="btn btn-secondary btn-sm" data-refund="' + escapeHtml(o.order_id) + '">Self-Refund (Strike)</button>' +
                      '<button class="btn btn-danger btn-sm" data-rescue="' + escapeHtml(o.order_id) + '">Rescue → Backup Printer</button>' +
                    '</div>'
                  : '<div style="color:var(--text-3)">Awaiting riverArk Lightning USD payment.</div>'
            ) +
          '</div>' +
        '</div>';
      wrap.appendChild(card);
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
          toast('Shipped ' + oid + ' & signed Ed25519 Plutus V3 CIP-68 attestation!', 'ok');
          loadOrdersAndAttestations();
          loadPrinters();
        } catch (e) { toast(e.message, 'err'); }
      });
    });

    wrap.querySelectorAll('[data-refund]').forEach(function (btn) {
      btn.addEventListener('click', async function () {
        var ref = window.prompt('Enter Strike / Lightning refund receipt ID (avoids 2× ADA slash):', 'strike-refund-' + Date.now());
        if (!ref) return;
        try {
          await api('/api/orders/' + encodeURIComponent(btn.dataset.refund) + '/self-refund', {
            method: 'POST',
            headers: { 'Content-Type': 'application/json' },
            body: JSON.stringify({ refund_reference: ref }),
          });
          toast('Recorded direct Strike self-refund — bond spared.', 'ok');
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
      wrap.innerHTML = '<div style="color:var(--text-3);font-size:0.83rem">Ship an order to generate your first Plutus V3 Ed25519 attestation.</div>';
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

  document.getElementById('btnAdminToken').addEventListener('click', function () {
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
  });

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

  // Boot
  renderSwatches();
  syncMaterialButtons();
  renderCartBadge();
  loadCatalog();
  loadPrinters();

  // Auto-watch models/ & models/kits/ every 5s so Claude's newly generated designs appear live!
  var knownKeys = null;
  setInterval(async function () {
    if (state.mode !== 'buyer') return;
    try {
      var data = await api('/api/catalog?material=' + encodeURIComponent(state.material));
      var incoming = data.items || [];
      var keys = incoming.map(itemKey);
      if (knownKeys === null) {
        knownKeys = keys;
        return;
      }
      var added = incoming.filter(function (x) { return knownKeys.indexOf(itemKey(x)) === -1; });
      if (added.length || keys.length !== knownKeys.length) {
        knownKeys = keys;
        if (added.length) {
          toast('New 3D design ready in Marketplace: ' + added[added.length - 1].name, 'ok');
        }
        loadCatalog();
      }
    } catch (_) {}
  }, 5000);
}());

(function () {
  'use strict';

  var state = {
    models: [],
    printers: [],
    orders: [],
    attestations: [],
    selectedModelId: null,
    selectedPrinterId: null,
    material: 'PLA',
    quantity: 1,
    activeOrder: null,
    pollTimer: null,
    tickTimer: null,
    quoteEndsAtMs: 0,
  };

  var viewer = new window.AdosiaSTLViewer(document.getElementById('stlCanvas'));

  function showMsg(text, kind) {
    var el = document.getElementById('globalMsg');
    el.textContent = text;
    el.className = 'msg show ' + (kind === 'err' ? 'err' : 'ok');
    clearTimeout(el._t);
    el._t = setTimeout(function () { el.className = 'msg'; }, 6000);
  }

  async function api(path, opts) {
    var res = await fetch(path, opts || {});
    var json = await res.json().catch(function () { return {}; });
    if (!res.ok) throw new Error(json.error || ('HTTP ' + res.status));
    return json;
  }

  // Tabs
  document.querySelectorAll('.tab-btn').forEach(function (btn) {
    btn.addEventListener('click', function () {
      document.querySelectorAll('.tab-btn').forEach(function (b) { b.classList.remove('active'); });
      document.querySelectorAll('.tab-panel').forEach(function (p) { p.classList.remove('active'); });
      btn.classList.add('active');
      document.getElementById('tab-' + btn.dataset.tab).classList.add('active');
      if (btn.dataset.tab === 'orders') loadOrdersAndAttestations();
      if (btn.dataset.tab === 'operators') loadPrinters();
    });
  });

  async function loadModels() {
    var data = await api('/api/models?material=' + encodeURIComponent(state.material));
    state.models = data.models || [];
    if (!state.selectedModelId && state.models.length) {
      state.selectedModelId = state.models[0].model_id;
    }
    renderModels();
    if (state.selectedModelId) {
      loadModel3D(state.selectedModelId);
    }
  }

  async function loadModel3D(modelId) {
    try {
      var resp = await fetch('/api/models/' + encodeURIComponent(modelId) + '/stl');
      if (resp.ok) {
        viewer.loadBuffer(await resp.arrayBuffer());
      }
    } catch (_) {}
  }

  function currentModel() {
    return state.models.find(function (m) { return m.model_id === state.selectedModelId; }) || null;
  }

  function renderModels() {
    var el = document.getElementById('modelList');
    el.innerHTML = '';
    state.models.forEach(function (m) {
      var div = document.createElement('div');
      div.className = 'model-tile' + (m.model_id === state.selectedModelId ? ' selected' : '');
      div.innerHTML =
        '<div class="title">' + escapeHtml(m.name) + '</div>' +
        '<div class="meta">' + m.size_x_mm + '×' + m.size_y_mm + '×' + m.size_z_mm + ' mm &middot; ' + m.quote.filament_grams + 'g</div>' +
        '<div class="price">$' + m.quote.total_usd.toFixed(2) + ' USD</div>';
      div.addEventListener('click', function () {
        state.selectedModelId = m.model_id;
        renderModels();
        loadModel3D(m.model_id);
      });
      el.appendChild(div);
    });
    renderQuote();
  }

  function renderQuote() {
    var box = document.getElementById('quoteBox');
    var m = currentModel();
    if (!m) { box.innerHTML = 'No model selected.'; return; }
    var q = m.quote;
    var qty = state.quantity;
    var matUsd = (q.material_usd * qty).toFixed(2);
    var machUsd = (q.machine_usd * qty).toFixed(2);
    var total = (q.material_usd * qty + q.machine_usd * qty + q.handling_usd + q.shipping_usd).toFixed(2);
    box.innerHTML =
      '<div class="quote-row"><span>Model</span><strong>' + escapeHtml(m.name) + ' (' + m.volume_cm3 + ' cm&sup3;)</strong></div>' +
      '<div class="quote-row"><span>Filament (' + state.material + ')</span><span>' + (q.filament_grams * qty).toFixed(1) + 'g &middot; $' + matUsd + '</span></div>' +
      '<div class="quote-row"><span>Print Time</span><span>' + (q.print_hours * qty).toFixed(2) + ' hrs &middot; $' + machUsd + '</span></div>' +
      '<div class="quote-row"><span>Prep + Carrier Shipping</span><span>$' + (q.handling_usd + q.shipping_usd).toFixed(2) + '</span></div>' +
      '<div class="quote-row total"><span>Non-Refundable USD Total</span><span>$' + total + ' USD</span></div>';
  }

  async function loadPrinters() {
    var data = await api('/api/printers');
    state.printers = data.printers || [];
    document.getElementById('oracleVkey').textContent = data.oracle_vkey || '';
    if (!state.selectedPrinterId && state.printers.length) {
      var active = state.printers.find(function (p) { return p.status === 'Active'; });
      state.selectedPrinterId = (active || state.printers[0]).machine_id;
    }
    renderPrinterSelector();
    renderOperatorList();
  }

  function renderPrinterSelector() {
    var wrap = document.getElementById('printerSelector');
    wrap.innerHTML = '';
    state.printers.forEach(function (p) {
      var div = document.createElement('div');
      div.className = 'printer-card' + (p.machine_id === state.selectedPrinterId ? ' selected' : '');
      var badge = p.status === 'Active'
        ? '<span class="pill green">' + escapeHtml(p.tier) + '</span>'
        : '<span class="pill warn">' + escapeHtml(p.status) + '</span>';
      div.innerHTML =
        '<div class="printer-head"><strong>' + escapeHtml(p.display_name) + '</strong>' + badge + '</div>' +
        '<div class="printer-stats">' +
          '<span><strong>' + p.bond_ada + ' ADA</strong> bonded ($' + p.bond_usd + ')</span>' +
          '<span>Cap: <strong>$' + p.available_cap_usd + '</strong> USD</span>' +
          '<span>CIP-68: <strong>' + p.jobs_completed + ' shipped</strong> / ' + p.jobs_missed + ' missed</span>' +
          '<span>' + escapeHtml(p.region_code) + ' &middot; ' + escapeHtml(p.settlement_rail) + '</span>' +
        '</div>';
      div.addEventListener('click', function () {
        state.selectedPrinterId = p.machine_id;
        renderPrinterSelector();
      });
      wrap.appendChild(div);
    });
  }

  function renderOperatorList() {
    var wrap = document.getElementById('operatorList');
    wrap.innerHTML = '';
    state.printers.forEach(function (p) {
      var div = document.createElement('div');
      div.className = 'printer-card';
      div.style.cursor = 'default';
      div.innerHTML =
        '<div class="printer-head">' +
          '<div><strong>' + escapeHtml(p.display_name) + '</strong> <span class="mono" style="font-size:0.75rem;color:var(--muted)">(' + escapeHtml(p.machine_id) + ')</span></div>' +
          '<span class="pill ' + (p.status === 'Active' ? 'green' : 'warn') + '">' + escapeHtml(p.status) + '</span>' +
        '</div>' +
        '<div class="printer-stats">' +
          '<span>Bond: <strong>' + p.bond_ada + ' ADA</strong>' + (p.staking_yield_enabled ? ' (Earning Staking Yield)' : '') + '</span>' +
          '<span>Max Active USD: <strong>$' + p.max_active_usd + '</strong></span>' +
          '<span>CIP-68 Rep: <strong>' + p.jobs_completed + ' OK</strong> / ' + p.jobs_missed + ' slashed</span>' +
          '<span>Driver: <strong>' + escapeHtml(p.printer_driver) + '</strong></span>' +
        '</div>' +
        '<div class="row-inline" style="margin-top:10px">' +
          '<button class="btn btn-secondary btn-sm" data-topup="' + escapeHtml(p.machine_id) + '">+200 ADA TopUp</button>' +
          (p.status === 'Active' ? '<button class="btn btn-danger btn-sm" data-cooldown="' + escapeHtml(p.machine_id) + '">Request 7d Cooldown</button>' : '') +
        '</div>';
      wrap.appendChild(div);
    });

    wrap.querySelectorAll('[data-topup]').forEach(function (btn) {
      btn.addEventListener('click', async function () {
        try {
          await api('/api/printers/' + encodeURIComponent(btn.dataset.topup) + '/topup', {
            method: 'POST',
            headers: { 'Content-Type': 'application/json' },
            body: JSON.stringify({ added_ada: 200 }),
          });
          showMsg('Topped up +200 ADA bond on ' + btn.dataset.topup, 'ok');
          loadPrinters();
        } catch (e) { showMsg(e.message, 'err'); }
      });
    });

    wrap.querySelectorAll('[data-cooldown]').forEach(function (btn) {
      btn.addEventListener('click', async function () {
        try {
          await api('/api/printers/' + encodeURIComponent(btn.dataset.cooldown) + '/cooldown', { method: 'POST' });
          showMsg(btn.dataset.cooldown + ' entered 7-day Cooldown (new routing paused).', 'ok');
          loadPrinters();
        } catch (e) { showMsg(e.message, 'err'); }
      });
    });
  }

  // Material & Quantity controls
  document.getElementById('materialSelect').addEventListener('change', function (e) {
    state.material = e.target.value;
    loadModels();
  });
  document.getElementById('qtyInput').addEventListener('input', function (e) {
    state.quantity = Math.max(1, parseInt(e.target.value, 10) || 1);
    renderQuote();
  });

  // Drag & drop STL upload
  var dz = document.getElementById('dropzone');
  var fileInput = document.getElementById('stlFileInput');
  dz.addEventListener('click', function () { fileInput.click(); });
  dz.addEventListener('dragover', function (e) { e.preventDefault(); dz.classList.add('dragover'); });
  dz.addEventListener('dragleave', function () { dz.classList.remove('dragover'); });
  dz.addEventListener('drop', function (e) {
    e.preventDefault();
    dz.classList.remove('dragover');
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
      state.selectedModelId = res.model.model_id;
      showMsg('Loaded ' + res.model.name + ' (' + res.model.volume_cm3 + ' cm³) — ready for USD checkout!', 'ok');
      await loadModels();
    } catch (e) {
      showMsg('STL upload failed: ' + e.message, 'err');
    }
  }

  // Checkout
  document.getElementById('checkoutBtn').addEventListener('click', async function () {
    if (!state.selectedModelId || !state.selectedPrinterId) {
      showMsg('Select a 3D model and an ADA-bonded printer first.', 'err');
      return;
    }
    try {
      var payload = {
        model_id: state.selectedModelId,
        material: state.material,
        quantity: state.quantity,
        machine_id: state.selectedPrinterId,
        buyer_name: document.getElementById('buyerName').value || 'Community Buyer',
        shipping_zip: document.getElementById('shippingZip').value || '33101',
      };
      var res = await api('/api/orders', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify(payload),
      });
      openCheckoutModal(res);
    } catch (e) {
      showMsg(e.message, 'err');
    }
  });

  function openCheckoutModal(resp) {
    state.activeOrder = resp.order;
    var pay = resp.payment;
    document.getElementById('modalOrderMeta').textContent =
      resp.order.order_id + ' · ' + resp.order.model_name + ' · $' + resp.order.total_usd.toFixed(2) + ' USD → ' + resp.order.machine_id;

    window.riverarkQR.draw(document.getElementById('qrCanvas'), pay.bolt11_qr);
    document.getElementById('btnCashApp').href = pay.cash_app_url;
    document.getElementById('btnStrike').href = pay.strike_url;
    document.getElementById('btnLightning').href = pay.lightning_url;
    document.getElementById('btnCopyInv').onclick = function () {
      navigator.clipboard && navigator.clipboard.writeText(pay.bolt11);
      showMsg('Copied BOLT11 invoice to clipboard.', 'ok');
    };

    var simBtn = document.getElementById('btnSimPay');
    simBtn.style.display = pay.sandbox ? 'inline-flex' : 'none';
    document.getElementById('btnRenewInv').style.display = 'none';

    state.quoteEndsAtMs = Date.now() + (pay.remaining_seconds || 60) * 1000;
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
      var el = document.getElementById('modalCountdown');
      if (left > 0) {
        el.textContent = 'Lightning quote valid for ' + left + 's (non-refundable USD settlement)';
      } else {
        el.textContent = 'Invoice expired.';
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
          showMsg('Payment settled in USD! Order ' + oid + ' dispatched to ' + st.order.machine_id + '.', 'ok');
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
      showMsg('Sandbox Lightning settled! Order ' + st.order.order_id + ' queued & dispatched (' + st.order.print_job_id + ').', 'ok');
      loadPrinters();
      loadOrdersAndAttestations();
    } catch (e) { showMsg(e.message, 'err'); }
  });

  document.getElementById('btnRenewInv').addEventListener('click', async function () {
    if (!state.activeOrder) return;
    try {
      var st = await api('/api/orders/' + encodeURIComponent(state.activeOrder.order_id) + '/renew', { method: 'POST' });
      openCheckoutModal(st);
    } catch (e) { showMsg(e.message, 'err'); }
  });

  // Orders & Attestations
  async function loadOrdersAndAttestations() {
    var [ordData, attData] = await Promise.all([api('/api/orders'), api('/api/attestations')]);
    state.orders = ordData.orders || [];
    state.attestations = attData.attestations || [];
    document.getElementById('oracleVkey').textContent = attData.oracle_vkey || '';
    renderOrders();
    renderAttestations();
  }

  function renderOrders() {
    var body = document.getElementById('ordersBody');
    if (!state.orders.length) {
      body.innerHTML = '<tr><td colspan="6" style="color:var(--muted)">No orders yet — create one in the Storefront tab.</td></tr>';
      return;
    }
    body.innerHTML = '';
    state.orders.forEach(function (o) {
      var tr = document.createElement('tr');
      var payPill = o.payment_status === 'paid'
        ? '<span class="pill green">PAID (Strike USD)</span>'
        : '<span class="pill warn">' + escapeHtml(o.payment_status) + '</span>';

      var actions = '';
      if (o.payment_status === 'paid' && o.fulfillment_status !== 'shipped' && o.fulfillment_status !== 'slashed_missed_deadline') {
        actions =
          '<div class="row-inline" style="margin-bottom:6px">' +
            '<input data-track="' + escapeHtml(o.order_id) + '" placeholder="USPS tracking #" style="width:135px;padding:5px 7px;font-size:0.78rem" />' +
            '<button class="btn btn-green btn-sm" data-ship="' + escapeHtml(o.order_id) + '">Ship &amp; Attest</button>' +
          '</div>' +
          '<button class="btn btn-danger btn-sm" data-slash="' + escapeHtml(o.order_id) + '">Simulate Missed-Deadline Slash</button>';
      } else if (o.fulfillment_status === 'shipped') {
        actions = '<span class="pill green">CIP-68 Rep +1 Signed</span>';
      } else if (o.fulfillment_status === 'slashed_missed_deadline') {
        actions = '<span class="pill danger">Bond Slashed to Treasury</span>';
      }

      tr.innerHTML =
        '<td class="mono">' + escapeHtml(o.order_id) + '<div style="font-size:0.72rem;color:var(--muted)">' + escapeHtml(o.buyer_name) + ' ' + escapeHtml(o.shipping_zip) + '</div></td>' +
        '<td><strong>' + escapeHtml(o.model_name) + '</strong><div style="font-size:0.76rem;color:var(--muted)">' + o.material + ' ×' + o.quantity + ' &middot; <strong>$' + o.total_usd.toFixed(2) + '</strong></div></td>' +
        '<td class="mono">' + escapeHtml(o.machine_id) + '</td>' +
        '<td>' + payPill + '</td>' +
        '<td><strong>' + escapeHtml(o.fulfillment_status) + '</strong>' +
          (o.tracking_number ? '<div class="mono" style="font-size:0.75rem;color:#4ade80">' + escapeHtml(o.carrier) + ': ' + escapeHtml(o.tracking_number) + '</div>' : '') +
          (o.print_job_id ? '<div class="mono" style="font-size:0.72rem;color:var(--muted)">Job: ' + escapeHtml(o.print_job_id) + '</div>' : '') +
        '</td>' +
        '<td>' + actions + '</td>';
      body.appendChild(tr);
    });

    body.querySelectorAll('[data-ship]').forEach(function (btn) {
      btn.addEventListener('click', async function () {
        var oid = btn.dataset.ship;
        var inp = body.querySelector('[data-track="' + oid + '"]');
        var tracking = (inp && inp.value.trim()) || ('940011189922' + Math.floor(100000 + Math.random() * 900000));
        try {
          await api('/api/orders/' + encodeURIComponent(oid) + '/ship', {
            method: 'POST',
            headers: { 'Content-Type': 'application/json' },
            body: JSON.stringify({ carrier: 'USPS', tracking_number: tracking }),
          });
          showMsg('Shipment recorded & Ed25519 Plutus V3 attestation signed for ' + oid + '!', 'ok');
          loadOrdersAndAttestations();
          loadPrinters();
        } catch (e) { showMsg(e.message, 'err'); }
      });
    });

    body.querySelectorAll('[data-slash]').forEach(function (btn) {
      btn.addEventListener('click', async function () {
        var oid = btn.dataset.slash;
        try {
          var res = await api('/api/orders/' + encodeURIComponent(oid) + '/slash', { method: 'POST' });
          showMsg('Slashed ' + res.slashed_ada + ' ADA to Cardano Treasury for missed deadline on ' + oid + '.', 'err');
          loadOrdersAndAttestations();
          loadPrinters();
        } catch (e) { showMsg(e.message, 'err'); }
      });
    });
  }

  function renderAttestations() {
    var wrap = document.getElementById('attestationsList');
    if (!state.attestations.length) {
      wrap.innerHTML = '<div style="color:var(--muted);font-size:0.83rem">No Ed25519 Cardano attestations signed yet.</div>';
      return;
    }
    wrap.innerHTML = '';
    state.attestations.forEach(function (a) {
      var div = document.createElement('div');
      div.style.marginBottom = '12px';
      div.innerHTML =
        '<div style="display:flex;justify-content:space-between;align-items:center;margin-bottom:4px">' +
          '<strong>' + escapeHtml(a.kind) + ' &middot; ' + escapeHtml(a.machine_id) + ' (nonce #' + a.nonce + ')</strong>' +
          '<span class="pill ' + (a.kind === 'Slash' ? 'danger' : 'green') + '">' + escapeHtml(a.order_id) + '</span>' +
        '</div>' +
        '<pre class="code">' + escapeHtml(JSON.stringify(a.payload, null, 2)) + '</pre>';
      wrap.appendChild(div);
    });
  }

  // Operator registration form
  document.getElementById('printerForm').addEventListener('submit', async function (e) {
    e.preventDefault();
    var fd = new FormData(e.target);
    var body = {};
    fd.forEach(function (v, k) { body[k] = v; });
    body.bond_ada = parseFloat(body.bond_ada);
    try {
      var res = await api('/api/printers', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify(body),
      });
      showMsg('Registered ADA-bonded printer ' + res.printer.machine_id + ' (' + res.printer.bond_ada + ' ADA).', 'ok');
      e.target.reset();
      loadPrinters();
    } catch (err) {
      showMsg(err.message, 'err');
    }
  });

  function escapeHtml(s) {
    return String(s || '')
      .replace(/&/g, '&amp;')
      .replace(/</g, '&lt;')
      .replace(/>/g, '&gt;')
      .replace(/"/g, '&quot;');
  }

  loadModels();
  loadPrinters();
}());

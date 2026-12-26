/**
 * Adosia Space Fab - In-Browser Cardano CIP-30 Plutus V3 Transaction Builder
 *
 * Uses Lucid-Evolution + decentralized Koios (zero Blockfrost/Maestro dependency)
 * to build, sign (Lace / Eternl / Nami / Vespr / Typhon), and submit real
 * Cardano Plutus V3 transactions directly from the operator's browser wallet:
 *   1. lockBondOnChain         - RegisterPrinter (CIP-68 mint) or TopUp ADA bond
 *   2. requestCooldownOnChain  - Enter 7-day Cooldown on-chain
 *   3. withdrawBondOnChain     - Reclaim 100% of bonded ADA after Cooldown
 *   4. depositBountyPoolOnChain - Deposit ADA into the Test-Print Bounty Pool
 */

const CIP68_REF_PREFIX = '000643b0';
const CIP68_USR_PREFIX = '000de140';
const MIN_REF_UTXO_LOVELACE = 2_000_000n;

const LUCID_BUNDLE_URL = '/vendor/lucid-bundle.mjs?v=20261219g';

let _lucidBundlePromise = null;
let _blueprintCache = null;

function loadCryptoLibs() {
  if (!_lucidBundlePromise) {
    _lucidBundlePromise = import(LUCID_BUNDLE_URL)
      .then((mod) => ({ lucidMod: mod, blake2b: mod.blake2b }))
      .catch((err) => {
        _lucidBundlePromise = null;
        throw err;
      });
  }
  return _lucidBundlePromise;
}

export function preloadCryptoLibs() {
  loadCryptoLibs().catch(() => {});
}

export async function fetchCardanoBlueprint(force = false) {
  if (_blueprintCache && !force) return _blueprintCache;
  const resp = await fetch('/api/cardano/blueprint');
  const data = await resp.json();
  if (!resp.ok || !data.ready) {
    throw new Error(data.error || 'Cardano Plutus V3 blueprint is not available on this server.');
  }
  _blueprintCache = data;
  return data;
}

function bytesToHex(bytes) {
  return Array.from(bytes, (b) => b.toString(16).padStart(2, '0')).join('');
}

function hexToBytes(hex) {
  const clean = String(hex || '').replace(/^0x/, '');
  const out = new Uint8Array(clean.length / 2);
  for (let i = 0; i < out.length; i++) {
    out[i] = parseInt(clean.slice(i * 2, i * 2 + 2), 16);
  }
  return out;
}

function deriveAssetSuffix(txHash, outputIndex, blake2b) {
  const hashBytes = hexToBytes(txHash);
  const idxBytes = new Uint8Array(4);
  const view = new DataView(idxBytes.buffer);
  view.setUint32(0, Number(outputIndex), false);
  const combined = new Uint8Array(hashBytes.length + 4);
  combined.set(hashBytes, 0);
  combined.set(idxBytes, hashBytes.length);
  // Must match Aiken's `bytearray.take(blake2b_256(raw), 28)`:
  // BLAKE2b-256 (dkLen=32) truncated to 28 bytes (NOT BLAKE2b-224!).
  return bytesToHex(blake2b(combined, { dkLen: 32 }).slice(0, 28));
}

function detectAvailableWalletKey(preferredKey) {
  const cardano = window.cardano || {};
  if (preferredKey && cardano[preferredKey] && typeof cardano[preferredKey].enable === 'function') {
    return preferredKey;
  }
  const order = ['lace', 'eternl', 'nami', 'vespr', 'typhon', 'flint', 'yoroi', 'gerowallet'];
  for (const k of order) {
    if (cardano[k] && typeof cardano[k].enable === 'function') return k;
  }
  throw new Error(
    'No Cardano CIP-30 wallet extension detected. Install Lace, Eternl, Vespr, or Nami and switch it to the matching network.'
  );
}

async function initConnectedLucid(preferredWalletKey, onProgress) {
  const report = typeof onProgress === 'function' ? onProgress : () => {};
  report('Loading Cardano TX engine...');
  const [bp, libs] = await Promise.all([fetchCardanoBlueprint(), loadCryptoLibs()]);
  const { lucidMod, blake2b } = libs;
  const {
    Lucid,
    Koios,
    Constr,
    Data,
    credentialToAddress,
    fromText,
    getAddressDetails,
    validatorToScriptHash,
  } = lucidMod;

  const walletKey = detectAvailableWalletKey(preferredWalletKey);
  report('Connecting ' + walletKey.toUpperCase() + '...');
  const walletApi = await window.cardano[walletKey].enable();
  report('Syncing Cardano ' + bp.network + ' params...');
  const provider = new Koios(bp.koios_url);
  const lucid = await Lucid(provider, bp.network);
  lucid.selectWallet.fromAPI(walletApi);

  const walletAddr = await lucid.wallet().address();
  const details = getAddressDetails(walletAddr);
  if (!details.paymentCredential) {
    throw new Error('Connected Cardano wallet did not return a payment credential.');
  }
  const validator = { type: 'PlutusV3', script: bp.bond_validator_cbor };
  const policyId = bp.policy_id || validatorToScriptHash(validator);
  // Split payment & staking credentials:
  // Payment = Plutus V3 validator script (100% non-custodial principal)
  // Staking = Adosia protocol staking key hash (delegated to Adosia stake pool & Conway dReps)
  const protocolStakeHash = String(bp.protocol_stake_key_hash || '').trim();
  const protocolStakeCred = protocolStakeHash
    ? { type: 'Key', hash: protocolStakeHash }
    : undefined;
  const operatorBondAddr = credentialToAddress(
    bp.network,
    { type: 'Script', hash: policyId },
    protocolStakeCred
  );

  return {
    bp,
    lucid,
    blake2b,
    Constr,
    Data,
    fromText,
    validator,
    policyId,
    walletKey,
    walletAddr,
    details,
    operatorBondAddr,
  };
}

async function findAllOwnBondUtxos(lucid, Data, operatorBondAddr, operatorPkh, policyId) {
  const scriptUtxos = await lucid.utxosAt(operatorBondAddr);
  const targetPkh = String(operatorPkh || '').toLowerCase();
  const refPrefix = String(policyId || '').toLowerCase() + CIP68_REF_PREFIX;
  const matches = [];
  for (const u of scriptUtxos) {
    if (!u || !u.datum || !u.assets) continue;
    // Security Audit LOW-2: Require an authentic CIP-68 (100) Reference NFT
    // minted under `policyId` so junk UTxOs sent to the script address with a
    // forged datum cannot DoS an operator's top-up / cooldown / withdraw flow.
    const refUnits = Object.entries(u.assets).filter(([unit, qty]) => {
      const lu = String(unit || '').toLowerCase();
      return lu.startsWith(refPrefix) && BigInt(qty) === 1n;
    });
    if (refUnits.length !== 1) continue;
    try {
      const d = Data.from(u.datum);
      if (d && Array.isArray(d.fields) && String(d.fields[0] || '').toLowerCase() === targetPkh) {
        const bondLov = BigInt(d.fields[3] || 0n);
        const st = d.fields[8];
        const statusIdx = st && typeof st.index === 'number' ? st.index : 0;
        const unlockTimeMs = (statusIdx === 1 && Array.isArray(st.fields) && st.fields.length > 0)
          ? Number(st.fields[0])
          : 0;
        matches.push({
          utxo: u,
          datum: d,
          fields: [...d.fields],
          bondLov,
          statusIdx,
          unlockTimeMs,
          refUnit: refUnits[0][0],
        });
      }
    } catch (_) {
      // Ignore unrelated datums at the shared script address
    }
  }
  matches.sort((a, b) => (b.bondLov > a.bondLov ? 1 : (b.bondLov < a.bondLov ? -1 : 0)));
  return matches;
}

function encodePrinterDatum(Data, Constr, fromText, d) {
  return Data.to(
    new Constr(0, [
      d.operatorPkh,
      fromText(d.machineId),
      fromText(d.regionCode),
      d.bondLovelace,
      d.jobsCompleted,
      d.jobsMissed,
      d.attestationNonce,
      d.lastAttestationHash,
      d.status,
    ])
  );
}

async function lockBondOnChain({ walletKey, accountId, regionCode, bondAda, activeBondPkh, activeBondAddress, expectTopUp, onProgress }) {
  const report = typeof onProgress === 'function' ? onProgress : () => {};
  const ctx = await initConnectedLucid(walletKey, report);
  const {
    bp,
    lucid,
    blake2b,
    Constr,
    Data,
    fromText,
    validator,
    policyId,
    walletAddr,
    details,
    operatorBondAddr,
  } = ctx;

  const rawAda = Math.round(Number(bondAda || 0));
  const pkh = details.paymentCredential.hash;

  // Enforce one active deposit wallet per shop before building/signing any tx
  if (activeBondPkh && String(activeBondPkh).toLowerCase() !== String(pkh).toLowerCase()) {
    const tail = activeBondAddress ? ('...' + String(activeBondAddress).slice(-10)) : (String(activeBondPkh).slice(0, 12) + '...');
    throw new Error('Only one active deposit wallet is allowed per shop. Switch ' + ctx.walletKey.toUpperCase() + ' to wallet ' + tail + ' to top up, or close & withdraw it first to switch wallets.');
  }

  // Check if THIS operator already has one or more live bond UTxOs at the protocol-staked script address
  const allOwn = await findAllOwnBondUtxos(lucid, Data, operatorBondAddr, pkh, policyId);
  const existingEntry = allOwn.find((e) => e.bondLov > 0n && e.statusIdx === 0)
    || allOwn.find((e) => e.bondLov > 0n)
    || allOwn[0]
    || null;

  if (!existingEntry && expectTopUp) {
    throw new Error('Your previous bond transaction is still confirming on Cardano (~20s). Wait a few seconds and click Top Up again so your ADA adds cleanly to the same bond UTxO.');
  }

  if (existingEntry && existingEntry.utxo && existingEntry.utxo.datum) {
    // TopUp existing account bond on-chain (any positive amount >= 10 ADA)
    if (!rawAda || rawAda < 10) {
      throw new Error('Enter at least 10 ADA to top up your existing bond.');
    }
    const existing = existingEntry.utxo;
    const fields = existingEntry.fields;
    const addedLovelace = BigInt(rawAda) * 1_000_000n;
    const nextBondLov = BigInt(fields[3]) + addedLovelace;
    const otherTotalLov = allOwn
      .filter((e) => e !== existingEntry && e.bondLov > 0n)
      .reduce((acc, e) => acc + e.bondLov, 0n);
    const totalAllBondLov = nextBondLov + otherTotalLov;
    const nextStatus = nextBondLov >= BigInt(bp.min_bond_lovelace || 200_000_000)
      ? new Constr(0, [])
      : fields[8];
    const nextDatum = Data.to(
      new Constr(0, [
        fields[0],
        fields[1],
        fields[2],
        nextBondLov,
        fields[4],
        fields[5],
        fields[6],
        fields[7],
        nextStatus,
      ])
    );
    const redeemer = Data.to(new Constr(0, [addedLovelace]));
    const nextAssets = { ...existing.assets, lovelace: (existing.assets.lovelace || 0n) + addedLovelace };

    report('Building Plutus V3 TopUp tx...');
    const tx = await lucid
      .newTx()
      .collectFrom([existing], redeemer)
      .attach.SpendingValidator(validator)
      .pay.ToContract(operatorBondAddr, { kind: 'inline', value: nextDatum }, nextAssets)
      .addSignerKey(pkh)
      .complete();

    report('Confirm signature in ' + ctx.walletKey.toUpperCase() + '...');
    const signed = await tx.sign.withWallet().complete();
    report('Submitting to Cardano ' + bp.network + '...');
    const txHash = await signed.submit();
    return {
      action: 'TopUp',
      txHash,
      walletAddress: walletAddr,
      operatorPkh: pkh,
      operatorBondAddr,
      refUnit: existingEntry.refUnit,
      bondAda: Number(totalAllBondLov / 1_000_000n),
      network: bp.network,
      explorerUrl: bp.explorer_tx_prefix + txHash,
    };
  }

  // First-time Account Bond: Mint CIP-68 (100)+(222) pair + lock ADA bond
  if (!rawAda || rawAda < 200) {
    throw new Error('Minimum initial account bond is 200 ADA.');
  }
  const adaVal = rawAda;
  const bondLovelace = BigInt(adaVal) * 1_000_000n;
  const walletUtxos = await lucid.wallet().getUtxos();
  if (!walletUtxos.length) {
    throw new Error('Your connected Cardano wallet has 0 UTxOs on ' + bp.network + '.');
  }
  const seed = walletUtxos[0];
  const suffix = deriveAssetSuffix(seed.txHash, seed.outputIndex, blake2b);
  const refUnit = policyId + CIP68_REF_PREFIX + suffix;
  const usrUnit = policyId + CIP68_USR_PREFIX + suffix;

  const mintRedeemer = Data.to(
    new Constr(0, [new Constr(0, [seed.txHash, BigInt(seed.outputIndex)])])
  );
  const datum = encodePrinterDatum(Data, Constr, fromText, {
    operatorPkh: pkh,
    machineId: String(accountId || 'ADOSIA-SHOP-01').slice(0, 32),
    regionCode: String(regionCode || 'US-EAST').slice(0, 64),
    bondLovelace,
    jobsCompleted: 0n,
    jobsMissed: 0n,
    attestationNonce: 0n,
    lastAttestationHash: '',
    status: new Constr(0, []), // Active
  });

  report('Building Plutus V3 Bond + CIP-68 tx...');
  const tx = await lucid
    .newTx()
    .collectFrom([seed])
    .mintAssets({ [refUnit]: 1n, [usrUnit]: 1n }, mintRedeemer)
    .attach.MintingPolicy(validator)
    .pay.ToContract(
      operatorBondAddr,
      { kind: 'inline', value: datum },
      { lovelace: bondLovelace + MIN_REF_UTXO_LOVELACE, [refUnit]: 1n }
    )
    .pay.ToAddress(walletAddr, { lovelace: 2_000_000n, [usrUnit]: 1n })
    .addSignerKey(pkh)
    .complete();

  report('Confirm signature in ' + ctx.walletKey.toUpperCase() + '...');
  const signed = await tx.sign.withWallet().complete();
  report('Submitting to Cardano ' + bp.network + '...');
  const txHash = await signed.submit();
  return {
    action: 'RegisterPrinter',
    txHash,
    walletAddress: walletAddr,
    operatorPkh: pkh,
    operatorBondAddr,
    refUnit,
    usrUnit,
    bondAda: adaVal,
    network: bp.network,
    explorerUrl: bp.explorer_tx_prefix + txHash,
  };
}

async function getConnectedWalletInfo(preferredWalletKey) {
  const ctx = await initConnectedLucid(preferredWalletKey);
  return {
    walletKey: ctx.walletKey,
    walletAddress: ctx.walletAddr,
    operatorPkh: ctx.details.paymentCredential.hash,
    network: ctx.bp.network,
  };
}

async function requestCooldownOnChain({ walletKey, expectedPkh, expectedAddress, onProgress }) {
  const report = typeof onProgress === 'function' ? onProgress : () => {};
  const ctx = await initConnectedLucid(walletKey, report);
  const { bp, lucid, Constr, Data, validator, policyId, details, operatorBondAddr } = ctx;
  const pkh = details.paymentCredential.hash;
  if (expectedPkh && String(expectedPkh).toLowerCase() !== String(pkh).toLowerCase()) {
    const tail = expectedAddress ? ('...' + String(expectedAddress).slice(-10)) : (String(expectedPkh).slice(0, 12) + '...');
    throw new Error('Wrong wallet active in ' + ctx.walletKey.toUpperCase() + '. Switch to wallet ' + tail + ' to start cooldown for this bond.');
  }

  report('Locating your on-chain bond UTxO(s)...');
  const allOwn = await findAllOwnBondUtxos(lucid, Data, operatorBondAddr, pkh, policyId);
  const targets = allOwn.filter((e) => e.bondLov > 0n && e.statusIdx !== 1);
  if (!targets.length) {
    const alreadyCooling = allOwn.filter((e) => e.bondLov > 0n && e.statusIdx === 1);
    if (alreadyCooling.length > 0) {
      const latestUnlock = Math.max(...alreadyCooling.map((e) => e.unlockTimeMs || 0));
      const totalCoolingAda = Number(alreadyCooling.reduce((a, e) => a + e.bondLov, 0n) / 1_000_000n);
      return {
        action: 'RequestCooldown',
        txHash: alreadyCooling[0].utxo.txHash,
        unlockTimeMs: latestUnlock,
        totalBondAda: totalCoolingAda,
        network: bp.network,
        explorerUrl: bp.explorer_tx_prefix + alreadyCooling[0].utxo.txHash,
      };
    }
    throw new Error('No live active bond UTxO found for your wallet at ' + operatorBondAddr + ' on ' + bp.network + '.');
  }

  const cooldownMs = Number(bp.cooldown_ms || 604_800_000);
  const validWindowMs = cooldownMs <= 30 * 60 * 1000 ? 2 * 60 * 1000 : 10 * 60 * 1000;
  let lastTxHash = '';
  let maxUnlockMs = 0;
  let totalBondLov = 0n;

  for (let i = 0; i < targets.length; i++) {
    const entry = targets[i];
    const label = targets.length > 1 ? (' (' + (i + 1) + ' of ' + targets.length + ')') : '';
    const fields = entry.fields;
    const validToMs = Date.now() + validWindowMs;
    const unlockTimeMs = validToMs + cooldownMs;

    const nextDatum = Data.to(
      new Constr(0, [
        fields[0],
        fields[1],
        fields[2],
        fields[3],
        fields[4],
        fields[5],
        fields[6],
        fields[7],
        new Constr(1, [BigInt(unlockTimeMs)]), // Cooldown { unlock_time }
      ])
    );
    const redeemer = Data.to(new Constr(5, [BigInt(unlockTimeMs)]));

    report('Building Plutus V3 Cooldown tx' + label + '...');
    const tx = await lucid
      .newTx()
      .collectFrom([entry.utxo], redeemer)
      .attach.SpendingValidator(validator)
      .pay.ToContract(operatorBondAddr, { kind: 'inline', value: nextDatum }, entry.utxo.assets)
      .validTo(validToMs)
      .addSignerKey(pkh)
      .complete();

    report('Confirm cooldown' + label + ' in ' + ctx.walletKey.toUpperCase() + '...');
    const signed = await tx.sign.withWallet().complete();
    report('Submitting cooldown' + label + ' to ' + bp.network + '...');
    lastTxHash = await signed.submit();
    if (unlockTimeMs > maxUnlockMs) maxUnlockMs = unlockTimeMs;
    totalBondLov += entry.bondLov;
  }

  return {
    action: 'RequestCooldown',
    txHash: lastTxHash,
    unlockTimeMs: maxUnlockMs,
    txCount: targets.length,
    totalBondAda: Number(totalBondLov / 1_000_000n),
    network: bp.network,
    explorerUrl: bp.explorer_tx_prefix + lastTxHash,
  };
}

async function withdrawBondOnChain({ walletKey, expectedPkh, expectedAddress, onProgress }) {
  const report = typeof onProgress === 'function' ? onProgress : () => {};
  const ctx = await initConnectedLucid(walletKey, report);
  const { bp, lucid, Constr, Data, validator, policyId, details, walletAddr, operatorBondAddr } = ctx;
  const pkh = details.paymentCredential.hash;
  if (expectedPkh && String(expectedPkh).toLowerCase() !== String(pkh).toLowerCase()) {
    const tail = expectedAddress ? ('...' + String(expectedAddress).slice(-10)) : (String(expectedPkh).slice(0, 12) + '...');
    throw new Error('Wrong wallet active in ' + ctx.walletKey.toUpperCase() + '. Switch to wallet ' + tail + ' to withdraw this bond.');
  }

  report('Locating your cooldown bond UTxO(s)...');
  const allOwn = await findAllOwnBondUtxos(lucid, Data, operatorBondAddr, pkh, policyId);
  const targets = allOwn.filter((e) => e.bondLov > 0n && e.statusIdx === 1);
  if (!targets.length) {
    throw new Error('No Cooldown bond UTxO found for your wallet at ' + operatorBondAddr + ' on ' + bp.network + '.');
  }

  for (const entry of targets) {
    if (entry.unlockTimeMs > 0 && Date.now() < entry.unlockTimeMs + 5000) {
      const secsLeft = Math.max(1, Math.ceil((entry.unlockTimeMs + 5000 - Date.now()) / 1000));
      const mins = Math.floor(secsLeft / 60);
      const secs = secsLeft % 60;
      throw new Error('On-chain cooldown has ' + (mins > 0 ? (mins + 'm ' + secs + 's') : (secs + 's')) + ' remaining before Cardano allows Withdraw.');
    }
  }

  let lastTxHash = '';
  let withdrawnLov = 0n;
  for (let i = 0; i < targets.length; i++) {
    const entry = targets[i];
    const label = targets.length > 1 ? (' (' + (i + 1) + ' of ' + targets.length + ')') : '';
    const fields = entry.fields;
    const validFromMs = entry.unlockTimeMs > 0
      ? Math.max(Date.now() - 15 * 1000, entry.unlockTimeMs + 1000)
      : (Date.now() - 15 * 1000);
    const nextDatum = Data.to(
      new Constr(0, [
        fields[0],
        fields[1],
        fields[2],
        0n,
        fields[4],
        fields[5],
        fields[6],
        fields[7],
        new Constr(2, []), // Inactive
      ])
    );
    const redeemer = Data.to(new Constr(6, [])); // Withdraw
    const refAssets = { ...entry.utxo.assets, lovelace: MIN_REF_UTXO_LOVELACE };

    report('Building Plutus V3 Withdraw tx' + label + '...');
    const tx = await lucid
      .newTx()
      .collectFrom([entry.utxo], redeemer)
      .attach.SpendingValidator(validator)
      .pay.ToContract(operatorBondAddr, { kind: 'inline', value: nextDatum }, refAssets)
      .validFrom(validFromMs)
      .addSignerKey(pkh)
      .complete();

    report('Confirm withdraw' + label + ' in ' + ctx.walletKey.toUpperCase() + '...');
    const signed = await tx.sign.withWallet().complete();
    report('Submitting withdraw' + label + ' to ' + bp.network + '...');
    lastTxHash = await signed.submit();
    withdrawnLov += entry.bondLov;
  }

  return {
    action: 'Withdraw',
    txHash: lastTxHash,
    txCount: targets.length,
    walletAddress: walletAddr,
    withdrawnAda: Number(withdrawnLov / 1_000_000n),
    network: bp.network,
    explorerUrl: bp.explorer_tx_prefix + lastTxHash,
  };
}

function asciiToHex(str) {
  const bytes = new TextEncoder().encode(String(str || ''));
  return Array.from(bytes, (b) => b.toString(16).padStart(2, '0')).join('');
}

async function depositBountyPoolOnChain({
  walletKey,
  amountAda,
  amount,
  ticker = 'ADA',
  policyId = '',
  assetNameHex = '',
  decimals = 6,
  rewardPerPrint = 5,
}) {
  const ctx = await initConnectedLucid(walletKey);
  const { bp, lucid, Constr, Data, walletAddr } = ctx;
  const cleanTicker = String(ticker || 'ADA').trim().toUpperCase() || 'ADA';
  const pid = String(policyId || '').trim().toLowerCase();
  const isNative = cleanTicker !== 'ADA' && pid.length === 56;
  const rawAmt = Number(amount != null ? amount : (amountAda || 0));
  if (!(rawAmt > 0)) {
    throw new Error('Deposit amount must be greater than 0.');
  }

  let assetsPayload;
  let anHex = String(assetNameHex || '').trim().toLowerCase();
  if (isNative) {
    if (anHex && !/^[0-9a-f]+$/i.test(anHex)) {
      anHex = asciiToHex(anHex);
    }
    const dec = Math.max(0, Math.min(12, Number(decimals || 0)));
    const scale = 10n ** BigInt(dec);
    const wholeAndFrac = rawAmt.toFixed(dec).split('.');
    const whole = BigInt(wholeAndFrac[0] || '0');
    const frac = wholeAndFrac[1] ? BigInt(wholeAndFrac[1].padEnd(dec, '0').slice(0, dec)) : 0n;
    const rawUnits = whole * scale + frac;
    if (rawUnits <= 0n) {
      throw new Error('Native token deposit raw units must be greater than 0.');
    }
    const unit = pid + anHex;
    // Include 2 ADA min-UTxO alongside the native token bounty deposit
    assetsPayload = { lovelace: 2_000_000n, [unit]: rawUnits };
  } else {
    const amtAda = Math.max(2, Number(rawAmt));
    const lovelace = BigInt(Math.round(amtAda * 1_000_000));
    assetsPayload = { lovelace };
  }

  // Keep existing 3-field PoolDatum on live ADA UTxO; attach multi-asset fields when native token
  const poolDatum = isNative
    ? Data.to(new Constr(0, [0n, 0n, 0n, pid, anHex]))
    : Data.to(new Constr(0, [0n, 0n, 0n]));

  let txBuilder = lucid
    .newTx()
    .pay.ToContract(
      bp.bounty_pool_address,
      { kind: 'inline', value: poolDatum },
      assetsPayload
    )
    .attachMetadata(674, {
      msg: [
        'Adosia Bounty Pool Deposit: ' + rawAmt + ' ' + cleanTicker + ' (' + rewardPerPrint + ' ' + cleanTicker + '/print)',
      ],
    });
  const tx = await txBuilder.complete();

  const signed = await tx.sign.withWallet().complete();
  const txHash = await signed.submit();
  return {
    action: 'FundPool',
    txHash,
    ticker: cleanTicker,
    amount: rawAmt,
    amountAda: isNative ? 0 : rawAmt,
    policyId: pid,
    assetNameHex: anHex,
    walletAddress: walletAddr,
    poolAddress: bp.bounty_pool_address,
    network: bp.network,
    explorerUrl: bp.explorer_tx_prefix + txHash,
  };
}

async function sendAdoTokensOnChain({ walletKey, depositAddress, adoUnit, adoRawUnits, licenseId, onProgress }) {
  const report = typeof onProgress === 'function' ? onProgress : () => {};
  if (!depositAddress) {
    throw new Error('ADO deposit wallet is not configured on this server yet.');
  }
  const ctx = await initConnectedLucid(walletKey, report);
  const { bp, lucid, walletAddr } = ctx;
  const units = BigInt(adoRawUnits || 0);
  if (units <= 0n) {
    throw new Error('ADO token amount must be greater than zero.');
  }
  const assets = adoUnit
    ? { lovelace: 2_000_000n, [adoUnit]: units }
    : { lovelace: units };

  report('Building Cardano ADO payment tx...');
  let txBuilder = lucid.newTx().pay.ToAddress(depositAddress, assets);
  if (licenseId) {
    txBuilder = txBuilder.attachMetadata(674, { msg: ['Adosia STL License ' + String(licenseId)] });
  }
  const tx = await txBuilder.complete();

  report('Confirm ADO payment in ' + ctx.walletKey.toUpperCase() + '...');
  const signed = await tx.sign.withWallet().complete();
  report('Submitting ADO payment to Cardano ' + bp.network + '...');
  const txHash = await signed.submit();
  return {
    action: 'PayADO',
    txHash,
    walletAddress: walletAddr,
    depositAddress,
    adoRawUnits: units.toString(),
    network: bp.network,
    explorerUrl: bp.explorer_tx_prefix + txHash,
  };
}

async function recordShipmentWithRoyaltyOnChain({
  walletKey,
  attestation,
  designerAddress,
  adosiaTaxAddress,
  onProgress,
}) {
  const report = typeof onProgress === 'function' ? onProgress : () => {};
  if (!attestation || !attestation.signature_hex) {
    throw new Error('Missing oracle shipment attestation voucher.');
  }
  const ctx = await initConnectedLucid(walletKey, report);
  const { bp, lucid, Constr, Data, validator, policyId, details, operatorBondAddr } = ctx;
  const pkh = details.paymentCredential.hash;

  report('Locating your active bond UTxO...');
  const allOwn = await findAllOwnBondUtxos(lucid, Data, operatorBondAddr, pkh, policyId);
  const entry = allOwn.find((e) => e.statusIdx === 0) || allOwn[0];
  if (!entry) {
    throw new Error('No active bond UTxO found for your wallet at ' + operatorBondAddr);
  }

  const fields = entry.fields;
  const count = BigInt(attestation.count || 1);
  const royaltyLov = BigInt(attestation.royalty_lovelace || 0);
  const oracleFeeLov = BigInt(attestation.oracle_fee_lovelace || 0);
  const treasuryLov = BigInt(attestation.treasury_lovelace || 0);
  const minTxFeeLov = BigInt(attestation.min_tx_fee_lovelace || 0);
  const expiresAt = BigInt(attestation.expires_at || (Date.now() + 600_000));
  const batchHash = String(attestation.batch_hash || '');
  const designerPkh = String(attestation.designer_pkh || '');
  const oracleFeePkh = String(attestation.oracle_fee_pkh || '');
  const sigHex = String(attestation.signature_hex || '');

  const nextDatum = Data.to(
    new Constr(0, [
      fields[0],
      fields[1],
      fields[2],
      fields[3],
      BigInt(fields[4]) + count,
      fields[5],
      BigInt(fields[6]) + 1n,
      batchHash,
      fields[8],
    ])
  );

  // RecordShipmentWithRoyalty v3 (constructor 2, 10 fields)
  const redeemer = Data.to(
    new Constr(2, [
      count,
      batchHash,
      designerPkh,
      royaltyLov,
      oracleFeePkh,
      oracleFeeLov,
      treasuryLov,
      minTxFeeLov,
      expiresAt,
      sigHex,
    ])
  );

  // Anti-double-satisfaction tag: OutputReference { transaction_id, output_index }
  const ownRefTag = Data.to(
    new Constr(0, [
      String(entry.utxo.txHash || ''),
      BigInt(entry.utxo.outputIndex || 0),
    ])
  );

  const nowMs = Date.now();
  const validToMs = Math.min(Number(expiresAt) - 5000, nowMs + 10 * 60 * 1000);

  report('Building Plutus V3 RecordShipmentWithRoyalty v3 tx...');
  let txBuilder = lucid
    .newTx()
    .collectFrom([entry.utxo], redeemer)
    .attach.SpendingValidator(validator)
    .pay.ToContract(operatorBondAddr, { kind: 'inline', value: nextDatum }, entry.utxo.assets)
    .validTo(validToMs);

  const sameRecipient = designerPkh && oracleFeePkh && designerPkh.toLowerCase() === oracleFeePkh.toLowerCase();
  if (sameRecipient) {
    const combined = royaltyLov + oracleFeeLov;
    const destAddr = designerAddress || adosiaTaxAddress;
    if (combined > 0n && destAddr) {
      txBuilder = txBuilder.pay.ToAddressWithData(
        destAddr,
        { kind: 'inline', value: ownRefTag },
        { lovelace: combined }
      );
    }
  } else {
    if (royaltyLov > 0n && designerAddress) {
      txBuilder = txBuilder.pay.ToAddressWithData(
        designerAddress,
        { kind: 'inline', value: ownRefTag },
        { lovelace: royaltyLov }
      );
    }
    if (oracleFeeLov > 0n && adosiaTaxAddress) {
      txBuilder = txBuilder.pay.ToAddressWithData(
        adosiaTaxAddress,
        { kind: 'inline', value: ownRefTag },
        { lovelace: oracleFeeLov }
      );
    }
  }

  // Native Conway L1 Treasury donation (1 lovelace minimum, zero minUTxO)
  if (treasuryLov > 0n && typeof txBuilder.donateToTreasury === 'function') {
    txBuilder = txBuilder.donateToTreasury(treasuryLov);
  }

  if (attestation.tx_metadata_6810 && Object.keys(attestation.tx_metadata_6810).length) {
    txBuilder = txBuilder.attachMetadata(6810, attestation.tx_metadata_6810);
  }

  // Governance toggle: optional L1 tx fee floor (routes 80% directly to SPOs & ADA stakers)
  const completeOpts = minTxFeeLov > 0n ? { setFee: minTxFeeLov } : undefined;
  const tx = completeOpts ? await txBuilder.complete(completeOpts) : await txBuilder.complete();

  report('Confirm shipment settlement in ' + ctx.walletKey.toUpperCase() + '...');
  const signed = await tx.sign.withWallet().complete();
  report('Submitting shipment attestation to Cardano ' + bp.network + '...');
  const txHash = await signed.submit();

  return {
    action: 'RecordShipmentWithRoyalty',
    txHash,
    royaltyAda: Number(royaltyLov) / 1_000_000,
    adosiaFeeAda: Number(oracleFeeLov) / 1_000_000,
    treasuryAda: Number(treasuryLov) / 1_000_000,
    minTxFeeAda: Number(minTxFeeLov) / 1_000_000,
    network: bp.network,
    explorerUrl: bp.explorer_tx_prefix + txHash,
  };
}

window.AdosiaCardanoTx = {
  fetchCardanoBlueprint,
  preloadCryptoLibs,
  getConnectedWalletInfo,
  lockBondOnChain,
  requestCooldownOnChain,
  withdrawBondOnChain,
  depositBountyPoolOnChain,
  sendAdoTokensOnChain,
  recordShipmentWithRoyaltyOnChain,
};

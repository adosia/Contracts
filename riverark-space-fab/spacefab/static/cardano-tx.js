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

async function findOwnBondUtxo(lucid, Data, operatorBondAddr, operatorPkh, policyId) {
  const scriptUtxos = await lucid.utxosAt(operatorBondAddr);
  const targetPkh = String(operatorPkh || '').toLowerCase();
  const refPrefix = String(policyId || '').toLowerCase() + CIP68_REF_PREFIX;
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
        return u;
      }
    } catch (_) {
      // Ignore unrelated datums at the shared script address
    }
  }
  return null;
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

async function lockBondOnChain({ walletKey, accountId, regionCode, bondAda, activeBondPkh, activeBondAddress, onProgress }) {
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

  // Check if THIS operator already has a live bond UTxO at the shared protocol-staked script address
  const existing = await findOwnBondUtxo(lucid, Data, operatorBondAddr, pkh, policyId);

  if (existing && existing.datum) {
    // TopUp existing account bond on-chain (any positive amount >= 10 ADA)
    if (!rawAda || rawAda < 10) {
      throw new Error('Enter at least 10 ADA to top up your existing bond.');
    }
    const addedLovelace = BigInt(rawAda) * 1_000_000n;
    const d = Data.from(existing.datum);
    const fields = [...d.fields];
    const nextBondLov = BigInt(fields[3]) + addedLovelace;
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
      bondAda: Number(nextBondLov / 1_000_000n),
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

  report('Locating your on-chain bond UTxO...');
  const target = await findOwnBondUtxo(lucid, Data, operatorBondAddr, pkh, policyId);
  if (!target || !target.datum) {
    throw new Error('No live bond UTxO found for your wallet at ' + operatorBondAddr + ' on ' + bp.network + '.');
  }
  const d = Data.from(target.datum);
  const fields = [...d.fields];
  const cooldownMs = Number(bp.cooldown_ms || 604_800_000);
  // Use a tighter tx validity window on short Preprod cooldowns so unlock happens promptly
  const validWindowMs = cooldownMs <= 30 * 60 * 1000 ? 2 * 60 * 1000 : 10 * 60 * 1000;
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

  report('Building Plutus V3 Cooldown tx...');
  const tx = await lucid
    .newTx()
    .collectFrom([target], redeemer)
    .attach.SpendingValidator(validator)
    .pay.ToContract(operatorBondAddr, { kind: 'inline', value: nextDatum }, target.assets)
    .validTo(validToMs)
    .addSignerKey(pkh)
    .complete();

  report('Confirm cooldown in ' + ctx.walletKey.toUpperCase() + '...');
  const signed = await tx.sign.withWallet().complete();
  report('Submitting cooldown to ' + bp.network + '...');
  const txHash = await signed.submit();
  return {
    action: 'RequestCooldown',
    txHash,
    unlockTimeMs,
    totalBondAda: Number(BigInt(fields[3]) / 1_000_000n),
    network: bp.network,
    explorerUrl: bp.explorer_tx_prefix + txHash,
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

  report('Locating your on-chain bond UTxO...');
  const target = await findOwnBondUtxo(lucid, Data, operatorBondAddr, pkh, policyId);
  if (!target || !target.datum) {
    throw new Error('No live bond UTxO found for your wallet at ' + operatorBondAddr + ' on ' + bp.network + '.');
  }
  const d = Data.from(target.datum);
  const fields = [...d.fields];
  const statusConstr = fields[8];
  const unlockTimeMs = (statusConstr && statusConstr.index === 1 && Array.isArray(statusConstr.fields) && statusConstr.fields.length > 0)
    ? Number(statusConstr.fields[0])
    : 0;
  if (unlockTimeMs > 0 && Date.now() < unlockTimeMs + 5000) {
    const secsLeft = Math.max(1, Math.ceil((unlockTimeMs + 5000 - Date.now()) / 1000));
    const mins = Math.floor(secsLeft / 60);
    const secs = secsLeft % 60;
    throw new Error('On-chain cooldown has ' + (mins > 0 ? (mins + 'm ' + secs + 's') : (secs + 's')) + ' remaining before Cardano allows Withdraw.');
  }
  const validFromMs = unlockTimeMs > 0 ? Math.max(Date.now() - 15 * 1000, unlockTimeMs + 1000) : (Date.now() - 15 * 1000);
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
  const refAssets = { ...target.assets, lovelace: MIN_REF_UTXO_LOVELACE };

  report('Building Plutus V3 Withdraw tx...');
  const tx = await lucid
    .newTx()
    .collectFrom([target], redeemer)
    .attach.SpendingValidator(validator)
    .pay.ToContract(operatorBondAddr, { kind: 'inline', value: nextDatum }, refAssets)
    .validFrom(validFromMs)
    .addSignerKey(pkh)
    .complete();

  report('Confirm withdraw in ' + ctx.walletKey.toUpperCase() + '...');
  const signed = await tx.sign.withWallet().complete();
  report('Submitting withdraw to ' + bp.network + '...');
  const txHash = await signed.submit();
  return {
    action: 'Withdraw',
    txHash,
    walletAddress: walletAddr,
    withdrawnAda: Number(BigInt(fields[3]) / 1_000_000n),
    network: bp.network,
    explorerUrl: bp.explorer_tx_prefix + txHash,
  };
}

async function depositBountyPoolOnChain({ walletKey, amountAda }) {
  const ctx = await initConnectedLucid(walletKey);
  const { bp, lucid, Constr, Data, walletAddr } = ctx;
  const amt = Math.max(5, Math.round(Number(amountAda || 100)));
  const lovelace = BigInt(amt) * 1_000_000n;
  const poolDatum = Data.to(new Constr(0, [0n, 0n, 0n]));

  const tx = await lucid
    .newTx()
    .pay.ToContract(
      bp.bounty_pool_address,
      { kind: 'inline', value: poolDatum },
      { lovelace }
    )
    .complete();

  const signed = await tx.sign.withWallet().complete();
  const txHash = await signed.submit();
  return {
    action: 'FundPool',
    txHash,
    amountAda: amt,
    walletAddress: walletAddr,
    poolAddress: bp.bounty_pool_address,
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
};

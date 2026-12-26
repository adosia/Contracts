use aiken/crypto.{VerificationKey, VerificationKeyHash, blake2b_256}
use aiken/primitive/bytearray
use cardano/transaction.{OutputReference}

/// CIP-68 (100) Reference NFT prefix: crc8-verified label 100
pub const cip68_reference_prefix: ByteArray = #"000643b0"

/// CIP-68 (222) User NFT prefix: crc8-verified label 222
pub const cip68_user_prefix: ByteArray = #"000de140"

/// Minimum lovelace kept with the (100) Reference NFT UTxO even when Inactive (2 ADA)
pub const min_ref_utxo_lovelace: Int = 2_000_000

/// Immutable network-wide parameters compiled into the validator.
///
/// Slashed ADA is donated natively to the Cardano Protocol Treasury via Conway
/// Plutus V3 `tx.treasury_donation` (CIP-1694) - zero custody, zero private keys,
/// zero MTLs.
pub type BondParams {
  /// 32-byte Ed25519 public key of the shipping/deadline attestation oracle.
  oracle_vkey: VerificationKey,
  /// Minimum bonded lovelace required to register and remain Active.
  min_bond_lovelace: Int,
  /// Mandatory cooldown duration (milliseconds) before an operator can withdraw.
  cooldown_ms: Int,
  /// 28-byte Cardano staking verification key hash controlled by Adosia.
  /// Separates spending custody (non-custodial Plutus V3 script) from staking
  /// delegation (Adosia stake pool & Conway dReps). Empty (#"") uses enterprise script address.
  protocol_stake_key_hash: VerificationKeyHash,
}

/// Lifecycle state of a registered 3D printer operator.
pub type PrinterStatus {
  /// Eligible to receive riverArk USD print orders up to their bond cap.
  Active
  /// Operator requested exit; routing stops immediately until `unlock_time` passes.
  Cooldown { unlock_time: Int }
  /// Bond withdrawn or slashed below `min_bond_lovelace`; CIP-68 reputation remains intact.
  Inactive
}

/// Inline datum stored on the CIP-68 (100) Reference NFT UTxO.
///
/// Payment and staking credentials are split at the script address: spending
/// custody stays 100% non-custodial under the Plutus V3 validator (operator can
/// reclaim 100% of principal after cooldown), while the staking credential is
/// fixed to Adosia's `protocol_stake_key_hash` so bonded ADA delegates to
/// Adosia's stake pool and Conway dReps.
pub type PrinterDatum {
  /// Operator's payment verification key hash (immutable after mint).
  operator_pkh: VerificationKeyHash,
  /// Matches the operator's `machine_id` in riverArk (immutable after mint).
  machine_id: ByteArray,
  /// Shipping region / ZIP prefix used by the order router (e.g., "US-EAST").
  region_code: ByteArray,
  /// Active bonded lovelace (excluding the 2 ADA min-UTxO backing the Ref NFT).
  bond_lovelace: Int,
  /// Cumulative verified on-time shipments.
  jobs_completed: Int,
  /// Cumulative missed shipping deadlines (permanent on-chain record).
  jobs_missed: Int,
  /// Strictly increasing counter preventing replay of oracle attestations.
  attestation_nonce: Int,
  /// Latest 32-byte shipment batch hash or missed-order hash.
  last_attestation_hash: ByteArray,
  /// Current operational status.
  status: PrinterStatus,
}

/// Spend redeemers for the Printer Bond & Reputation validator.
pub type BondRedeemer {
  /// Operator adds ADA to increase their USD order cap (and reactivates if >= min_bond).
  TopUp { added_lovelace: Int }
  /// Records one or more carrier-verified shipments using a signed, expiring oracle attestation.
  RecordShipments {
    count: Int,
    batch_hash: ByteArray,
    expires_at: Int,
    signature: ByteArray,
  }
  /// Records carrier-verified shipment(s) AND atomically enforces direct P2P ADA
  /// royalty payout to the 3D design creator, protocol oracle fee (Adosia), optional
  /// native Conway Cardano L1 Treasury donation (`treasury_lovelace >= 0`, 1 lovelace min,
  /// zero minUTxO), and optional L1 tx fee floor (`min_tx_fee_lovelace >= 0` to route extra
  /// protocol revenue directly to SPOs & ADA stakers whenever desired).
  RecordShipmentWithRoyalty {
    count: Int,
    batch_hash: ByteArray,
    designer_pkh: VerificationKeyHash,
    royalty_lovelace: Int,
    oracle_fee_pkh: VerificationKeyHash,
    oracle_fee_lovelace: Int,
    treasury_lovelace: Int,
    min_tx_fee_lovelace: Int,
    expires_at: Int,
    signature: ByteArray,
  }
  /// Slashes bond natively to the Cardano Protocol Treasury on a missed deadline.
  Slash {
    order_hash: ByteArray,
    slash_lovelace: Int,
    expires_at: Int,
    signature: ByteArray,
  }
  /// Self-healing rescue: splits a missed-deadline slash between a Backup Operator B
  /// (paid directly in ADA to reprint & ship the buyer's kit) and the Cardano Protocol
  /// Treasury (via Conway `tx.treasury_donation`, strictly >= 40% even when clamped)
  /// so collusion is mathematically unprofitable.
  SlashToReprintBounty {
    order_hash: ByteArray,
    bounty_lovelace: Int,
    treasury_lovelace: Int,
    backup_operator_pkh: VerificationKeyHash,
    expires_at: Int,
    signature: ByteArray,
  }
  /// Operator requests exit, entering `Cooldown` so in-flight orders can clear.
  RequestCooldown { unlock_time: Int }
  /// Operator reclaims `bond_lovelace` after `Cooldown.unlock_time` while keeping CIP-68 rep.
  Withdraw
}

/// Mint redeemer for creating a unique CIP-68 printer identity pair.
pub type MintRedeemer {
  RegisterPrinter { seed_utxo: OutputReference }
}

/// Derives a unique 28-byte CIP-68 suffix from a consumed seed UTxO so the
/// resulting `(100) ++ suffix` and `(222) ++ suffix` names are exactly 32 bytes.
pub fn derive_asset_suffix(seed_utxo: OutputReference) -> ByteArray {
  let index_bytes = bytearray.from_int_big_endian(seed_utxo.output_index, 4)
  let raw = bytearray.concat(seed_utxo.transaction_id, index_bytes)
  bytearray.take(blake2b_256(raw), 28)
}

pub fn reference_token_name(suffix: ByteArray) -> ByteArray {
  bytearray.concat(cip68_reference_prefix, suffix)
}

pub fn user_token_name(suffix: ByteArray) -> ByteArray {
  bytearray.concat(cip68_user_prefix, suffix)
}

/// Deterministic Ed25519 payload verified for `RecordShipments` (v2: bound to policy_id, ref_name, expires_at).
///
/// Format: `"ADOSIA:SHIP:v2|" || policy_id || "|" || ref_name || "|" || machine_id || "|" || be64(nonce) || "|" || be64(count) || "|" || be64(expires_at) || "|" || batch_hash`
pub fn shipment_message(
  policy_id: ByteArray,
  ref_name: ByteArray,
  machine_id: ByteArray,
  nonce: Int,
  count: Int,
  expires_at: Int,
  batch_hash: ByteArray,
) -> ByteArray {
  let sep = #"7c"
  #"41444f5349413a534849503a76327c"
    |> bytearray.concat(policy_id)
    |> bytearray.concat(sep)
    |> bytearray.concat(ref_name)
    |> bytearray.concat(sep)
    |> bytearray.concat(machine_id)
    |> bytearray.concat(sep)
    |> bytearray.concat(bytearray.from_int_big_endian(nonce, 8))
    |> bytearray.concat(sep)
    |> bytearray.concat(bytearray.from_int_big_endian(count, 8))
    |> bytearray.concat(sep)
    |> bytearray.concat(bytearray.from_int_big_endian(expires_at, 8))
    |> bytearray.concat(sep)
    |> bytearray.concat(batch_hash)
}

/// Deterministic Ed25519 payload verified for `Slash` (v2: bound to policy_id, ref_name, expires_at).
///
/// Format: `"ADOSIA:SLASH:v2|" || policy_id || "|" || ref_name || "|" || machine_id || "|" || be64(nonce) || "|" || be64(slash_lovelace) || "|" || be64(expires_at) || "|" || order_hash`
pub fn slash_message(
  policy_id: ByteArray,
  ref_name: ByteArray,
  machine_id: ByteArray,
  nonce: Int,
  slash_lovelace: Int,
  expires_at: Int,
  order_hash: ByteArray,
) -> ByteArray {
  let sep = #"7c"
  #"41444f5349413a534c4153483a76327c"
    |> bytearray.concat(policy_id)
    |> bytearray.concat(sep)
    |> bytearray.concat(ref_name)
    |> bytearray.concat(sep)
    |> bytearray.concat(machine_id)
    |> bytearray.concat(sep)
    |> bytearray.concat(bytearray.from_int_big_endian(nonce, 8))
    |> bytearray.concat(sep)
    |> bytearray.concat(bytearray.from_int_big_endian(slash_lovelace, 8))
    |> bytearray.concat(sep)
    |> bytearray.concat(bytearray.from_int_big_endian(expires_at, 8))
    |> bytearray.concat(sep)
    |> bytearray.concat(order_hash)
}

/// Deterministic Ed25519 payload verified for `RecordShipmentWithRoyalty` (v3).
///
/// Format:
///   `"ADOSIA:SHIPROYALTY:v3|" || policy_id || "|" || ref_name || "|" || machine_id || "|" || be64(nonce) || "|" || be64(count) || "|" || designer_pkh || "|" || be64(royalty_lovelace) || "|" || oracle_fee_pkh || "|" || be64(oracle_fee_lovelace) || "|" || be64(treasury_lovelace) || "|" || be64(min_tx_fee_lovelace) || "|" || be64(expires_at) || "|" || batch_hash`
pub fn shipment_royalty_message(
  policy_id: ByteArray,
  ref_name: ByteArray,
  machine_id: ByteArray,
  nonce: Int,
  count: Int,
  designer_pkh: VerificationKeyHash,
  royalty_lovelace: Int,
  oracle_fee_pkh: VerificationKeyHash,
  oracle_fee_lovelace: Int,
  treasury_lovelace: Int,
  min_tx_fee_lovelace: Int,
  expires_at: Int,
  batch_hash: ByteArray,
) -> ByteArray {
  let sep = #"7c"
  #"41444f5349413a53484950524f59414c54593a76337c"
    |> bytearray.concat(policy_id)
    |> bytearray.concat(sep)
    |> bytearray.concat(ref_name)
    |> bytearray.concat(sep)
    |> bytearray.concat(machine_id)
    |> bytearray.concat(sep)
    |> bytearray.concat(bytearray.from_int_big_endian(nonce, 8))
    |> bytearray.concat(sep)
    |> bytearray.concat(bytearray.from_int_big_endian(count, 8))
    |> bytearray.concat(sep)
    |> bytearray.concat(designer_pkh)
    |> bytearray.concat(sep)
    |> bytearray.concat(bytearray.from_int_big_endian(royalty_lovelace, 8))
    |> bytearray.concat(sep)
    |> bytearray.concat(oracle_fee_pkh)
    |> bytearray.concat(sep)
    |> bytearray.concat(bytearray.from_int_big_endian(oracle_fee_lovelace, 8))
    |> bytearray.concat(sep)
    |> bytearray.concat(bytearray.from_int_big_endian(treasury_lovelace, 8))
    |> bytearray.concat(sep)
    |> bytearray.concat(bytearray.from_int_big_endian(min_tx_fee_lovelace, 8))
    |> bytearray.concat(sep)
    |> bytearray.concat(bytearray.from_int_big_endian(expires_at, 8))
    |> bytearray.concat(sep)
    |> bytearray.concat(batch_hash)
}

/// Deterministic Ed25519 payload verified for `SlashToReprintBounty` (v2).
///
/// Format:
///   `"ADOSIA:REPRINT:v2|" || policy_id || "|" || ref_name || "|" || machine_id || "|" || be64(nonce) || "|" || be64(bounty_lovelace) || "|" || be64(treasury_lovelace) || "|" || backup_operator_pkh || "|" || be64(expires_at) || "|" || order_hash`
pub fn reprint_bounty_message(
  policy_id: ByteArray,
  ref_name: ByteArray,
  machine_id: ByteArray,
  nonce: Int,
  bounty_lovelace: Int,
  treasury_lovelace: Int,
  backup_operator_pkh: VerificationKeyHash,
  expires_at: Int,
  order_hash: ByteArray,
) -> ByteArray {
  let sep = #"7c"
  #"41444f5349413a52455052494e543a76327c"
    |> bytearray.concat(policy_id)
    |> bytearray.concat(sep)
    |> bytearray.concat(ref_name)
    |> bytearray.concat(sep)
    |> bytearray.concat(machine_id)
    |> bytearray.concat(sep)
    |> bytearray.concat(bytearray.from_int_big_endian(nonce, 8))
    |> bytearray.concat(sep)
    |> bytearray.concat(bytearray.from_int_big_endian(bounty_lovelace, 8))
    |> bytearray.concat(sep)
    |> bytearray.concat(bytearray.from_int_big_endian(treasury_lovelace, 8))
    |> bytearray.concat(sep)
    |> bytearray.concat(backup_operator_pkh)
    |> bytearray.concat(sep)
    |> bytearray.concat(bytearray.from_int_big_endian(expires_at, 8))
    |> bytearray.concat(sep)
    |> bytearray.concat(order_hash)
}

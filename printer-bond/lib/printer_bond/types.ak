use aiken/crypto.{VerificationKey, VerificationKeyHash, blake2b_256}
use aiken/primitive/bytearray
use cardano/address.{Address}
use cardano/transaction.{OutputReference}

/// CIP-68 (100) Reference NFT prefix: crc8-verified label 100
pub const cip68_reference_prefix: ByteArray = #"000643b0"

/// CIP-68 (222) User NFT prefix: crc8-verified label 222
pub const cip68_user_prefix: ByteArray = #"000de140"

/// Minimum lovelace kept with the (100) Reference NFT UTxO even when Inactive (2 ADA)
pub const min_ref_utxo_lovelace: Int = 2_000_000

/// Immutable network-wide parameters compiled into the validator.
///
/// Notice that `treasury_address` is immutable and non-custodial (e.g., Cardano
/// Treasury or an unspendable burn script). Slashed ADA is never routed to an
/// intermediary or platform wallet, keeping the protocol strictly zero-MTL.
pub type BondParams {
  /// 32-byte Ed25519 public key of the shipping/deadline attestation oracle.
  oracle_vkey: VerificationKey,
  /// Immutable destination for slashed bond lovelace (Cardano Treasury / burn).
  treasury_address: Address,
  /// Minimum bonded lovelace required to register and remain Active.
  min_bond_lovelace: Int,
  /// Mandatory cooldown duration (milliseconds) before an operator can withdraw.
  cooldown_ms: Int,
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
/// Because the operator attaches their own staking credential to the script
/// address, bonded ADA continues earning native Cardano staking rewards while
/// backing instant riverArk USD orders.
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
  /// Records one or more carrier-verified shipments using a signed oracle attestation.
  RecordShipments { count: Int, batch_hash: ByteArray, signature: ByteArray }
  /// Slashes bond to `treasury_address` on a missed shipping deadline.
  Slash { order_hash: ByteArray, slash_lovelace: Int, signature: ByteArray }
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

/// Deterministic Ed25519 payload verified for `RecordShipments`.
///
/// Format: `"ADOSIA:SHIP:v1|" || machine_id || "|" || be64(nonce) || "|" || be64(count) || "|" || batch_hash`
pub fn shipment_message(
  machine_id: ByteArray,
  nonce: Int,
  count: Int,
  batch_hash: ByteArray,
) -> ByteArray {
  let sep = #"7c"
  #"41444f5349413a534849503a76317c"
    |> bytearray.concat(machine_id)
    |> bytearray.concat(sep)
    |> bytearray.concat(bytearray.from_int_big_endian(nonce, 8))
    |> bytearray.concat(sep)
    |> bytearray.concat(bytearray.from_int_big_endian(count, 8))
    |> bytearray.concat(sep)
    |> bytearray.concat(batch_hash)
}

/// Deterministic Ed25519 payload verified for `Slash`.
///
/// Format: `"ADOSIA:SLASH:v1|" || machine_id || "|" || be64(nonce) || "|" || be64(slash_lovelace) || "|" || order_hash`
pub fn slash_message(
  machine_id: ByteArray,
  nonce: Int,
  slash_lovelace: Int,
  order_hash: ByteArray,
) -> ByteArray {
  let sep = #"7c"
  #"41444f5349413a534c4153483a76317c"
    |> bytearray.concat(machine_id)
    |> bytearray.concat(sep)
    |> bytearray.concat(bytearray.from_int_big_endian(nonce, 8))
    |> bytearray.concat(sep)
    |> bytearray.concat(bytearray.from_int_big_endian(slash_lovelace, 8))
    |> bytearray.concat(sep)
    |> bytearray.concat(order_hash)
}

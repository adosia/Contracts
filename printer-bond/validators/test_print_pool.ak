use aiken/collection/list
use aiken/crypto.{VerificationKey, VerificationKeyHash, verify_ed25519_signature}
use aiken/interval.{Finite}
use aiken/primitive/bytearray
use cardano/address.{Address, Script, VerificationKey as VkCred}
use cardano/assets.{lovelace_of, quantity_of}
use cardano/transaction.{
  InlineDatum, Input, NoDatum, Output, OutputReference, Transaction, find_input,
}

/// Parameters compiled into the Adosia Test-Print Bounty Pool validator.
///
/// Admin-funded, multi-UTxO safe, works identically on Preprod and Mainnet:
/// 1. Only the authorized Adosia admin (`sponsor_pkh`) can top up (`FundPool`)
///    or withdraw (`WithdrawPool`) pool UTxOs.
/// 2. Admin may split the pool across multiple UTxOs for parallel claims in
///    separate transactions; each tx may spend at most ONE pool UTxO to prevent
///    double-satisfaction drains.
/// 3. Makers print catalog designs, upload photo evidence (`evidence_hash`),
///    and receive an expiring Ed25519-signed oracle voucher bound to the exact
///    script hash + pool UTxO (`own_ref`), and the payout output must carry
///    `InlineDatum(own_ref)` to prevent cross-validator double-satisfaction.
pub type PoolParams {
  /// 32-byte Ed25519 public key of the Adosia test-print verification oracle.
  oracle_vkey: VerificationKey,
  /// Payment key hash of the Adosia admin authorized to fund and withdraw the pool.
  sponsor_pkh: VerificationKeyHash,
}

pub type PoolDatum {
  /// Monotonically increasing claim counter on this pool UTxO.
  claim_nonce: Int,
  /// Total base units (lovelace for ADA, raw token units for native assets) paid out on this UTxO.
  total_claimed_lovelace: Int,
  /// Total number of verified test-print claims paid on this UTxO.
  claims_paid: Int,
  /// Policy ID of the rewarded asset (empty bytearray #"" for ADA lovelace, 28 bytes for native tokens like HOSKY/USDM/NIGHT/ADO).
  asset_policy_id: ByteArray,
  /// Asset name bytes of the rewarded asset (empty bytearray #"" for ADA lovelace).
  asset_name: ByteArray,
}

pub type PoolRedeemer {
  /// Admin tops up an existing pool UTxO with additional ADA or native asset units (requires sponsor_pkh signature).
  FundPool { added_lovelace: Int }
  /// Maker claims an expiring, domain-separated oracle-verified test-print bounty bound to `own_ref` and the pool's asset.
  ClaimTestPrintBounty {
    operator_pkh: VerificationKeyHash,
    reward_lovelace: Int,
    evidence_hash: ByteArray,
    expires_at: Int,
    signature: ByteArray,
  }
  /// Admin reclaims unspent pool funds (requires sponsor_pkh signature).
  WithdrawPool
}

fn int_to_u32_be(n: Int) -> ByteArray {
  bytearray.from_int_big_endian(n, 4)
}

fn int_to_u64_be(n: Int) -> ByteArray {
  bytearray.from_int_big_endian(n, 8)
}

fn tx_upper_bound_ms(tx: Transaction) -> Int {
  expect Finite(upper) = tx.validity_range.upper_bound.bound_type
  upper
}

/// Canonical domain-separated message signed by the oracle (matches Python `sign_test_print_claim`).
/// Bound directly to `script_hash`, `own_ref`, `expires_at`, and (for native assets) `policy_id|asset_name`
/// so cross-script, cross-UTxO, cross-asset, and expired replays are mathematically impossible.
pub fn test_print_claim_message(
  script_hash: ByteArray,
  own_ref: OutputReference,
  operator_pkh: VerificationKeyHash,
  reward_lovelace: Int,
  expires_at: Int,
  evidence_hash: ByteArray,
) -> ByteArray {
  #"544553545f5052494e545f434c41494d3a76327c"
    |> bytearray.concat(script_hash)
    |> bytearray.concat(#"7c")
    |> bytearray.concat(own_ref.transaction_id)
    |> bytearray.concat(#"7c")
    |> bytearray.concat(int_to_u32_be(own_ref.output_index))
    |> bytearray.concat(#"7c")
    |> bytearray.concat(operator_pkh)
    |> bytearray.concat(#"7c")
    |> bytearray.concat(int_to_u64_be(reward_lovelace))
    |> bytearray.concat(#"7c")
    |> bytearray.concat(int_to_u64_be(expires_at))
    |> bytearray.concat(#"7c")
    |> bytearray.concat(evidence_hash)
}

pub fn test_print_claim_message_asset(
  script_hash: ByteArray,
  own_ref: OutputReference,
  operator_pkh: VerificationKeyHash,
  asset_policy_id: ByteArray,
  asset_name: ByteArray,
  reward_amount: Int,
  expires_at: Int,
  evidence_hash: ByteArray,
) -> ByteArray {
  if bytearray.length(asset_policy_id) == 0 && bytearray.length(asset_name) == 0 {
    test_print_claim_message(
      script_hash,
      own_ref,
      operator_pkh,
      reward_amount,
      expires_at,
      evidence_hash,
    )
  } else {
    #"544553545f5052494e545f434c41494d3a76337c"
      |> bytearray.concat(script_hash)
      |> bytearray.concat(#"7c")
      |> bytearray.concat(own_ref.transaction_id)
      |> bytearray.concat(#"7c")
      |> bytearray.concat(int_to_u32_be(own_ref.output_index))
      |> bytearray.concat(#"7c")
      |> bytearray.concat(operator_pkh)
      |> bytearray.concat(#"7c")
      |> bytearray.concat(asset_policy_id)
      |> bytearray.concat(#"7c")
      |> bytearray.concat(asset_name)
      |> bytearray.concat(#"7c")
      |> bytearray.concat(int_to_u64_be(reward_amount))
      |> bytearray.concat(#"7c")
      |> bytearray.concat(int_to_u64_be(expires_at))
      |> bytearray.concat(#"7c")
      |> bytearray.concat(evidence_hash)
  }
}

/// Sum asset units (lovelace when policy_id/asset_name are empty, or native token units)
/// paid to `VerificationKey(pkh)` ONLY on outputs tagged with `InlineDatum(own_ref)`.
fn asset_paid_to_pkh_tagged(
  outputs: List<Output>,
  pkh: VerificationKeyHash,
  own_ref: OutputReference,
  policy_id: ByteArray,
  asset_name: ByteArray,
) -> Int {
  let expected_datum = InlineDatum(own_ref)
  list.foldl(
    outputs,
    0,
    fn(out, acc) {
      if out.address.payment_credential == VkCred(pkh) && out.datum == expected_datum {
        acc + quantity_of(out.value, policy_id, asset_name)
      } else {
        acc
      }
    },
  )
}

fn find_continuing_pool_output(
  outputs: List<Output>,
  own_address: Address,
) -> Output {
  expect [continuing] =
    list.filter(outputs, fn(out) { out.address == own_address })
  continuing
}

validator test_print_pool(params: PoolParams) {
  spend(
    datum_opt: Option<PoolDatum>,
    redeemer: PoolRedeemer,
    own_ref: OutputReference,
    tx: Transaction,
  ) {
    expect Some(datum) = datum_opt
    expect Some(own_input) = find_input(tx.inputs, own_ref)
    let own_address = own_input.output.address
    expect Script(own_script_hash) = own_address.payment_credential
    let in_lovelace = lovelace_of(own_input.output.value)
    let is_ada_pool =
      bytearray.length(datum.asset_policy_id) == 0 && bytearray.length(
        datum.asset_name,
      ) == 0
    let in_asset_qty =
      quantity_of(own_input.output.value, datum.asset_policy_id, datum.asset_name)

    when redeemer is {
      FundPool { added_lovelace } -> {
        let own_pool_inputs =
          list.filter(
            tx.inputs,
            fn(i) { i.output.address.payment_credential == Script(own_script_hash) },
          )
        expect [_single_pool_in] = own_pool_inputs
        let signed_by_sponsor =
          list.has(tx.extra_signatories, params.sponsor_pkh)
        let cont = find_continuing_pool_output(tx.outputs, own_address)
        expect InlineDatum(raw) = cont.datum
        expect out_datum: PoolDatum = raw
        let expected_non_ada =
          if is_ada_pool {
            assets.without_lovelace(own_input.output.value)
          } else {
            assets.without_lovelace(own_input.output.value)
              |> assets.add(datum.asset_policy_id, datum.asset_name, added_lovelace)
          }
        and {
          signed_by_sponsor?,
          (added_lovelace > 0)?,
          (cont.reference_script == None)?,
          (quantity_of(cont.value, datum.asset_policy_id, datum.asset_name) >= in_asset_qty + added_lovelace)?,
          (lovelace_of(cont.value) >= in_lovelace)?,
          (assets.without_lovelace(cont.value) == expected_non_ada)?,
          (out_datum == datum)?,
        }
      }

      ClaimTestPrintBounty {
        operator_pkh,
        reward_lovelace,
        evidence_hash,
        expires_at,
        signature,
      } -> {
        // Strict single-pool-input guard prevents multi-UTxO double-satisfaction drains.
        let own_pool_inputs =
          list.filter(
            tx.inputs,
            fn(i) { i.output.address.payment_credential == Script(own_script_hash) },
          )
        expect [_single_pool_in] = own_pool_inputs

        let upper = tx_upper_bound_ms(tx)
        let msg =
          test_print_claim_message_asset(
            own_script_hash,
            own_ref,
            operator_pkh,
            datum.asset_policy_id,
            datum.asset_name,
            reward_lovelace,
            expires_at,
            evidence_hash,
          )
        let sig_ok =
          verify_ed25519_signature(params.oracle_vkey, msg, signature)
        let paid_ok =
          asset_paid_to_pkh_tagged(
            tx.outputs,
            operator_pkh,
            own_ref,
            datum.asset_policy_id,
            datum.asset_name,
          ) >= reward_lovelace
        let remaining = in_asset_qty - reward_lovelace
        let in_non_ada = assets.without_lovelace(own_input.output.value)
        // H6: Native-asset pools ALWAYS keep a continuing UTxO (preserving all sponsor ADA
        // and every other token); ADA pools keep a continuing UTxO whenever >= 2 ADA remains
        // OR any piggybacked native assets exist on the UTxO.
        let needs_continuing =
          if is_ada_pool {
            remaining >= 2_000_000 || in_non_ada != assets.zero
          } else {
            True
          }
        let cont_ok =
          if needs_continuing {
            let cont = find_continuing_pool_output(tx.outputs, own_address)
            expect InlineDatum(raw) = cont.datum
            expect out_datum: PoolDatum = raw
            let expected_non_ada =
              if is_ada_pool {
                in_non_ada
              } else {
                in_non_ada
                  |> assets.add(
                      datum.asset_policy_id,
                      datum.asset_name,
                      -reward_lovelace,
                    )
              }
            let min_cont_lovelace =
              if is_ada_pool {
                remaining
              } else {
                in_lovelace
              }
            and {
              (cont.reference_script == None)?,
              (lovelace_of(cont.value) >= min_cont_lovelace)?,
              (assets.without_lovelace(cont.value) == expected_non_ada)?,
              (quantity_of(cont.value, datum.asset_policy_id, datum.asset_name) == remaining)?,
              (out_datum.claim_nonce == datum.claim_nonce + 1)?,
              (out_datum.total_claimed_lovelace == datum.total_claimed_lovelace + reward_lovelace)?,
              (out_datum.claims_paid == datum.claims_paid + 1)?,
              (out_datum.asset_policy_id == datum.asset_policy_id)?,
              (out_datum.asset_name == datum.asset_name)?,
            }
          } else if remaining > 0 {
            // H6: Return any sub-min-UTxO ADA remainder on final ADA pool claim to sponsor_pkh.
            asset_paid_to_pkh_tagged(
              tx.outputs,
              params.sponsor_pkh,
              own_ref,
              #"",
              #"",
            ) >= remaining
          } else {
            True
          }
        and {
          (reward_lovelace > 0)?,
          (in_asset_qty >= reward_lovelace)?,
          (upper <= expires_at)?,
          (bytearray.length(operator_pkh) == 28)?,
          (bytearray.length(evidence_hash) == 32)?,
          sig_ok?,
          paid_ok?,
          cont_ok?,
        }
      }

      WithdrawPool -> list.has(tx.extra_signatories, params.sponsor_pkh)
    }
  }

  else(_) {
    fail
  }
}

// -----------------------------------------------------------------------------
// Unit Tests (Cross-Language Ed25519 Parity + Security Audit PoC Regressions)
// -----------------------------------------------------------------------------

const pool_test_oracle_vkey: ByteArray =
  #"d04ab232742bb4ab3a1368bd4615e4e6d0224ab71a016baf8520a332c9778737"

const pool_test_sponsor_pkh: ByteArray =
  #"11111111111111111111111111111111111111111111111111111111"

const pool_test_operator_pkh: ByteArray =
  #"22222222222222222222222222222222222222222222222222222222"

const pool_test_script_hash: ByteArray =
  #"33333333333333333333333333333333333333333333333333333333"

const pool_test_evidence_hash: ByteArray =
  #"dddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddd"

const pool_test_expires_at: Int = 1_800_000_000_000

const pool_test_now: Int = 1_799_000_000_000

const pool_test_claim_sig: ByteArray =
  #"6361045e3d69485bdf24421f4490b3648d8e7d1b9c455a2df01127c0d55b8616cdd760b58edcc4ae57f85c7df271ea2e2c6c6c44378d44ec9ea20d84b173ea04"

fn pool_test_params() -> PoolParams {
  PoolParams {
    oracle_vkey: pool_test_oracle_vkey,
    sponsor_pkh: pool_test_sponsor_pkh,
  }
}

fn pool_test_addr() -> Address {
  Address {
    payment_credential: Script(pool_test_script_hash),
    stake_credential: None,
  }
}

fn pool_test_ref() -> OutputReference {
  OutputReference {
    transaction_id: #"8888888888888888888888888888888888888888888888888888888888888888",
    output_index: 0,
  }
}

fn pool_test_ref_other_utxo() -> OutputReference {
  OutputReference {
    transaction_id: #"8888888888888888888888888888888888888888888888888888888888888888",
    output_index: 1,
  }
}

fn pool_base_datum() -> PoolDatum {
  PoolDatum {
    claim_nonce: 0,
    total_claimed_lovelace: 0,
    claims_paid: 0,
    asset_policy_id: #"",
    asset_name: #"",
  }
}

fn pool_next_datum_ada() -> PoolDatum {
  PoolDatum {
    claim_nonce: 1,
    total_claimed_lovelace: 5_000_000,
    claims_paid: 1,
    asset_policy_id: #"",
    asset_name: #"",
  }
}

fn make_pool_input_ref(
  ref: OutputReference,
  datum: PoolDatum,
  lovelace: Int,
) -> Input {
  Input {
    output_reference: ref,
    output: Output {
      address: pool_test_addr(),
      value: assets.from_lovelace(lovelace),
      datum: InlineDatum(datum),
      reference_script: None,
    },
  }
}

fn make_pool_input(datum: PoolDatum, lovelace: Int) -> Input {
  make_pool_input_ref(pool_test_ref(), datum, lovelace)
}

fn make_pool_output(datum: PoolDatum, lovelace: Int) -> Output {
  Output {
    address: pool_test_addr(),
    value: assets.from_lovelace(lovelace),
    datum: InlineDatum(datum),
    reference_script: None,
  }
}

fn make_tagged_payout(pkh: ByteArray, lovelace: Int, ref: OutputReference) -> Output {
  Output {
    address: address.from_verification_key(pkh),
    value: assets.from_lovelace(lovelace),
    datum: InlineDatum(ref),
    reference_script: None,
  }
}

test fund_pool_requires_sponsor_and_preserves_datum() {
  let datum = pool_base_datum()
  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_pool_input(datum, 100_000_000)],
      outputs: [make_pool_output(datum, 150_000_000)],
      extra_signatories: [pool_test_sponsor_pkh],
    }
  test_print_pool.spend(
    pool_test_params(),
    Some(datum),
    FundPool { added_lovelace: 50_000_000 },
    pool_test_ref(),
    tx,
  )
}

test fund_pool_rejects_non_sponsor() fail {
  let datum = pool_base_datum()
  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_pool_input(datum, 100_000_000)],
      outputs: [make_pool_output(datum, 150_000_000)],
      extra_signatories: [pool_test_operator_pkh],
    }
  test_print_pool.spend(
    pool_test_params(),
    Some(datum),
    FundPool { added_lovelace: 50_000_000 },
    pool_test_ref(),
    tx,
  )
}

test fund_pool_rejects_datum_tampering() fail {
  let datum = pool_base_datum()
  let tampered =
    PoolDatum {
      claim_nonce: 1,
      total_claimed_lovelace: 0,
      claims_paid: 0,
      asset_policy_id: #"",
      asset_name: #"",
    }
  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_pool_input(datum, 100_000_000)],
      outputs: [make_pool_output(tampered, 150_000_000)],
      extra_signatories: [pool_test_sponsor_pkh],
    }
  test_print_pool.spend(
    pool_test_params(),
    Some(datum),
    FundPool { added_lovelace: 50_000_000 },
    pool_test_ref(),
    tx,
  )
}

test claim_bounty_pays_operator_and_increments_nonce() {
  let datum = pool_base_datum()
  let next_datum = pool_next_datum_ada()
  let op_out = make_tagged_payout(pool_test_operator_pkh, 5_000_000, pool_test_ref())
  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_pool_input(datum, 100_000_000)],
      outputs: [make_pool_output(next_datum, 95_000_000), op_out],
      validity_range: interval.between(pool_test_now - 60_000, pool_test_now),
    }
  test_print_pool.spend(
    pool_test_params(),
    Some(datum),
    ClaimTestPrintBounty {
      operator_pkh: pool_test_operator_pkh,
      reward_lovelace: 5_000_000,
      evidence_hash: pool_test_evidence_hash,
      expires_at: pool_test_expires_at,
      signature: pool_test_claim_sig,
    },
    pool_test_ref(),
    tx,
  )
}

test claim_bounty_rejects_double_satisfaction_two_pool_utxos() fail {
  // Security Audit HIGH-1 PoC: spending two 100 ADA pool UTxOs in one tx with
  // a single 95 ADA continuing output and 5 ADA payout must FAIL!
  let datum = pool_base_datum()
  let next_datum = pool_next_datum_ada()
  let op_out = make_tagged_payout(pool_test_operator_pkh, 5_000_000, pool_test_ref())
  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [
        make_pool_input_ref(pool_test_ref(), datum, 100_000_000),
        make_pool_input_ref(pool_test_ref_other_utxo(), datum, 100_000_000),
      ],
      outputs: [make_pool_output(next_datum, 95_000_000), op_out],
      validity_range: interval.between(pool_test_now - 60_000, pool_test_now),
    }
  test_print_pool.spend(
    pool_test_params(),
    Some(datum),
    ClaimTestPrintBounty {
      operator_pkh: pool_test_operator_pkh,
      reward_lovelace: 5_000_000,
      evidence_hash: pool_test_evidence_hash,
      expires_at: pool_test_expires_at,
      signature: pool_test_claim_sig,
    },
    pool_test_ref(),
    tx,
  )
}

test claim_bounty_rejects_untagged_payout_output() fail {
  // Security Audit MED-2 PoC: payout output without InlineDatum(own_ref) must FAIL!
  let datum = pool_base_datum()
  let next_datum = pool_next_datum_ada()
  let untagged_out =
    Output {
      address: address.from_verification_key(pool_test_operator_pkh),
      value: assets.from_lovelace(5_000_000),
      datum: NoDatum,
      reference_script: None,
    }
  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_pool_input(datum, 100_000_000)],
      outputs: [make_pool_output(next_datum, 95_000_000), untagged_out],
      validity_range: interval.between(pool_test_now - 60_000, pool_test_now),
    }
  test_print_pool.spend(
    pool_test_params(),
    Some(datum),
    ClaimTestPrintBounty {
      operator_pkh: pool_test_operator_pkh,
      reward_lovelace: 5_000_000,
      evidence_hash: pool_test_evidence_hash,
      expires_at: pool_test_expires_at,
      signature: pool_test_claim_sig,
    },
    pool_test_ref(),
    tx,
  )
}

test claim_bounty_rejects_expired_voucher() fail {
  let datum = pool_base_datum()
  let next_datum = pool_next_datum_ada()
  let op_out = make_tagged_payout(pool_test_operator_pkh, 5_000_000, pool_test_ref())
  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_pool_input(datum, 100_000_000)],
      outputs: [make_pool_output(next_datum, 95_000_000), op_out],
      validity_range: interval.between(pool_test_expires_at, pool_test_expires_at + 10_000),
    }
  test_print_pool.spend(
    pool_test_params(),
    Some(datum),
    ClaimTestPrintBounty {
      operator_pkh: pool_test_operator_pkh,
      reward_lovelace: 5_000_000,
      evidence_hash: pool_test_evidence_hash,
      expires_at: pool_test_expires_at,
      signature: pool_test_claim_sig,
    },
    pool_test_ref(),
    tx,
  )
}

test claim_bounty_rejects_replay_against_other_utxo() fail {
  let datum = pool_base_datum()
  let other_ref = pool_test_ref_other_utxo()
  let next_datum = pool_next_datum_ada()
  let op_out = make_tagged_payout(pool_test_operator_pkh, 5_000_000, other_ref)
  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_pool_input_ref(other_ref, datum, 100_000_000)],
      outputs: [make_pool_output(next_datum, 95_000_000), op_out],
      validity_range: interval.between(pool_test_now - 60_000, pool_test_now),
    }
  test_print_pool.spend(
    pool_test_params(),
    Some(datum),
    ClaimTestPrintBounty {
      operator_pkh: pool_test_operator_pkh,
      reward_lovelace: 5_000_000,
      evidence_hash: pool_test_evidence_hash,
      expires_at: pool_test_expires_at,
      signature: pool_test_claim_sig,
    },
    other_ref,
    tx,
  )
}

test claim_bounty_rejects_forged_signature() fail {
  let datum = pool_base_datum()
  let next_datum = pool_next_datum_ada()
  let op_out = make_tagged_payout(pool_test_operator_pkh, 5_000_000, pool_test_ref())
  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_pool_input(datum, 100_000_000)],
      outputs: [make_pool_output(next_datum, 95_000_000), op_out],
      validity_range: interval.between(pool_test_now - 60_000, pool_test_now),
    }
  test_print_pool.spend(
    pool_test_params(),
    Some(datum),
    ClaimTestPrintBounty {
      operator_pkh: pool_test_operator_pkh,
      reward_lovelace: 5_000_000,
      evidence_hash: pool_test_evidence_hash,
      expires_at: pool_test_expires_at,
      signature: #"00000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000",
    },
    pool_test_ref(),
    tx,
  )
}

test claim_bounty_rejects_underpaid_operator() fail {
  let datum = pool_base_datum()
  let next_datum = pool_next_datum_ada()
  let op_out = make_tagged_payout(pool_test_operator_pkh, 2_000_000, pool_test_ref())
  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_pool_input(datum, 100_000_000)],
      outputs: [make_pool_output(next_datum, 95_000_000), op_out],
      validity_range: interval.between(pool_test_now - 60_000, pool_test_now),
    }
  test_print_pool.spend(
    pool_test_params(),
    Some(datum),
    ClaimTestPrintBounty {
      operator_pkh: pool_test_operator_pkh,
      reward_lovelace: 5_000_000,
      evidence_hash: pool_test_evidence_hash,
      expires_at: pool_test_expires_at,
      signature: pool_test_claim_sig,
    },
    pool_test_ref(),
    tx,
  )
}

test withdraw_pool_requires_sponsor_signature() {
  let datum = pool_base_datum()
  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_pool_input(datum, 100_000_000)],
      extra_signatories: [pool_test_sponsor_pkh],
    }
  test_print_pool.spend(
    pool_test_params(),
    Some(datum),
    WithdrawPool,
    pool_test_ref(),
    tx,
  )
}

test withdraw_pool_rejects_non_sponsor() fail {
  let datum = pool_base_datum()
  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_pool_input(datum, 100_000_000)],
      extra_signatories: [pool_test_operator_pkh],
    }
  test_print_pool.spend(
    pool_test_params(),
    Some(datum),
    WithdrawPool,
    pool_test_ref(),
    tx,
  )
}

test fund_native_asset_pool_requires_sponsor_and_preserves_asset_datum() {
  let policy = #"c48cbb3d5e57ed56e276bc45f99ab39abe94e6cd7ac39fb402da47ad"
  let token = #"0014df105553444d"
  let datum =
    PoolDatum {
      claim_nonce: 0,
      total_claimed_lovelace: 0,
      claims_paid: 0,
      asset_policy_id: policy,
      asset_name: token,
    }
  let in_val =
    assets.from_lovelace(2_000_000) |> assets.add(policy, token, 50_000_000)
  let out_val =
    assets.from_lovelace(2_000_000) |> assets.add(policy, token, 100_000_000)
  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [
        Input {
          output_reference: pool_test_ref(),
          output: Output {
            address: pool_test_addr(),
            value: in_val,
            datum: InlineDatum(datum),
            reference_script: None,
          },
        },
      ],
      outputs: [
        Output {
          address: pool_test_addr(),
          value: out_val,
          datum: InlineDatum(datum),
          reference_script: None,
        },
      ],
      extra_signatories: [pool_test_sponsor_pkh],
    }
  test_print_pool.spend(
    pool_test_params(),
    Some(datum),
    FundPool { added_lovelace: 50_000_000 },
    pool_test_ref(),
    tx,
  )
}

test claim_bounty_rejects_piggybacked_token_theft_on_ada_pool() fail {
  // H6: An ADA pool UTxO carrying a piggybacked native token must preserve that token.
  let policy = #"c48cbb3d5e57ed56e276bc45f99ab39abe94e6cd7ac39fb402da47ad"
  let token = #"0014df105553444d"
  let datum = pool_base_datum()
  let next_datum = pool_next_datum_ada()
  let in_val =
    assets.from_lovelace(100_000_000) |> assets.add(policy, token, 10_000_000)
  let op_out = make_tagged_payout(pool_test_operator_pkh, 5_000_000, pool_test_ref())
  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [
        Input {
          output_reference: pool_test_ref(),
          output: Output {
            address: pool_test_addr(),
            value: in_val,
            datum: InlineDatum(datum),
            reference_script: None,
          },
        },
      ],
      outputs: [make_pool_output(next_datum, 95_000_000), op_out],
      validity_range: interval.between(pool_test_now - 60_000, pool_test_now),
    }
  test_print_pool.spend(
    pool_test_params(),
    Some(datum),
    ClaimTestPrintBounty {
      operator_pkh: pool_test_operator_pkh,
      reward_lovelace: 5_000_000,
      evidence_hash: pool_test_evidence_hash,
      expires_at: pool_test_expires_at,
      signature: pool_test_claim_sig,
    },
    pool_test_ref(),
    tx,
  )
}

test claim_bounty_rejects_reference_script_attachment() fail {
  // H6: Attaching a reference script to the continuing pool UTxO must FAIL!
  let datum = pool_base_datum()
  let next_datum = pool_next_datum_ada()
  let op_out = make_tagged_payout(pool_test_operator_pkh, 5_000_000, pool_test_ref())
  let griefed_cont =
    Output {
      address: pool_test_addr(),
      value: assets.from_lovelace(95_000_000),
      datum: InlineDatum(next_datum),
      reference_script: Some(pool_test_script_hash),
    }
  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_pool_input(datum, 100_000_000)],
      outputs: [griefed_cont, op_out],
      validity_range: interval.between(pool_test_now - 60_000, pool_test_now),
    }
  test_print_pool.spend(
    pool_test_params(),
    Some(datum),
    ClaimTestPrintBounty {
      operator_pkh: pool_test_operator_pkh,
      reward_lovelace: 5_000_000,
      evidence_hash: pool_test_evidence_hash,
      expires_at: pool_test_expires_at,
      signature: pool_test_claim_sig,
    },
    pool_test_ref(),
    tx,
  )
}

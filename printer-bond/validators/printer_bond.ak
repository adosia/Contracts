use aiken/collection/dict
use aiken/collection/list
use aiken/crypto.{VerificationKeyHash, verify_ed25519_signature}
use aiken/interval.{Finite}
use aiken/math
use aiken/primitive/bytearray
use cardano/address.{Address, Script, VerificationKey}
use cardano/assets.{PolicyId, Value, lovelace_of, quantity_of, tokens}
use cardano/transaction.{
  InlineDatum, Input, Output, OutputReference, Transaction, find_input,
}
use printer_bond/types.{
  Active, BondParams, BondRedeemer, Cooldown, Inactive, MintRedeemer,
  PrinterDatum, RecordShipmentWithRoyalty, RecordShipments, RegisterPrinter,
  RequestCooldown, Slash, SlashToReprintBounty, TopUp, Withdraw,
  cip68_reference_prefix, derive_asset_suffix, min_ref_utxo_lovelace,
  reference_token_name, reprint_bounty_message, shipment_message,
  shipment_royalty_message, slash_message, user_token_name,
}

/// Expected staking credential enforced on every bond UTxO.
/// When `protocol_stake_key_hash` is a 28-byte Cardano staking key hash,
/// payment custody stays locked in the Plutus V3 script while staking rewards
/// and Conway governance power delegate to Adosia's stake pool & dReps.
fn expected_protocol_stake_cred(
  protocol_stake_key_hash: VerificationKeyHash,
) -> Option<address.StakeCredential> {
  // L11: Reject malformed non-empty staking key hashes instead of silently disabling staking.
  let len = bytearray.length(protocol_stake_key_hash)
  if len == 28 {
    Some(address.Inline(address.VerificationKey(protocol_stake_key_hash)))
  } else {
    expect len == 0
    None
  }
}

/// H16: Ensure no other script-locked UTxOs are spent in the same transaction
/// so two validator deployments cannot share a single `tx.treasury_donation` or `tx.fee`.
fn no_other_script_inputs(
  inputs: List<Input>,
  own_ref: OutputReference,
) -> Bool {
  list.all(
    inputs,
    fn(i) {
      if i.output_reference == own_ref {
        True
      } else {
        when i.output.address.payment_credential is {
          VerificationKey(_) -> True
          Script(_) -> False
        }
      }
    },
  )
}

/// Verify `value` holds EXACTLY ONE token under `own_policy` and that it is
/// `ref_name` with quantity 1 (prevents Mint+TopUp merging two Ref NFTs into one UTxO).
fn has_exact_single_ref_token(
  value: Value,
  own_policy: PolicyId,
  ref_name: ByteArray,
) -> Bool {
  ( tokens(value, own_policy) |> dict.to_pairs() ) == [Pair(ref_name, 1)]
}

/// Find the single continuing output back to the exact same script address
/// (preserving Adosia's protocol staking credential) carrying ONLY this (100) Ref NFT.
fn find_continuing_bond_output(
  outputs: List<Output>,
  own_address: Address,
  own_policy: PolicyId,
  ref_name: ByteArray,
) -> Output {
  let matching =
    list.filter(
      outputs,
      fn(out) {
        out.address == own_address && has_exact_single_ref_token(
          out.value,
          own_policy,
          ref_name,
        )
      },
    )
  expect [continuing] = matching
  continuing
}

/// Extract the unique CIP-68 (100) Reference NFT asset name held on `value`
/// under `own_policy`.
fn find_ref_token_name(value: Value, own_policy: PolicyId) -> ByteArray {
  let policy_tokens = tokens(value, own_policy) |> dict.to_pairs()
  let ref_tokens =
    list.filter(
      policy_tokens,
      fn(pair) {
        bytearray.take(pair.1st, 4) == cip68_reference_prefix && pair.2nd == 1
      },
    )
  expect [Pair(ref_name, 1)] = ref_tokens
  ref_name
}

/// Extract an inline `PrinterDatum` from an output.
fn expect_printer_datum(output: Output) -> PrinterDatum {
  expect InlineDatum(raw) = output.datum
  expect d: PrinterDatum = raw
  d
}

/// Sum total lovelace paid to `VerificationKey(pkh)` ONLY on outputs tagged with
/// `InlineDatum(own_ref)` to prevent cross-validator payment double-satisfaction.
fn lovelace_paid_to_pkh_tagged(
  outputs: List<Output>,
  pkh: VerificationKeyHash,
  own_ref: OutputReference,
) -> Int {
  let expected_datum = InlineDatum(own_ref)
  list.foldl(
    outputs,
    0,
    fn(out, acc) {
      if out.address.payment_credential == VerificationKey(pkh) && out.datum == expected_datum {
        acc + lovelace_of(out.value)
      } else {
        acc
      }
    },
  )
}

/// Extract the finite upper bound (ms) of the transaction validity interval.
fn tx_upper_bound_ms(tx: Transaction) -> Int {
  expect Finite(upper) = tx.validity_range.upper_bound.bound_type
  upper
}

/// Extract the finite lower bound (ms) of the transaction validity interval.
fn tx_lower_bound_ms(tx: Transaction) -> Int {
  expect Finite(lower) = tx.validity_range.lower_bound.bound_type
  lower
}

/// Adosia v2 ADA Printer Bond & CIP-68 Reputation Validator (Plutus V3).
///
/// Buyers pay USD via Card/Apple Pay or riverArk (Verified Cash App & Bitcoin)
/// with zero Cardano UX friction and zero MTLs. 3D printer operators lock a
/// non-custodial ADA bond at this validator (split payment script credential +
/// Adosia protocol staking credential delegated to Adosia's pool & dReps)
/// paired with a portable CIP-68 Reputation NFT.
validator printer_bond(params: BondParams) {
  /// Mint a unique CIP-68 (100) Reference NFT + (222) User NFT pair when a 3D
  /// printer operator registers and locks their initial ADA bond.
  mint(redeemer: MintRedeemer, policy_id: PolicyId, self: Transaction) {
    let RegisterPrinter { seed_utxo } = redeemer

    // 1. Seed UTxO must be consumed so asset names are globally unique.
    let seed_consumed =
      list.any(self.inputs, fn(i) { i.output_reference == seed_utxo })

    let suffix = derive_asset_suffix(seed_utxo)
    let ref_name = reference_token_name(suffix)
    let usr_name = user_token_name(suffix)

    // 2. Exactly 1x (100) Reference NFT and 1x (222) User NFT minted under this policy.
    let minted_pairs = tokens(self.mint, policy_id) |> dict.to_pairs()
    let exact_mint =
      list.length(minted_pairs) == 2 && quantity_of(
        self.mint,
        policy_id,
        ref_name,
      ) == 1 && quantity_of(self.mint, policy_id, usr_name) == 1

    // 3. The (100) Reference NFT must be locked at THIS validator script address
    //    paired with Adosia's protocol staking credential (`params.protocol_stake_key_hash`).
    let expected_addr =
      Address {
        payment_credential: Script(policy_id),
        stake_credential: expected_protocol_stake_cred(
          params.protocol_stake_key_hash,
        ),
      }
    let ref_outputs =
      list.filter(
        self.outputs,
        fn(out) {
          out.address == expected_addr && has_exact_single_ref_token(
            out.value,
            policy_id,
            ref_name,
          )
        },
      )
    expect [ref_out] = ref_outputs
    let datum = expect_printer_datum(ref_out)

    // 4. Operator must sign registration, lock >= min_bond_lovelace (+ min-UTxO),
    //    respect field length bounds, and initialize clean reputation counters.
    let valid_initial_state =
      ref_out.reference_script == None && assets.without_lovelace(ref_out.value) == assets.from_asset(
        policy_id,
        ref_name,
        1,
      ) && list.has(self.extra_signatories, datum.operator_pkh) && bytearray.length(
        datum.operator_pkh,
      ) == 28 && bytearray.length(datum.machine_id) > 0 && bytearray.length(
        datum.machine_id,
      ) <= 64 && bytearray.length(datum.region_code) > 0 && bytearray.length(
        datum.region_code,
      ) <= 64 && datum.last_attestation_hash == #"" && datum.bond_lovelace >= params.min_bond_lovelace && lovelace_of(
        ref_out.value,
      ) >= datum.bond_lovelace + min_ref_utxo_lovelace && datum.jobs_completed == 0 && datum.jobs_missed == 0 && datum.attestation_nonce == 0 && datum.status == Active

    and {
      seed_consumed?,
      exact_mint?,
      valid_initial_state?,
    }
  }

  /// Spend validator governing bond top-ups, carrier-verified shipment reputation
  /// updates, non-custodial Cardano Treasury slashing, cooldowns, and bond withdrawal.
  spend(
    datum_opt: Option<PrinterDatum>,
    redeemer: BondRedeemer,
    own_ref: OutputReference,
    self: Transaction,
  ) {
    expect Some(datum) = datum_opt
    expect Some(own_input) = find_input(self.inputs, own_ref)
    expect Script(own_policy) = own_input.output.address.payment_credential
    let expected_stake =
      expected_protocol_stake_cred(params.protocol_stake_key_hash)
    expect own_input.output.address.stake_credential == expected_stake

    // Disallow spending multiple script UTxOs from this validator in one tx
    // to prevent double-satisfaction across printers.
    let own_script_inputs =
      list.filter(
        self.inputs,
        fn(i) { i.output.address.payment_credential == Script(own_policy) },
      )
    expect [_single] = own_script_inputs

    let ref_name = find_ref_token_name(own_input.output.value, own_policy)
    let continuing =
      find_continuing_bond_output(
        self.outputs,
        own_input.output.address,
        own_policy,
        ref_name,
      )
    let next = expect_printer_datum(continuing)

    // M4: Reject dust-token griefing and reference-script attachment on continuing bond UTxOs.
    expect continuing.reference_script == None
    expect assets.without_lovelace(continuing.value) == assets.from_asset(
      own_policy,
      ref_name,
      1,
    )

    let in_lovelace = lovelace_of(own_input.output.value)
    let out_lovelace = lovelace_of(continuing.value)

    // Identity fields are strictly immutable across all state transitions.
    let identity_preserved =
      next.operator_pkh == datum.operator_pkh && next.machine_id == datum.machine_id && next.region_code == datum.region_code

    expect identity_preserved

    when redeemer is {
      TopUp { added_lovelace } -> {
        let signed_by_operator =
          list.has(self.extra_signatories, datum.operator_pkh)
        let new_bond = datum.bond_lovelace + added_lovelace
        let expected_status =
          if new_bond >= params.min_bond_lovelace {
            Active
          } else {
            datum.status
          }

        and {
          signed_by_operator?,
          (added_lovelace > 0)?,
          (out_lovelace >= in_lovelace + added_lovelace)?,
          (out_lovelace >= new_bond + min_ref_utxo_lovelace)?,
          (next.bond_lovelace == new_bond)?,
          (next.jobs_completed == datum.jobs_completed)?,
          (next.jobs_missed == datum.jobs_missed)?,
          (next.attestation_nonce == datum.attestation_nonce)?,
          (next.last_attestation_hash == datum.last_attestation_hash)?,
          (next.status == expected_status)?,
        }
      }

      RecordShipments { count, batch_hash, expires_at, signature } -> {
        let next_nonce = datum.attestation_nonce + 1
        let upper = tx_upper_bound_ms(self)
        let msg =
          shipment_message(
            own_policy,
            ref_name,
            datum.machine_id,
            next_nonce,
            count,
            expires_at,
            batch_hash,
          )
        let sig_valid =
          verify_ed25519_signature(params.oracle_vkey, msg, signature)

        and {
          (count > 0)?,
          (upper <= expires_at)?,
          (bytearray.length(batch_hash) == 32)?,
          sig_valid?,
          (out_lovelace >= in_lovelace)?,
          (next.bond_lovelace == datum.bond_lovelace)?,
          (next.jobs_completed == datum.jobs_completed + count)?,
          (next.jobs_missed == datum.jobs_missed)?,
          (next.attestation_nonce == next_nonce)?,
          (next.last_attestation_hash == batch_hash)?,
          (next.status == datum.status)?,
        }
      }

      RecordShipmentWithRoyalty {
        count,
        batch_hash,
        designer_pkh,
        royalty_lovelace,
        oracle_fee_pkh,
        oracle_fee_lovelace,
        treasury_lovelace,
        min_tx_fee_lovelace,
        expires_at,
        signature,
      } -> {
        let next_nonce = datum.attestation_nonce + 1
        let upper = tx_upper_bound_ms(self)
        let msg =
          shipment_royalty_message(
            own_policy,
            ref_name,
            datum.machine_id,
            next_nonce,
            count,
            designer_pkh,
            royalty_lovelace,
            oracle_fee_pkh,
            oracle_fee_lovelace,
            treasury_lovelace,
            min_tx_fee_lovelace,
            expires_at,
            batch_hash,
          )
        let sig_valid =
          verify_ed25519_signature(params.oracle_vkey, msg, signature)

        // Prevent double-counting when the design creator and protocol oracle share
        // the same Cardano payment key hash (e.g., official RiverArk RA designs),
        // and require `InlineDatum(own_ref)` tagging to prevent cross-validator reuse.
        let payouts_ok =
          if designer_pkh == oracle_fee_pkh {
            let needed = royalty_lovelace + oracle_fee_lovelace
            if needed > 0 {
              lovelace_paid_to_pkh_tagged(self.outputs, designer_pkh, own_ref) >= needed
            } else {
              True
            }
          } else {
            let designer_ok =
              if royalty_lovelace > 0 {
                lovelace_paid_to_pkh_tagged(
                  self.outputs,
                  designer_pkh,
                  own_ref,
                ) >= royalty_lovelace
              } else {
                True
              }
            let oracle_ok =
              if oracle_fee_lovelace > 0 {
                lovelace_paid_to_pkh_tagged(
                  self.outputs,
                  oracle_fee_pkh,
                  own_ref,
                ) >= oracle_fee_lovelace
              } else {
                True
              }
            designer_ok && oracle_ok
          }

        // Optional Conway L1 native Treasury donation (1 lovelace min, zero minUTxO).
        // Toggleable per voucher without redeploying the validator.
        let treasury_ok =
          if treasury_lovelace > 0 {
            when self.treasury_donation is {
              Some(amt) -> amt >= treasury_lovelace
              None -> False
            }
          } else {
            True
          }

        // Optional L1 tx fee floor (routes 80% directly to SPOs & ADA staking rewards
        // and 20% baseline tau to Treasury if governance underperforms).
        let min_fee_ok =
          if min_tx_fee_lovelace > 0 {
            self.fee >= min_tx_fee_lovelace
          } else {
            True
          }

        and {
          no_other_script_inputs(self.inputs, own_ref)?,
          (count > 0)?,
          (upper <= expires_at)?,
          (bytearray.length(designer_pkh) == 28)?,
          (bytearray.length(oracle_fee_pkh) == 28)?,
          (royalty_lovelace >= 0)?,
          (oracle_fee_lovelace >= 0)?,
          (treasury_lovelace >= 0)?,
          (min_tx_fee_lovelace >= 0)?,
          (bytearray.length(batch_hash) == 32)?,
          sig_valid?,
          payouts_ok?,
          treasury_ok?,
          min_fee_ok?,
          // Bond UTxO value is untouched - royalties come from Operator's Royalty/Gas wallet.
          (out_lovelace >= in_lovelace)?,
          (next.bond_lovelace == datum.bond_lovelace)?,
          (next.jobs_completed == datum.jobs_completed + count)?,
          (next.jobs_missed == datum.jobs_missed)?,
          (next.attestation_nonce == next_nonce)?,
          (next.last_attestation_hash == batch_hash)?,
          (next.status == datum.status)?,
        }
      }

      Slash { order_hash, slash_lovelace, expires_at, signature } -> {
        let next_nonce = datum.attestation_nonce + 1
        let upper = tx_upper_bound_ms(self)
        let msg =
          slash_message(
            own_policy,
            ref_name,
            datum.machine_id,
            next_nonce,
            slash_lovelace,
            expires_at,
            order_hash,
          )
        let sig_valid =
          verify_ed25519_signature(params.oracle_vkey, msg, signature)

        // Never slash below the 2 ADA min-UTxO holding the CIP-68 Ref NFT.
        let actual_slash = math.min(slash_lovelace, datum.bond_lovelace)
        let remaining_bond = datum.bond_lovelace - actual_slash

        // Native Conway (CIP-1694) Plutus V3 Cardano Protocol Treasury donation:
        // zero wallet address, zero private keys, zero custody, zero MTLs.
        let donated_to_treasury =
          when self.treasury_donation is {
            Some(amt) -> amt >= actual_slash
            None -> False
          }

        let expected_status =
          if remaining_bond < params.min_bond_lovelace {
            Inactive
          } else {
            datum.status
          }

        and {
          no_other_script_inputs(self.inputs, own_ref)?,
          (slash_lovelace > 0)?,
          (datum.bond_lovelace > 0)?,
          (upper <= expires_at)?,
          (bytearray.length(order_hash) == 32)?,
          sig_valid?,
          donated_to_treasury?,
          (out_lovelace >= in_lovelace - actual_slash)?,
          (out_lovelace >= remaining_bond + min_ref_utxo_lovelace)?,
          (next.bond_lovelace == remaining_bond)?,
          (next.jobs_completed == datum.jobs_completed)?,
          (next.jobs_missed == datum.jobs_missed + 1)?,
          (next.attestation_nonce == next_nonce)?,
          (next.last_attestation_hash == order_hash)?,
          (next.status == expected_status)?,
        }
      }

      SlashToReprintBounty {
        order_hash,
        bounty_lovelace,
        treasury_lovelace,
        backup_operator_pkh,
        expires_at,
        signature,
      } -> {
        let next_nonce = datum.attestation_nonce + 1
        let upper = tx_upper_bound_ms(self)
        let msg =
          reprint_bounty_message(
            own_policy,
            ref_name,
            datum.machine_id,
            next_nonce,
            bounty_lovelace,
            treasury_lovelace,
            backup_operator_pkh,
            expires_at,
            order_hash,
          )
        let sig_valid =
          verify_ed25519_signature(params.oracle_vkey, msg, signature)

        // Anti-collusion: Operator A can NEVER collect their own reprint bounty,
        // and treasury share MUST be at least 40% (treasury * 3 >= bounty * 2)
        // both before AND after clamping to `datum.bond_lovelace`.
        expect bounty_lovelace > 0 && treasury_lovelace > 0
        let distinct_backup = backup_operator_pkh != datum.operator_pkh
        let ratio_ok = treasury_lovelace * 3 >= bounty_lovelace * 2

        let requested_total = bounty_lovelace + treasury_lovelace
        let actual_total_slash = math.min(requested_total, datum.bond_lovelace)
        let proportional_treasury =
          ( actual_total_slash * treasury_lovelace + requested_total - 1 ) / requested_total
        let min_40pct_treasury = ( actual_total_slash * 40 + 99 ) / 100
        let actual_treasury =
          math.min(
            actual_total_slash,
            math.max(proportional_treasury, min_40pct_treasury),
          )
        let actual_bounty = actual_total_slash - actual_treasury
        let remaining_bond = datum.bond_lovelace - actual_total_slash

        let backup_paid =
          lovelace_paid_to_pkh_tagged(
            self.outputs,
            backup_operator_pkh,
            own_ref,
          )
        let treasury_ok =
          when self.treasury_donation is {
            Some(amt) -> amt >= actual_treasury
            None -> False
          }

        let expected_status =
          if remaining_bond < params.min_bond_lovelace {
            Inactive
          } else {
            datum.status
          }

        and {
          no_other_script_inputs(self.inputs, own_ref)?,
          (bounty_lovelace > 0)?,
          (treasury_lovelace > 0)?,
          ratio_ok?,
          (datum.bond_lovelace > 0)?,
          (upper <= expires_at)?,
          (bytearray.length(backup_operator_pkh) == 28)?,
          (bytearray.length(order_hash) == 32)?,
          distinct_backup?,
          sig_valid?,
          (actual_treasury > 0)?,
          (backup_paid >= actual_bounty)?,
          treasury_ok?,
          (out_lovelace >= in_lovelace - actual_total_slash)?,
          (out_lovelace >= remaining_bond + min_ref_utxo_lovelace)?,
          (next.bond_lovelace == remaining_bond)?,
          (next.jobs_completed == datum.jobs_completed)?,
          (next.jobs_missed == datum.jobs_missed + 1)?,
          (next.attestation_nonce == next_nonce)?,
          (next.last_attestation_hash == order_hash)?,
          (next.status == expected_status)?,
        }
      }

      RequestCooldown { unlock_time } -> {
        let signed_by_operator =
          list.has(self.extra_signatories, datum.operator_pkh)
        let upper = tx_upper_bound_ms(self)
        // Allow cooldown from BOTH Active AND Inactive (so a bond remainder after
        // a slash below min_bond_lovelace is never permanently trapped).
        let can_start_cooldown =
          ( datum.status == Active || datum.status == Inactive ) && datum.bond_lovelace > 0

        and {
          signed_by_operator?,
          can_start_cooldown?,
          (unlock_time >= upper + params.cooldown_ms)?,
          (out_lovelace >= in_lovelace)?,
          (next.bond_lovelace == datum.bond_lovelace)?,
          (next.jobs_completed == datum.jobs_completed)?,
          (next.jobs_missed == datum.jobs_missed)?,
          (next.attestation_nonce == datum.attestation_nonce)?,
          (next.last_attestation_hash == datum.last_attestation_hash)?,
          (next.status == Cooldown { unlock_time })?,
        }
      }

      Withdraw -> {
        let signed_by_operator =
          list.has(self.extra_signatories, datum.operator_pkh)
        expect Cooldown { unlock_time } = datum.status
        let lower = tx_lower_bound_ms(self)

        and {
          signed_by_operator?,
          (lower >= unlock_time)?,
          (out_lovelace >= min_ref_utxo_lovelace)?,
          (next.bond_lovelace == 0)?,
          (next.jobs_completed == datum.jobs_completed)?,
          (next.jobs_missed == datum.jobs_missed)?,
          (next.attestation_nonce == datum.attestation_nonce)?,
          (next.last_attestation_hash == datum.last_attestation_hash)?,
          (next.status == Inactive)?,
        }
      }
    }
  }

  else(_) {
    fail
  }
}

// ============================================================================
// Unit Tests (including real Ed25519 cross-language vectors signed in Python)
// ============================================================================

const test_oracle_vkey: ByteArray =
  #"d04ab232742bb4ab3a1368bd4615e4e6d0224ab71a016baf8520a332c9778737"

const test_operator_pkh: ByteArray =
  #"11111111111111111111111111111111111111111111111111111111"

const test_protocol_stake: ByteArray =
  #"22222222222222222222222222222222222222222222222222222222"

const test_attacker_stake: ByteArray =
  #"33333333333333333333333333333333333333333333333333333333"

const test_policy_id: ByteArray =
  #"44444444444444444444444444444444444444444444444444444444"

const test_machine_id: ByteArray = #"41444f5349412d5052494e5445522d3031"

const test_region: ByteArray = #"55532d45415354"

const test_now: Int = 1_799_000_000_000

const test_expires_at: Int = 1_800_000_000_000

const test_batch_hash: ByteArray =
  #"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"

const test_ship_sig: ByteArray =
  #"a5f4a240692c8ccd6a336d73d89310bac87d4f499869e2bf9798400fe055082f4e39f001bcd03c3f430f7c28a35a69d4e554bb0f6580cbca4d01c1ab6be61f01"

const test_ship_other_ref_sig: ByteArray =
  #"979fce72e3f0a5c36692999c80d48b91e903c74140f44fde384a6db40a440384646dfed62086003708fc540b5dfd7c3195ec2aacd9db4b3a081082aeb9fd1507"

const test_order_hash: ByteArray =
  #"bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"

const test_slash_sig: ByteArray =
  #"cdb33a91733a1b978522e68f3f04cbe9bb0dbc34a8994d12cda1016b5d64ec0bf9a04cb9dce6e006b224ff0103f807f86416d0618450808e385181550f8c7505"

const test_backup_pkh: ByteArray =
  #"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"

const test_reprint_order_hash: ByteArray =
  #"cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc"

const test_reprint_sig: ByteArray =
  #"4c446401f3c6d8063f3903c673a35bdfdb4f00a38bc7cf71a5c334843f2ec25a0251269cb814506641ffc9c85658cd2de51798f867a796b7a4aa46b3ccede207"

const test_reprint_clamp_sig: ByteArray =
  #"80898ee5013c9c4b24a819135df13c85be9c59e14c6f29fd21cd6f10d4e2d3d40d57285204b48db6814add1a975bc930cfc9a049f671698ec04ef28cca15610c"

const test_reprint_zero_treasury_sig: ByteArray =
  #"185fb5074893761346d65ff8dd9c232084b2b2c3160d932b80aab6695bc08559042f6fed18491234db84c6eff6d867f584510ea0a5899a845dd2f4416f82b50f"

fn test_params() -> BondParams {
  BondParams {
    oracle_vkey: test_oracle_vkey,
    min_bond_lovelace: 200_000_000,
    cooldown_ms: 604_800_000,
    protocol_stake_key_hash: test_protocol_stake,
  }
}

fn test_script_addr() -> Address {
  Address {
    payment_credential: Script(test_policy_id),
    stake_credential: Some(
      address.Inline(address.VerificationKey(test_protocol_stake)),
    ),
  }
}

fn test_seed_ref() -> OutputReference {
  OutputReference {
    transaction_id: #"9999999999999999999999999999999999999999999999999999999999999999",
    output_index: 0,
  }
}

fn test_ref_name() -> ByteArray {
  reference_token_name(derive_asset_suffix(test_seed_ref()))
}

fn test_usr_name() -> ByteArray {
  user_token_name(derive_asset_suffix(test_seed_ref()))
}

fn base_datum() -> PrinterDatum {
  PrinterDatum {
    operator_pkh: test_operator_pkh,
    machine_id: test_machine_id,
    region_code: test_region,
    bond_lovelace: 500_000_000,
    jobs_completed: 0,
    jobs_missed: 0,
    attestation_nonce: 0,
    last_attestation_hash: #"",
    status: Active,
  }
}

fn make_bond_value(lovelace: Int) -> Value {
  assets.from_lovelace(lovelace)
    |> assets.add(test_policy_id, test_ref_name(), 1)
}

fn make_bond_input(datum: PrinterDatum, lovelace: Int) -> Input {
  Input {
    output_reference: test_seed_ref(),
    output: Output {
      address: test_script_addr(),
      value: make_bond_value(lovelace),
      datum: InlineDatum(datum),
      reference_script: None,
    },
  }
}

fn make_bond_output(
  addr: Address,
  datum: PrinterDatum,
  lovelace: Int,
) -> Output {
  Output {
    address: addr,
    value: make_bond_value(lovelace),
    datum: InlineDatum(datum),
    reference_script: None,
  }
}

fn make_tagged_output(
  pkh: VerificationKeyHash,
  lovelace: Int,
  tag_ref: OutputReference,
) -> Output {
  Output {
    address: address.from_verification_key(pkh),
    value: assets.from_lovelace(lovelace),
    datum: InlineDatum(tag_ref),
    reference_script: None,
  }
}

test register_printer_succeeds() {
  let seed = test_seed_ref()
  let datum = base_datum()
  let minted =
    assets.from_asset(test_policy_id, test_ref_name(), 1)
      |> assets.add(test_policy_id, test_usr_name(), 1)

  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [
        Input {
          output_reference: seed,
          output: Output {
            address: address.from_verification_key(test_operator_pkh),
            value: assets.from_lovelace(600_000_000),
            datum: transaction.NoDatum,
            reference_script: None,
          },
        },
      ],
      outputs: [
        make_bond_output(test_script_addr(), datum, 502_000_000),
        Output {
          address: address.from_verification_key(test_operator_pkh),
          value: assets.from_lovelace(2_000_000)
            |> assets.add(test_policy_id, test_usr_name(), 1),
          datum: transaction.NoDatum,
          reference_script: None,
        },
      ],
      mint: minted,
      extra_signatories: [test_operator_pkh],
    }

  printer_bond.mint(
    test_params(),
    RegisterPrinter { seed_utxo: seed },
    test_policy_id,
    tx,
  )
}

test register_printer_rejects_underfunded_bond() fail {
  let seed = test_seed_ref()
  let datum = PrinterDatum { ..base_datum(), bond_lovelace: 100_000_000 }
  let minted =
    assets.from_asset(test_policy_id, test_ref_name(), 1)
      |> assets.add(test_policy_id, test_usr_name(), 1)

  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [
        Input {
          output_reference: seed,
          output: Output {
            address: address.from_verification_key(test_operator_pkh),
            value: assets.from_lovelace(200_000_000),
            datum: transaction.NoDatum,
            reference_script: None,
          },
        },
      ],
      outputs: [make_bond_output(test_script_addr(), datum, 102_000_000)],
      mint: minted,
      extra_signatories: [test_operator_pkh],
    }

  printer_bond.mint(
    test_params(),
    RegisterPrinter { seed_utxo: seed },
    test_policy_id,
    tx,
  )
}

test register_printer_rejects_wrong_stake_credential() fail {
  let seed = test_seed_ref()
  let datum = base_datum()
  let minted =
    assets.from_asset(test_policy_id, test_ref_name(), 1)
      |> assets.add(test_policy_id, test_usr_name(), 1)
  let wrong_stake_addr =
    Address {
      payment_credential: Script(test_policy_id),
      stake_credential: Some(
        address.Inline(address.VerificationKey(test_attacker_stake)),
      ),
    }

  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [
        Input {
          output_reference: seed,
          output: Output {
            address: address.from_verification_key(test_operator_pkh),
            value: assets.from_lovelace(600_000_000),
            datum: transaction.NoDatum,
            reference_script: None,
          },
        },
      ],
      outputs: [
        make_bond_output(wrong_stake_addr, datum, 502_000_000),
        Output {
          address: address.from_verification_key(test_operator_pkh),
          value: assets.from_lovelace(2_000_000)
            |> assets.add(test_policy_id, test_usr_name(), 1),
          datum: transaction.NoDatum,
          reference_script: None,
        },
      ],
      mint: minted,
      extra_signatories: [test_operator_pkh],
    }

  printer_bond.mint(
    test_params(),
    RegisterPrinter { seed_utxo: seed },
    test_policy_id,
    tx,
  )
}

test register_printer_rejects_missing_stake_credential() fail {
  let seed = test_seed_ref()
  let datum = base_datum()
  let minted =
    assets.from_asset(test_policy_id, test_ref_name(), 1)
      |> assets.add(test_policy_id, test_usr_name(), 1)
  let unstaked_addr =
    Address {
      payment_credential: Script(test_policy_id),
      stake_credential: None,
    }

  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [
        Input {
          output_reference: seed,
          output: Output {
            address: address.from_verification_key(test_operator_pkh),
            value: assets.from_lovelace(600_000_000),
            datum: transaction.NoDatum,
            reference_script: None,
          },
        },
      ],
      outputs: [
        make_bond_output(unstaked_addr, datum, 502_000_000),
        Output {
          address: address.from_verification_key(test_operator_pkh),
          value: assets.from_lovelace(2_000_000)
            |> assets.add(test_policy_id, test_usr_name(), 1),
          datum: transaction.NoDatum,
          reference_script: None,
        },
      ],
      mint: minted,
      extra_signatories: [test_operator_pkh],
    }

  printer_bond.mint(
    test_params(),
    RegisterPrinter { seed_utxo: seed },
    test_policy_id,
    tx,
  )
}

test top_up_increases_bond_and_preserves_staking() {
  let d0 = base_datum()
  let d1 = PrinterDatum { ..d0, bond_lovelace: 750_000_000 }
  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_bond_input(d0, 502_000_000)],
      outputs: [make_bond_output(test_script_addr(), d1, 752_000_000)],
      extra_signatories: [test_operator_pkh],
    }

  printer_bond.spend(
    test_params(),
    Some(d0),
    TopUp { added_lovelace: 250_000_000 },
    test_seed_ref(),
    tx,
  )
}

test record_shipments_verifies_python_ed25519_signature() {
  let d0 = base_datum()
  let d1 =
    PrinterDatum {
      ..d0,
      jobs_completed: 3,
      attestation_nonce: 1,
      last_attestation_hash: test_batch_hash,
    }
  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_bond_input(d0, 502_000_000)],
      outputs: [make_bond_output(test_script_addr(), d1, 502_000_000)],
      validity_range: interval.between(test_now - 60_000, test_now),
    }

  printer_bond.spend(
    test_params(),
    Some(d0),
    RecordShipments {
      count: 3,
      batch_hash: test_batch_hash,
      expires_at: test_expires_at,
      signature: test_ship_sig,
    },
    test_seed_ref(),
    tx,
  )
}

test record_shipments_rejects_replay_nonce() fail {
  // Nonce is already 1, so replaying the nonce-1 signature must fail.
  let d0 = PrinterDatum { ..base_datum(), attestation_nonce: 1 }
  let d1 =
    PrinterDatum {
      ..d0,
      jobs_completed: 3,
      attestation_nonce: 2,
      last_attestation_hash: test_batch_hash,
    }
  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_bond_input(d0, 502_000_000)],
      outputs: [make_bond_output(test_script_addr(), d1, 502_000_000)],
      validity_range: interval.between(test_now - 60_000, test_now),
    }

  printer_bond.spend(
    test_params(),
    Some(d0),
    RecordShipments {
      count: 3,
      batch_hash: test_batch_hash,
      expires_at: test_expires_at,
      signature: test_ship_sig,
    },
    test_seed_ref(),
    tx,
  )
}

test slash_donates_natively_to_cardano_treasury() {
  let d0 = base_datum()
  let d1 =
    PrinterDatum {
      ..d0,
      bond_lovelace: 450_000_000,
      jobs_missed: 1,
      attestation_nonce: 1,
      last_attestation_hash: test_order_hash,
    }
  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_bond_input(d0, 502_000_000)],
      outputs: [make_bond_output(test_script_addr(), d1, 452_000_000)],
      validity_range: interval.between(test_now - 60_000, test_now),
      treasury_donation: Some(50_000_000),
    }

  printer_bond.spend(
    test_params(),
    Some(d0),
    Slash {
      order_hash: test_order_hash,
      slash_lovelace: 50_000_000,
      expires_at: test_expires_at,
      signature: test_slash_sig,
    },
    test_seed_ref(),
    tx,
  )
}

test slash_rejects_missing_or_short_treasury_donation() fail {
  let d0 = base_datum()
  let d1 =
    PrinterDatum {
      ..d0,
      bond_lovelace: 450_000_000,
      jobs_missed: 1,
      attestation_nonce: 1,
      last_attestation_hash: test_order_hash,
    }
  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_bond_input(d0, 502_000_000)],
      outputs: [
        make_bond_output(test_script_addr(), d1, 452_000_000),
        // Attacker tries to pocket the slashed ADA instead of donating to Cardano Treasury
        Output {
          address: address.from_verification_key(test_attacker_stake),
          value: assets.from_lovelace(50_000_000),
          datum: transaction.NoDatum,
          reference_script: None,
        },
      ],
      validity_range: interval.between(test_now - 60_000, test_now),
      treasury_donation: None,
    }

  printer_bond.spend(
    test_params(),
    Some(d0),
    Slash {
      order_hash: test_order_hash,
      slash_lovelace: 50_000_000,
      expires_at: test_expires_at,
      signature: test_slash_sig,
    },
    test_seed_ref(),
    tx,
  )
}

test slash_cannot_hijack_operator_staking_credential() fail {
  let d0 = base_datum()
  let d1 =
    PrinterDatum {
      ..d0,
      bond_lovelace: 450_000_000,
      jobs_missed: 1,
      attestation_nonce: 1,
      last_attestation_hash: test_order_hash,
    }
  let hijacked_addr =
    Address {
      payment_credential: Script(test_policy_id),
      stake_credential: Some(
        address.Inline(address.VerificationKey(test_attacker_stake)),
      ),
    }
  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_bond_input(d0, 502_000_000)],
      outputs: [make_bond_output(hijacked_addr, d1, 452_000_000)],
      validity_range: interval.between(test_now - 60_000, test_now),
      treasury_donation: Some(50_000_000),
    }

  printer_bond.spend(
    test_params(),
    Some(d0),
    Slash {
      order_hash: test_order_hash,
      slash_lovelace: 50_000_000,
      expires_at: test_expires_at,
      signature: test_slash_sig,
    },
    test_seed_ref(),
    tx,
  )
}

test request_cooldown_and_withdraw_lifecycle() {
  let now = 1_700_000_000_000
  let unlock = now + 604_800_000
  let d0 = base_datum()
  let d1 = PrinterDatum { ..d0, status: Cooldown { unlock_time: unlock } }

  let cooldown_tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_bond_input(d0, 502_000_000)],
      outputs: [make_bond_output(test_script_addr(), d1, 502_000_000)],
      validity_range: interval.between(now - 60_000, now),
      extra_signatories: [test_operator_pkh],
    }

  let cooldown_ok =
    printer_bond.spend(
      test_params(),
      Some(d0),
      RequestCooldown { unlock_time: unlock },
      test_seed_ref(),
      cooldown_tx,
    )

  let d2 = PrinterDatum { ..d1, bond_lovelace: 0, status: Inactive }
  let withdraw_tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_bond_input(d1, 502_000_000)],
      outputs: [
        make_bond_output(test_script_addr(), d2, 2_000_000),
        Output {
          address: address.from_verification_key(test_operator_pkh),
          value: assets.from_lovelace(500_000_000),
          datum: transaction.NoDatum,
          reference_script: None,
        },
      ],
      validity_range: interval.after(unlock + 1_000),
      extra_signatories: [test_operator_pkh],
    }

  let withdraw_ok =
    printer_bond.spend(
      test_params(),
      Some(d1),
      Withdraw,
      test_seed_ref(),
      withdraw_tx,
    )

  cooldown_ok && withdraw_ok
}

test withdraw_rejects_before_cooldown_expires() fail {
  let unlock = 1_700_604_800_000
  let d1 = PrinterDatum { ..base_datum(), status: Cooldown { unlock_time: unlock } }
  let d2 = PrinterDatum { ..d1, bond_lovelace: 0, status: Inactive }

  let early_tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_bond_input(d1, 502_000_000)],
      outputs: [make_bond_output(test_script_addr(), d2, 2_000_000)],
      validity_range: interval.after(unlock - 10_000),
      extra_signatories: [test_operator_pkh],
    }

  printer_bond.spend(
    test_params(),
    Some(d1),
    Withdraw,
    test_seed_ref(),
    early_tx,
  )
}

test slash_to_reprint_bounty_pays_backup_and_donates_treasury() {
  let d0 = base_datum()
  let d1 =
    PrinterDatum {
      ..d0,
      bond_lovelace: 400_000_000,
      jobs_missed: 1,
      attestation_nonce: 1,
      last_attestation_hash: test_reprint_order_hash,
    }
  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_bond_input(d0, 502_000_000)],
      outputs: [
        make_bond_output(test_script_addr(), d1, 402_000_000),
        make_tagged_output(test_backup_pkh, 60_000_000, test_seed_ref()),
      ],
      validity_range: interval.between(test_now - 60_000, test_now),
      treasury_donation: Some(40_000_000),
    }

  printer_bond.spend(
    test_params(),
    Some(d0),
    SlashToReprintBounty {
      order_hash: test_reprint_order_hash,
      bounty_lovelace: 60_000_000,
      treasury_lovelace: 40_000_000,
      backup_operator_pkh: test_backup_pkh,
      expires_at: test_expires_at,
      signature: test_reprint_sig,
    },
    test_seed_ref(),
    tx,
  )
}

test slash_to_reprint_bounty_rejects_self_rescue() fail {
  let d0 = base_datum()
  let d1 =
    PrinterDatum {
      ..d0,
      bond_lovelace: 400_000_000,
      jobs_missed: 1,
      attestation_nonce: 1,
      last_attestation_hash: test_reprint_order_hash,
    }
  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_bond_input(d0, 502_000_000)],
      outputs: [
        make_bond_output(test_script_addr(), d1, 402_000_000),
        make_tagged_output(test_operator_pkh, 60_000_000, test_seed_ref()),
      ],
      validity_range: interval.between(test_now - 60_000, test_now),
      treasury_donation: Some(40_000_000),
    }

  printer_bond.spend(
    test_params(),
    Some(d0),
    SlashToReprintBounty {
      order_hash: test_reprint_order_hash,
      bounty_lovelace: 60_000_000,
      treasury_lovelace: 40_000_000,
      backup_operator_pkh: test_operator_pkh,
      expires_at: test_expires_at,
      signature: test_reprint_sig,
    },
    test_seed_ref(),
    tx,
  )
}

test slash_to_reprint_bounty_rejects_missing_treasury_donation() fail {
  let d0 = base_datum()
  let d1 =
    PrinterDatum {
      ..d0,
      bond_lovelace: 400_000_000,
      jobs_missed: 1,
      attestation_nonce: 1,
      last_attestation_hash: test_reprint_order_hash,
    }
  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_bond_input(d0, 502_000_000)],
      outputs: [
        make_bond_output(test_script_addr(), d1, 402_000_000),
        make_tagged_output(test_backup_pkh, 60_000_000, test_seed_ref()),
      ],
      validity_range: interval.between(test_now - 60_000, test_now),
      treasury_donation: None,
    }

  printer_bond.spend(
    test_params(),
    Some(d0),
    SlashToReprintBounty {
      order_hash: test_reprint_order_hash,
      bounty_lovelace: 60_000_000,
      treasury_lovelace: 40_000_000,
      backup_operator_pkh: test_backup_pkh,
      expires_at: test_expires_at,
      signature: test_reprint_sig,
    },
    test_seed_ref(),
    tx,
  )
}

const test_designer_pkh: ByteArray =
  #"55555555555555555555555555555555555555555555555555555555"

const test_oracle_fee_pkh: ByteArray =
  #"66666666666666666666666666666666666666666666666666666666"

const test_royalty_batch_hash: ByteArray =
  #"dddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddd"

const test_royalty_distinct_sig: ByteArray =
  #"6aa304f55f9b3e04f912821d515862b88657d2989e1ed59069a3efc3a798a6f80274f9c5bae8004e60958d4878ce824cba0baab9a13692192e8d906bd2f11500"

const test_royalty_ra_same_sig: ByteArray =
  #"fb6cbed96994f79321c0b27860cbf7a417b334c3d32eb51b6d15e5f297ceb076ab49a87fb9e852ac4f022a542951cfe88be4428470b6d23fb31fd252eb918804"

const test_royalty_future_020_090_sig: ByteArray =
  #"674b0baa02ebae8b78bc9b8d3b3901d5d05a293ce18945a91bc627db07053211f52d49878d9e79984935e4e0a9015d96568c247898d02eaa4fbb96ec10018600"

const test_royalty_fee_boost_sig: ByteArray =
  #"db33c4ae69283702aee197100658159cfc43d940aa9d75c8c54a1a5b3f11ee73ccb1260df924c75dd0b8952c94330e335fb98b9350d30b9e8db00d551a0e880b"

test record_shipment_with_royalty_pays_designer_oracle_and_treasury() {
  let d0 = base_datum()
  let d1 =
    PrinterDatum {
      ..d0,
      jobs_completed: 1,
      attestation_nonce: 1,
      last_attestation_hash: test_royalty_batch_hash,
    }
  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_bond_input(d0, 502_000_000)],
      outputs: [
        make_bond_output(test_script_addr(), d1, 502_000_000),
        make_tagged_output(test_designer_pkh, 3_000_000, test_seed_ref()),
        make_tagged_output(test_oracle_fee_pkh, 1_000_000, test_seed_ref()),
      ],
      treasury_donation: Some(100_000),
      validity_range: interval.between(test_now - 60_000, test_now),
    }

  printer_bond.spend(
    test_params(),
    Some(d0),
    RecordShipmentWithRoyalty {
      count: 1,
      batch_hash: test_royalty_batch_hash,
      designer_pkh: test_designer_pkh,
      royalty_lovelace: 3_000_000,
      oracle_fee_pkh: test_oracle_fee_pkh,
      oracle_fee_lovelace: 1_000_000,
      treasury_lovelace: 100_000,
      min_tx_fee_lovelace: 0,
      expires_at: test_expires_at,
      signature: test_royalty_distinct_sig,
    },
    test_seed_ref(),
    tx,
  )
}

test record_shipment_with_royalty_rejects_short_designer_payout() fail {
  let d0 = base_datum()
  let d1 =
    PrinterDatum {
      ..d0,
      jobs_completed: 1,
      attestation_nonce: 1,
      last_attestation_hash: test_royalty_batch_hash,
    }
  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_bond_input(d0, 502_000_000)],
      outputs: [
        make_bond_output(test_script_addr(), d1, 502_000_000),
        // Only pays 2 ADA instead of required 3 ADA royalty!
        make_tagged_output(test_designer_pkh, 2_000_000, test_seed_ref()),
        make_tagged_output(test_oracle_fee_pkh, 1_000_000, test_seed_ref()),
      ],
      treasury_donation: Some(100_000),
      validity_range: interval.between(test_now - 60_000, test_now),
    }

  printer_bond.spend(
    test_params(),
    Some(d0),
    RecordShipmentWithRoyalty {
      count: 1,
      batch_hash: test_royalty_batch_hash,
      designer_pkh: test_designer_pkh,
      royalty_lovelace: 3_000_000,
      oracle_fee_pkh: test_oracle_fee_pkh,
      oracle_fee_lovelace: 1_000_000,
      treasury_lovelace: 100_000,
      min_tx_fee_lovelace: 0,
      expires_at: test_expires_at,
      signature: test_royalty_distinct_sig,
    },
    test_seed_ref(),
    tx,
  )
}

test record_shipment_with_royalty_rejects_missing_treasury_donation() fail {
  let d0 = base_datum()
  let d1 =
    PrinterDatum {
      ..d0,
      jobs_completed: 1,
      attestation_nonce: 1,
      last_attestation_hash: test_royalty_batch_hash,
    }
  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_bond_input(d0, 502_000_000)],
      outputs: [
        make_bond_output(test_script_addr(), d1, 502_000_000),
        make_tagged_output(test_designer_pkh, 3_000_000, test_seed_ref()),
        make_tagged_output(test_oracle_fee_pkh, 1_000_000, test_seed_ref()),
      ],
      treasury_donation: None,
      validity_range: interval.between(test_now - 60_000, test_now),
    }

  printer_bond.spend(
    test_params(),
    Some(d0),
    RecordShipmentWithRoyalty {
      count: 1,
      batch_hash: test_royalty_batch_hash,
      designer_pkh: test_designer_pkh,
      royalty_lovelace: 3_000_000,
      oracle_fee_pkh: test_oracle_fee_pkh,
      oracle_fee_lovelace: 1_000_000,
      treasury_lovelace: 100_000,
      min_tx_fee_lovelace: 0,
      expires_at: test_expires_at,
      signature: test_royalty_distinct_sig,
    },
    test_seed_ref(),
    tx,
  )
}

test record_shipment_with_royalty_ra_same_recipient_requires_combined_sum() {
  let d0 = base_datum()
  let d1 =
    PrinterDatum {
      ..d0,
      jobs_completed: 1,
      attestation_nonce: 1,
      last_attestation_hash: test_royalty_batch_hash,
    }
  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_bond_input(d0, 502_000_000)],
      outputs: [
        make_bond_output(test_script_addr(), d1, 502_000_000),
        make_tagged_output(test_oracle_fee_pkh, 4_500_000, test_seed_ref()),
      ],
      treasury_donation: Some(100_000),
      validity_range: interval.between(test_now - 60_000, test_now),
    }

  printer_bond.spend(
    test_params(),
    Some(d0),
    RecordShipmentWithRoyalty {
      count: 1,
      batch_hash: test_royalty_batch_hash,
      designer_pkh: test_oracle_fee_pkh,
      royalty_lovelace: 4_000_000,
      oracle_fee_pkh: test_oracle_fee_pkh,
      oracle_fee_lovelace: 500_000,
      treasury_lovelace: 100_000,
      min_tx_fee_lovelace: 0,
      expires_at: test_expires_at,
      signature: test_royalty_ra_same_sig,
    },
    test_seed_ref(),
    tx,
  )
}

test record_shipment_with_royalty_rejects_double_counting_same_recipient() fail {
  let d0 = base_datum()
  let d1 =
    PrinterDatum {
      ..d0,
      jobs_completed: 1,
      attestation_nonce: 1,
      last_attestation_hash: test_royalty_batch_hash,
    }
  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_bond_input(d0, 502_000_000)],
      outputs: [
        make_bond_output(test_script_addr(), d1, 502_000_000),
        // Pays 4.0 ADA instead of 4.5 ADA combined sum - must reject!
        make_tagged_output(test_oracle_fee_pkh, 4_000_000, test_seed_ref()),
      ],
      treasury_donation: Some(100_000),
      validity_range: interval.between(test_now - 60_000, test_now),
    }

  printer_bond.spend(
    test_params(),
    Some(d0),
    RecordShipmentWithRoyalty {
      count: 1,
      batch_hash: test_royalty_batch_hash,
      designer_pkh: test_oracle_fee_pkh,
      royalty_lovelace: 4_000_000,
      oracle_fee_pkh: test_oracle_fee_pkh,
      oracle_fee_lovelace: 500_000,
      treasury_lovelace: 100_000,
      min_tx_fee_lovelace: 0,
      expires_at: test_expires_at,
      signature: test_royalty_ra_same_sig,
    },
    test_seed_ref(),
    tx,
  )
}

test record_shipment_with_royalty_future_low_minutxo_split_020_090() {
  // Future-proof check: 0.20 ADA to Adosia + 0.90 ADA native Treasury donation
  let d0 = base_datum()
  let d1 =
    PrinterDatum {
      ..d0,
      jobs_completed: 1,
      attestation_nonce: 1,
      last_attestation_hash: test_royalty_batch_hash,
    }
  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_bond_input(d0, 502_000_000)],
      outputs: [
        make_bond_output(test_script_addr(), d1, 502_000_000),
        make_tagged_output(test_designer_pkh, 2_000_000, test_seed_ref()),
        make_tagged_output(test_oracle_fee_pkh, 200_000, test_seed_ref()),
      ],
      treasury_donation: Some(900_000),
      validity_range: interval.between(test_now - 60_000, test_now),
    }

  printer_bond.spend(
    test_params(),
    Some(d0),
    RecordShipmentWithRoyalty {
      count: 1,
      batch_hash: test_royalty_batch_hash,
      designer_pkh: test_designer_pkh,
      royalty_lovelace: 2_000_000,
      oracle_fee_pkh: test_oracle_fee_pkh,
      oracle_fee_lovelace: 200_000,
      treasury_lovelace: 900_000,
      min_tx_fee_lovelace: 0,
      expires_at: test_expires_at,
      signature: test_royalty_future_020_090_sig,
    },
    test_seed_ref(),
    tx,
  )
}

test record_shipment_with_royalty_governance_toggle_min_tx_fee_boost() {
  // Governance toggle: 0 ADA Treasury donation, enforce 1.20 ADA L1 tx fee floor (80% SPOs & Stakers)
  let d0 = base_datum()
  let d1 =
    PrinterDatum {
      ..d0,
      jobs_completed: 1,
      attestation_nonce: 1,
      last_attestation_hash: test_royalty_batch_hash,
    }
  let tx =
    Transaction {
      ..transaction.placeholder,
      fee: 1_200_000,
      inputs: [make_bond_input(d0, 502_000_000)],
      outputs: [
        make_bond_output(test_script_addr(), d1, 502_000_000),
        make_tagged_output(test_designer_pkh, 2_000_000, test_seed_ref()),
        make_tagged_output(test_oracle_fee_pkh, 1_000_000, test_seed_ref()),
      ],
      treasury_donation: None,
      validity_range: interval.between(test_now - 60_000, test_now),
    }

  printer_bond.spend(
    test_params(),
    Some(d0),
    RecordShipmentWithRoyalty {
      count: 1,
      batch_hash: test_royalty_batch_hash,
      designer_pkh: test_designer_pkh,
      royalty_lovelace: 2_000_000,
      oracle_fee_pkh: test_oracle_fee_pkh,
      oracle_fee_lovelace: 1_000_000,
      treasury_lovelace: 0,
      min_tx_fee_lovelace: 1_200_000,
      expires_at: test_expires_at,
      signature: test_royalty_fee_boost_sig,
    },
    test_seed_ref(),
    tx,
  )
}

test record_shipment_with_royalty_rejects_short_min_tx_fee_boost() fail {
  let d0 = base_datum()
  let d1 =
    PrinterDatum {
      ..d0,
      jobs_completed: 1,
      attestation_nonce: 1,
      last_attestation_hash: test_royalty_batch_hash,
    }
  let tx =
    Transaction {
      ..transaction.placeholder,
      fee: 300_000,
      inputs: [make_bond_input(d0, 502_000_000)],
      outputs: [
        make_bond_output(test_script_addr(), d1, 502_000_000),
        make_tagged_output(test_designer_pkh, 2_000_000, test_seed_ref()),
        make_tagged_output(test_oracle_fee_pkh, 1_000_000, test_seed_ref()),
      ],
      treasury_donation: None,
      validity_range: interval.between(test_now - 60_000, test_now),
    }

  printer_bond.spend(
    test_params(),
    Some(d0),
    RecordShipmentWithRoyalty {
      count: 1,
      batch_hash: test_royalty_batch_hash,
      designer_pkh: test_designer_pkh,
      royalty_lovelace: 2_000_000,
      oracle_fee_pkh: test_oracle_fee_pkh,
      oracle_fee_lovelace: 1_000_000,
      treasury_lovelace: 0,
      min_tx_fee_lovelace: 1_200_000,
      expires_at: test_expires_at,
      signature: test_royalty_fee_boost_sig,
    },
    test_seed_ref(),
    tx,
  )
}

// ============================================================================
// Security Audit Regression Tests (v2.1 Hardening)
// ============================================================================

test slash_to_reprint_bounty_rejects_zero_treasury_clamp_attack() fail {
  // HIGH-2: Even with a valid oracle signature requesting 500 ADA bounty + 1 lovelace treasury,
  // the validator must reject because treasury share < 40%.
  let d0 = base_datum()
  let d1 =
    PrinterDatum {
      ..d0,
      bond_lovelace: 0,
      jobs_missed: 1,
      attestation_nonce: 1,
      last_attestation_hash: test_reprint_order_hash,
      status: Inactive,
    }
  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_bond_input(d0, 502_000_000)],
      outputs: [
        make_bond_output(test_script_addr(), d1, 2_000_000),
        make_tagged_output(test_backup_pkh, 500_000_000, test_seed_ref()),
      ],
      validity_range: interval.between(test_now - 60_000, test_now),
      treasury_donation: None,
    }

  printer_bond.spend(
    test_params(),
    Some(d0),
    SlashToReprintBounty {
      order_hash: test_reprint_order_hash,
      bounty_lovelace: 500_000_000,
      treasury_lovelace: 1,
      backup_operator_pkh: test_backup_pkh,
      expires_at: test_expires_at,
      signature: test_reprint_zero_treasury_sig,
    },
    test_seed_ref(),
    tx,
  )
}

test slash_to_reprint_bounty_enforces_40pct_treasury_on_full_bond_clamp() {
  // HIGH-2: Requested 300 ADA bounty + 200 ADA treasury against a 200 ADA bond.
  // Clamping MUST preserve >= 40% (80 ADA) for Cardano Treasury and 120 ADA for backup.
  let d0 = PrinterDatum { ..base_datum(), bond_lovelace: 200_000_000 }
  let d1 =
    PrinterDatum {
      ..d0,
      bond_lovelace: 0,
      jobs_missed: 1,
      attestation_nonce: 1,
      last_attestation_hash: test_reprint_order_hash,
      status: Inactive,
    }
  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_bond_input(d0, 202_000_000)],
      outputs: [
        make_bond_output(test_script_addr(), d1, 2_000_000),
        make_tagged_output(test_backup_pkh, 120_000_000, test_seed_ref()),
      ],
      validity_range: interval.between(test_now - 60_000, test_now),
      treasury_donation: Some(80_000_000),
    }

  printer_bond.spend(
    test_params(),
    Some(d0),
    SlashToReprintBounty {
      order_hash: test_reprint_order_hash,
      bounty_lovelace: 300_000_000,
      treasury_lovelace: 200_000_000,
      backup_operator_pkh: test_backup_pkh,
      expires_at: test_expires_at,
      signature: test_reprint_clamp_sig,
    },
    test_seed_ref(),
    tx,
  )
}

test record_shipments_rejects_expired_signature() fail {
  // HIGH-2: Validity range upper bound exceeds signed expires_at.
  let d0 = base_datum()
  let d1 =
    PrinterDatum {
      ..d0,
      jobs_completed: 3,
      attestation_nonce: 1,
      last_attestation_hash: test_batch_hash,
    }
  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_bond_input(d0, 502_000_000)],
      outputs: [make_bond_output(test_script_addr(), d1, 502_000_000)],
      validity_range: interval.between(test_expires_at, test_expires_at + 1_000),
    }

  printer_bond.spend(
    test_params(),
    Some(d0),
    RecordShipments {
      count: 3,
      batch_hash: test_batch_hash,
      expires_at: test_expires_at,
      signature: test_ship_sig,
    },
    test_seed_ref(),
    tx,
  )
}

test record_shipments_rejects_wrong_nft_replay() fail {
  // HIGH-3: Signature bound to a different Ref NFT cannot be replayed on this printer
  // even with the exact same machine_id and nonce.
  let d0 = base_datum()
  let d1 =
    PrinterDatum {
      ..d0,
      jobs_completed: 3,
      attestation_nonce: 1,
      last_attestation_hash: test_batch_hash,
    }
  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_bond_input(d0, 502_000_000)],
      outputs: [make_bond_output(test_script_addr(), d1, 502_000_000)],
      validity_range: interval.between(test_now - 60_000, test_now),
    }

  printer_bond.spend(
    test_params(),
    Some(d0),
    RecordShipments {
      count: 3,
      batch_hash: test_batch_hash,
      expires_at: test_expires_at,
      signature: test_ship_other_ref_sig,
    },
    test_seed_ref(),
    tx,
  )
}

test inactive_after_slash_can_cooldown_and_withdraw_remainder() {
  // MED-1: Operator slashed below 200 ADA minimum (status=Inactive, 150 ADA left)
  // must be able to request cooldown and withdraw their remaining 150 ADA without topping up.
  let now = 1_700_000_000_000
  let unlock = now + 604_800_000
  let d0 =
    PrinterDatum {
      ..base_datum(),
      bond_lovelace: 150_000_000,
      jobs_missed: 1,
      status: Inactive,
    }
  let d1 = PrinterDatum { ..d0, status: Cooldown { unlock_time: unlock } }

  let cooldown_tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_bond_input(d0, 152_000_000)],
      outputs: [make_bond_output(test_script_addr(), d1, 152_000_000)],
      validity_range: interval.between(now - 60_000, now),
      extra_signatories: [test_operator_pkh],
    }

  let cooldown_ok =
    printer_bond.spend(
      test_params(),
      Some(d0),
      RequestCooldown { unlock_time: unlock },
      test_seed_ref(),
      cooldown_tx,
    )

  let d2 = PrinterDatum { ..d1, bond_lovelace: 0, status: Inactive }
  let withdraw_tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_bond_input(d1, 152_000_000)],
      outputs: [
        make_bond_output(test_script_addr(), d2, 2_000_000),
        Output {
          address: address.from_verification_key(test_operator_pkh),
          value: assets.from_lovelace(150_000_000),
          datum: transaction.NoDatum,
          reference_script: None,
        },
      ],
      validity_range: interval.after(unlock + 1_000),
      extra_signatories: [test_operator_pkh],
    }

  let withdraw_ok =
    printer_bond.spend(
      test_params(),
      Some(d1),
      Withdraw,
      test_seed_ref(),
      withdraw_tx,
    )

  cooldown_ok && withdraw_ok
}

test slash_to_reprint_bounty_rejects_untagged_payout() fail {
  // MED-2: Payout output without InlineDatum(own_ref) must be rejected so another
  // validator's payout in the same tx cannot satisfy this bond's bounty output.
  let d0 = base_datum()
  let d1 =
    PrinterDatum {
      ..d0,
      bond_lovelace: 400_000_000,
      jobs_missed: 1,
      attestation_nonce: 1,
      last_attestation_hash: test_reprint_order_hash,
    }
  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_bond_input(d0, 502_000_000)],
      outputs: [
        make_bond_output(test_script_addr(), d1, 402_000_000),
        Output {
          address: address.from_verification_key(test_backup_pkh),
          value: assets.from_lovelace(60_000_000),
          datum: transaction.NoDatum,
          reference_script: None,
        },
      ],
      validity_range: interval.between(test_now - 60_000, test_now),
      treasury_donation: Some(40_000_000),
    }

  printer_bond.spend(
    test_params(),
    Some(d0),
    SlashToReprintBounty {
      order_hash: test_reprint_order_hash,
      bounty_lovelace: 60_000_000,
      treasury_lovelace: 40_000_000,
      backup_operator_pkh: test_backup_pkh,
      expires_at: test_expires_at,
      signature: test_reprint_sig,
    },
    test_seed_ref(),
    tx,
  )
}

test mint_rejects_two_ref_nfts_in_same_bond_output() fail {
  // LOW-1: Mint + TopUp combined tx trying to merge two Ref NFTs into a single
  // bond output must be rejected by `has_exact_single_ref_token`.
  let seed = test_seed_ref()
  let datum = base_datum()
  let extra_ref_name = #"000643b077777777777777777777777777777777777777777777777777777777"
  let minted =
    assets.from_asset(test_policy_id, test_ref_name(), 1)
      |> assets.add(test_policy_id, test_usr_name(), 1)

  let merged_out =
    Output {
      address: test_script_addr(),
      value: make_bond_value(502_000_000)
        |> assets.add(test_policy_id, extra_ref_name, 1),
      datum: InlineDatum(datum),
      reference_script: None,
    }

  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [
        Input {
          output_reference: seed,
          output: Output {
            address: address.from_verification_key(test_operator_pkh),
            value: assets.from_lovelace(600_000_000),
            datum: transaction.NoDatum,
            reference_script: None,
          },
        },
      ],
      outputs: [
        merged_out,
        Output {
          address: address.from_verification_key(test_operator_pkh),
          value: assets.from_lovelace(2_000_000)
            |> assets.add(test_policy_id, test_usr_name(), 1),
          datum: transaction.NoDatum,
          reference_script: None,
        },
      ],
      mint: minted,
      extra_signatories: [test_operator_pkh],
    }

  printer_bond.mint(
    test_params(),
    RegisterPrinter { seed_utxo: seed },
    test_policy_id,
    tx,
  )
}

test slash_rejects_other_script_input_treasury_sharing() fail {
  // H16: Spending a second script input in the same Slash tx must FAIL so two
  // deployments cannot share a single `tx.treasury_donation`.
  let d0 = base_datum()
  let d1 =
    PrinterDatum {
      ..d0,
      bond_lovelace: 450_000_000,
      jobs_missed: 1,
      attestation_nonce: 1,
      last_attestation_hash: test_order_hash,
    }
  let other_script_in =
    Input {
      output_reference: OutputReference {
        transaction_id: #"7777777777777777777777777777777777777777777777777777777777777777",
        output_index: 0,
      },
      output: Output {
        address: Address {
          payment_credential: Script(#"55555555555555555555555555555555555555555555555555555555"),
          stake_credential: None,
        },
        value: assets.from_lovelace(10_000_000),
        datum: transaction.NoDatum,
        reference_script: None,
      },
    }
  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_bond_input(d0, 502_000_000), other_script_in],
      outputs: [make_bond_output(test_script_addr(), d1, 452_000_000)],
      validity_range: interval.between(test_now - 60_000, test_now),
      treasury_donation: Some(50_000_000),
    }
  printer_bond.spend(
    test_params(),
    Some(d0),
    Slash {
      order_hash: test_order_hash,
      slash_lovelace: 50_000_000,
      expires_at: test_expires_at,
      signature: test_slash_sig,
    },
    test_seed_ref(),
    tx,
  )
}

test spend_rejects_foreign_dust_token_on_continuing_bond() fail {
  // M4: Injecting a foreign dust token onto the continuing bond UTxO must FAIL.
  let d0 = base_datum()
  let d1 =
    PrinterDatum {
      ..d0,
      bond_lovelace: 600_000_000,
    }
  let dust_out =
    Output {
      address: test_script_addr(),
      value: make_bond_value(602_000_000)
        |> assets.add(#"99999999999999999999999999999999999999999999999999999999", #"64757374", 1),
      datum: InlineDatum(d1),
      reference_script: None,
    }
  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_bond_input(d0, 502_000_000)],
      outputs: [dust_out],
      extra_signatories: [test_operator_pkh],
    }
  printer_bond.spend(
    test_params(),
    Some(d0),
    TopUp { added_lovelace: 100_000_000 },
    test_seed_ref(),
    tx,
  )
}

test malformed_protocol_stake_key_hash_fails() fail {
  // L11: A non-empty protocol_stake_key_hash with length != 28 must FAIL.
  let bad_params =
    BondParams {
      ..test_params(),
      protocol_stake_key_hash: #"1234",
    }
  let d0 = base_datum()
  let d1 = PrinterDatum { ..d0, bond_lovelace: 600_000_000 }
  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_bond_input(d0, 502_000_000)],
      outputs: [make_bond_output(test_script_addr(), d1, 602_000_000)],
      extra_signatories: [test_operator_pkh],
    }
  printer_bond.spend(
    bad_params,
    Some(d0),
    TopUp { added_lovelace: 100_000_000 },
    test_seed_ref(),
    tx,
  )
}

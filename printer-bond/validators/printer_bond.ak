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
  if bytearray.length(protocol_stake_key_hash) == 28 {
    Some(address.Inline(address.VerificationKey(protocol_stake_key_hash)))
  } else {
    None
  }
}

/// Find the single continuing output back to the exact same script address
/// (preserving Adosia's protocol staking credential) carrying the same (100) Ref NFT.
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
        out.address == own_address && quantity_of(
          out.value,
          own_policy,
          ref_name,
        ) == 1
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

/// Sum total lovelace paid to any address with payment credential `VerificationKey(pkh)`.
fn lovelace_paid_to_pkh(outputs: List<Output>, pkh: VerificationKeyHash) -> Int {
  list.foldl(
    outputs,
    0,
    fn(out, acc) {
      if out.address.payment_credential == VerificationKey(pkh) {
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
          out.address == expected_addr && quantity_of(
            out.value,
            policy_id,
            ref_name,
          ) == 1
        },
      )
    expect [ref_out] = ref_outputs
    let datum = expect_printer_datum(ref_out)

    // 4. Operator must sign registration, lock >= min_bond_lovelace (+ min-UTxO),
    //    and initialize clean reputation counters.
    let valid_initial_state =
      list.has(self.extra_signatories, datum.operator_pkh) && bytearray.length(
        datum.machine_id,
      ) > 0 && bytearray.length(datum.region_code) > 0 && datum.bond_lovelace >= params.min_bond_lovelace && lovelace_of(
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

      RecordShipments { count, batch_hash, signature } -> {
        let next_nonce = datum.attestation_nonce + 1
        let msg =
          shipment_message(datum.machine_id, next_nonce, count, batch_hash)
        let sig_valid =
          verify_ed25519_signature(params.oracle_vkey, msg, signature)

        and {
          (count > 0)?,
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
        signature,
      } -> {
        let next_nonce = datum.attestation_nonce + 1
        let msg =
          shipment_royalty_message(
            datum.machine_id,
            next_nonce,
            count,
            designer_pkh,
            royalty_lovelace,
            oracle_fee_pkh,
            oracle_fee_lovelace,
            batch_hash,
          )
        let sig_valid =
          verify_ed25519_signature(params.oracle_vkey, msg, signature)

        // Prevent double-counting when the design creator and protocol oracle share
        // the same Cardano payment key hash (e.g., official RiverArk RA designs).
        let payouts_ok =
          if designer_pkh == oracle_fee_pkh {
            let needed = royalty_lovelace + oracle_fee_lovelace
            if needed > 0 {
              lovelace_paid_to_pkh(self.outputs, designer_pkh) >= needed
            } else {
              True
            }
          } else {
            let designer_ok =
              if royalty_lovelace > 0 {
                lovelace_paid_to_pkh(self.outputs, designer_pkh) >= royalty_lovelace
              } else {
                True
              }
            let oracle_ok =
              if oracle_fee_lovelace > 0 {
                lovelace_paid_to_pkh(self.outputs, oracle_fee_pkh) >= oracle_fee_lovelace
              } else {
                True
              }
            designer_ok && oracle_ok
          }

        and {
          (count > 0)?,
          (royalty_lovelace >= 0)?,
          (oracle_fee_lovelace >= 0)?,
          (bytearray.length(batch_hash) == 32)?,
          sig_valid?,
          payouts_ok?,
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

      Slash { order_hash, slash_lovelace, signature } -> {
        let next_nonce = datum.attestation_nonce + 1
        let msg =
          slash_message(
            datum.machine_id,
            next_nonce,
            slash_lovelace,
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
          (slash_lovelace > 0)?,
          (datum.bond_lovelace > 0)?,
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
        signature,
      } -> {
        let next_nonce = datum.attestation_nonce + 1
        let msg =
          reprint_bounty_message(
            datum.machine_id,
            next_nonce,
            bounty_lovelace,
            treasury_lovelace,
            backup_operator_pkh,
            order_hash,
          )
        let sig_valid =
          verify_ed25519_signature(params.oracle_vkey, msg, signature)

        // Anti-collusion: Operator A can NEVER collect their own reprint bounty.
        let distinct_backup = backup_operator_pkh != datum.operator_pkh

        // Never slash below the 2 ADA min-UTxO holding the CIP-68 Ref NFT.
        let actual_bounty = math.min(bounty_lovelace, datum.bond_lovelace)
        let actual_treasury =
          math.min(treasury_lovelace, datum.bond_lovelace - actual_bounty)
        let actual_total_slash = actual_bounty + actual_treasury
        let remaining_bond = datum.bond_lovelace - actual_total_slash

        let backup_paid =
          lovelace_paid_to_pkh(self.outputs, backup_operator_pkh)
        let treasury_ok =
          if actual_treasury > 0 {
            when self.treasury_donation is {
              Some(amt) -> amt >= actual_treasury
              None -> False
            }
          } else {
            True
          }

        let expected_status =
          if remaining_bond < params.min_bond_lovelace {
            Inactive
          } else {
            datum.status
          }

        and {
          (bounty_lovelace > 0)?,
          (treasury_lovelace > 0)?,
          (datum.bond_lovelace > 0)?,
          (bytearray.length(order_hash) == 32)?,
          distinct_backup?,
          sig_valid?,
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

        and {
          signed_by_operator?,
          (datum.status == Active)?,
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

const test_batch_hash: ByteArray =
  #"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"

const test_ship_sig: ByteArray =
  #"6516eebb25da6ba30bb43fe1db678dcad9597fbac0feb113a76e303b19a60d5fccea6bb71626ff020a028445c772915357a9bb9995f47429dbe34ad07215f809"

const test_order_hash: ByteArray =
  #"bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"

const test_slash_sig: ByteArray =
  #"c43af230d32e7e2729eb4c4068cd9da650ffbd58db086ae37457d6e4a04601dbeddf9a49f63ab18f3825b94ef8f65f7104ed748a2d9332a07248350fed9c2b07"

const test_backup_pkh: ByteArray =
  #"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"

const test_reprint_order_hash: ByteArray =
  #"cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc"

const test_reprint_sig: ByteArray =
  #"9a25ae37468a5a047485208cf37949fa5ebec8e20f18eadee935f266937c9e63382ffb439194728bf3f2fe0eda0307ad1c046140f599b87fd133941c58c12c08"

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
    }

  printer_bond.spend(
    test_params(),
    Some(d0),
    RecordShipments {
      count: 3,
      batch_hash: test_batch_hash,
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
    }

  printer_bond.spend(
    test_params(),
    Some(d0),
    RecordShipments {
      count: 3,
      batch_hash: test_batch_hash,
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
      treasury_donation: Some(50_000_000),
    }

  printer_bond.spend(
    test_params(),
    Some(d0),
    Slash {
      order_hash: test_order_hash,
      slash_lovelace: 50_000_000,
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
      treasury_donation: None,
    }

  printer_bond.spend(
    test_params(),
    Some(d0),
    Slash {
      order_hash: test_order_hash,
      slash_lovelace: 50_000_000,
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
      treasury_donation: Some(50_000_000),
    }

  printer_bond.spend(
    test_params(),
    Some(d0),
    Slash {
      order_hash: test_order_hash,
      slash_lovelace: 50_000_000,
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
        Output {
          address: address.from_verification_key(test_backup_pkh),
          value: assets.from_lovelace(60_000_000),
          datum: transaction.NoDatum,
          reference_script: None,
        },
      ],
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
        Output {
          address: address.from_verification_key(test_operator_pkh),
          value: assets.from_lovelace(60_000_000),
          datum: transaction.NoDatum,
          reference_script: None,
        },
      ],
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
        Output {
          address: address.from_verification_key(test_backup_pkh),
          value: assets.from_lovelace(60_000_000),
          datum: transaction.NoDatum,
          reference_script: None,
        },
      ],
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
  #"079c33defedfbc0947beaa1cd69c981b19c20bf2958195c0176b83e0cac046dbb26d013ad6a5d810890b7dd6902103f283f1bc1ea6ecfa49962a14b7f1ecfb03"

const test_royalty_ra_same_sig: ByteArray =
  #"99f17129df57a3e576ea38efd1c891a00e7fc6a026b91ce52f0264d2e067fb6d4e8a73cf2cfcff173aa7820901fd2fbc4db0d3d60ed06575b29f7e2e81f63905"

test record_shipment_with_royalty_pays_designer_and_oracle() {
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
        Output {
          address: address.from_verification_key(test_designer_pkh),
          value: assets.from_lovelace(3_000_000),
          datum: transaction.NoDatum,
          reference_script: None,
        },
        Output {
          address: address.from_verification_key(test_oracle_fee_pkh),
          value: assets.from_lovelace(1_000_000),
          datum: transaction.NoDatum,
          reference_script: None,
        },
      ],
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
      oracle_fee_lovelace: 500_000,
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
        Output {
          address: address.from_verification_key(test_designer_pkh),
          value: assets.from_lovelace(2_000_000),
          datum: transaction.NoDatum,
          reference_script: None,
        },
        Output {
          address: address.from_verification_key(test_oracle_fee_pkh),
          value: assets.from_lovelace(1_000_000),
          datum: transaction.NoDatum,
          reference_script: None,
        },
      ],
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
      oracle_fee_lovelace: 500_000,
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
        Output {
          address: address.from_verification_key(test_oracle_fee_pkh),
          value: assets.from_lovelace(4_500_000),
          datum: transaction.NoDatum,
          reference_script: None,
        },
      ],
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
        Output {
          address: address.from_verification_key(test_oracle_fee_pkh),
          value: assets.from_lovelace(4_000_000),
          datum: transaction.NoDatum,
          reference_script: None,
        },
      ],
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
      signature: test_royalty_ra_same_sig,
    },
    test_seed_ref(),
    tx,
  )
}

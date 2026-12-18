use aiken/collection/list
use aiken/crypto.{VerificationKey, VerificationKeyHash, verify_ed25519_signature}
use aiken/primitive/bytearray
use cardano/address.{Address, Script, VerificationKey as VkCred}
use cardano/assets.{lovelace_of}
use cardano/transaction.{
  InlineDatum, Input, NoDatum, Output, OutputReference, Transaction, find_input,
}

/// Parameters compiled into the Adosia Test-Print Bounty Pool validator.
///
/// Works identically on Preprod Testnet and Cardano Mainnet:
/// 1. Sponsors / Adosia deposit ADA into the pool UTxO (`FundPool`).
/// 2. Makers print catalog designs, submit photo evidence (`evidence_hash`),
///    and receive an Ed25519-signed voucher from the Adosia verification oracle.
/// 3. Makers claim ADA directly from the pool (`ClaimTestPrintBounty`) to their
///    own wallet or toward their Operator Account Bond.
/// 4. Sponsors can withdraw unspent ADA at any time (`WithdrawPool`).
pub type PoolParams {
  /// 32-byte Ed25519 public key of the Adosia test-print verification oracle.
  oracle_vkey: VerificationKey,
  /// Payment key hash of the sponsor / pool administrator authorized to withdraw.
  sponsor_pkh: VerificationKeyHash,
}

pub type PoolDatum {
  /// Monotonically increasing claim nonce preventing voucher replay.
  claim_nonce: Int,
  /// Total lovelace paid out across all verified test-print claims.
  total_claimed_lovelace: Int,
  /// Total number of verified test-print claims paid.
  claims_paid: Int,
}

pub type PoolRedeemer {
  /// Anyone may top up the pool UTxO with additional ADA.
  FundPool { added_lovelace: Int }
  /// Maker claims an oracle-verified test-print bounty directly in ADA.
  ClaimTestPrintBounty {
    operator_pkh: VerificationKeyHash,
    reward_lovelace: Int,
    evidence_hash: ByteArray,
    signature: ByteArray,
  }
  /// Sponsor reclaims unspent pool funds (requires sponsor signature).
  WithdrawPool
}

fn int_to_u64_be(n: Int) -> ByteArray {
  bytearray.from_int_big_endian(n, 8)
}

/// Canonical domain-separated message signed by the oracle (matches Python `sign_test_print_claim`).
pub fn test_print_claim_message(
  operator_pkh: VerificationKeyHash,
  claim_nonce: Int,
  reward_lovelace: Int,
  evidence_hash: ByteArray,
) -> ByteArray {
  #"544553545f5052494e545f434c41494d7c"
    |> bytearray.concat(operator_pkh)
    |> bytearray.concat(#"7c")
    |> bytearray.concat(int_to_u64_be(claim_nonce))
    |> bytearray.concat(#"7c")
    |> bytearray.concat(int_to_u64_be(reward_lovelace))
    |> bytearray.concat(#"7c")
    |> bytearray.concat(evidence_hash)
}

fn lovelace_paid_to_pkh(outputs: List<Output>, pkh: VerificationKeyHash) -> Int {
  list.foldl(
    outputs,
    0,
    fn(out, acc) {
      if out.address.payment_credential == VkCred(pkh) {
        acc + lovelace_of(out.value)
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
    let in_lovelace = lovelace_of(own_input.output.value)

    when redeemer is {
      FundPool { added_lovelace } -> {
        let cont = find_continuing_pool_output(tx.outputs, own_address)
        expect InlineDatum(raw) = cont.datum
        expect out_datum: PoolDatum = raw
        and {
          added_lovelace > 0,
          lovelace_of(cont.value) >= in_lovelace + added_lovelace,
          out_datum == datum,
        }
      }

      ClaimTestPrintBounty {
        operator_pkh,
        reward_lovelace,
        evidence_hash,
        signature,
      } -> {
        let msg =
          test_print_claim_message(
            operator_pkh,
            datum.claim_nonce,
            reward_lovelace,
            evidence_hash,
          )
        let sig_ok =
          verify_ed25519_signature(params.oracle_vkey, msg, signature)
        let paid_ok =
          lovelace_paid_to_pkh(tx.outputs, operator_pkh) >= reward_lovelace
        let remaining = in_lovelace - reward_lovelace
        let cont_ok =
          if remaining >= 2_000_000 {
            let cont = find_continuing_pool_output(tx.outputs, own_address)
            expect InlineDatum(raw) = cont.datum
            expect out_datum: PoolDatum = raw
            and {
              lovelace_of(cont.value) >= remaining,
              out_datum.claim_nonce == datum.claim_nonce + 1,
              out_datum.total_claimed_lovelace == datum.total_claimed_lovelace + reward_lovelace,
              out_datum.claims_paid == datum.claims_paid + 1,
            }
          } else {
            True
          }
        and {
          reward_lovelace > 0,
          in_lovelace >= reward_lovelace,
          bytearray.length(evidence_hash) == 32,
          sig_ok,
          paid_ok,
          cont_ok,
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
// Unit Tests (Cross-Language Ed25519 Parity with Space Fab Python Oracle)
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

const pool_test_claim_sig: ByteArray =
  #"18985edb6a9d298795f488d062f22d66fb84f34fd0888a1a04e1c3f8b1c5d6ebd526184ff9e423b2b740901a887d880f13db624ca143b1a32231512ec579750a"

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

fn pool_base_datum() -> PoolDatum {
  PoolDatum { claim_nonce: 0, total_claimed_lovelace: 0, claims_paid: 0 }
}

fn make_pool_input(datum: PoolDatum, lovelace: Int) -> Input {
  Input {
    output_reference: pool_test_ref(),
    output: Output {
      address: pool_test_addr(),
      value: assets.from_lovelace(lovelace),
      datum: InlineDatum(datum),
      reference_script: None,
    },
  }
}

fn make_pool_output(datum: PoolDatum, lovelace: Int) -> Output {
  Output {
    address: pool_test_addr(),
    value: assets.from_lovelace(lovelace),
    datum: InlineDatum(datum),
    reference_script: None,
  }
}

test fund_pool_increases_balance_and_preserves_datum() {
  let datum = pool_base_datum()
  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_pool_input(datum, 100_000_000)],
      outputs: [make_pool_output(datum, 150_000_000)],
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
  let tampered = PoolDatum { claim_nonce: 1, total_claimed_lovelace: 0, claims_paid: 0 }
  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_pool_input(datum, 100_000_000)],
      outputs: [make_pool_output(tampered, 150_000_000)],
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
  let next_datum =
    PoolDatum {
      claim_nonce: 1,
      total_claimed_lovelace: 5_000_000,
      claims_paid: 1,
    }
  let op_out =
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
      outputs: [make_pool_output(next_datum, 95_000_000), op_out],
    }
  test_print_pool.spend(
    pool_test_params(),
    Some(datum),
    ClaimTestPrintBounty {
      operator_pkh: pool_test_operator_pkh,
      reward_lovelace: 5_000_000,
      evidence_hash: pool_test_evidence_hash,
      signature: pool_test_claim_sig,
    },
    pool_test_ref(),
    tx,
  )
}

test claim_bounty_rejects_forged_signature() fail {
  let datum = pool_base_datum()
  let next_datum =
    PoolDatum {
      claim_nonce: 1,
      total_claimed_lovelace: 5_000_000,
      claims_paid: 1,
    }
  let op_out =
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
      outputs: [make_pool_output(next_datum, 95_000_000), op_out],
    }
  test_print_pool.spend(
    pool_test_params(),
    Some(datum),
    ClaimTestPrintBounty {
      operator_pkh: pool_test_operator_pkh,
      reward_lovelace: 5_000_000,
      evidence_hash: pool_test_evidence_hash,
      signature: #"00000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000",
    },
    pool_test_ref(),
    tx,
  )
}

test claim_bounty_rejects_underpaid_operator() fail {
  let datum = pool_base_datum()
  let next_datum =
    PoolDatum {
      claim_nonce: 1,
      total_claimed_lovelace: 5_000_000,
      claims_paid: 1,
    }
  let op_out =
    Output {
      address: address.from_verification_key(pool_test_operator_pkh),
      value: assets.from_lovelace(2_000_000),
      datum: NoDatum,
      reference_script: None,
    }
  let tx =
    Transaction {
      ..transaction.placeholder,
      inputs: [make_pool_input(datum, 100_000_000)],
      outputs: [make_pool_output(next_datum, 95_000_000), op_out],
    }
  test_print_pool.spend(
    pool_test_params(),
    Some(datum),
    ClaimTestPrintBounty {
      operator_pkh: pool_test_operator_pkh,
      reward_lovelace: 5_000_000,
      evidence_hash: pool_test_evidence_hash,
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

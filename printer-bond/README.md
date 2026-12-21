# Adosia Printer Bond & CIP-68 Reputation Contract (Aiken / Plutus V3)

> Open-source contribution to **Adosia** by `@adosiawolf` on behalf of **RiverArk Systems, Inc.** (MIT License).

## Why This Architecture Exists

Adosia v1's Plutus V1 contracts (`space-printer/`) proved that decentralized 3D printing works on Cardano, but pushing multi-sig eUTXO transaction signing, datum hashes, and ADA wallets onto everyday buyers created too much UX friction.

Adosia v2 separates **payments** from **trust**:

| Layer | Rail | Purpose |
|---|---|---|
| **Buyer checkout & settlement** | **Stripe Connect + riverArk (Verified Cash App & Bitcoin)** | Zero crypto UX friction. Buyers pay dollars via Card, Apple Pay, Verified Cash App, or Bitcoin; USD settles directly and non-custodially to the 3D printer operator's connected account. |
| **Operator trust & reputation** | **Cardano (this Aiken contract)** | 3D printer operators lock a **non-custodial ADA bond** at the Plutus V3 script payment credential paired with Adosia's protocol staking credential (`protocol_stake_key_hash`, delegating staking & Conway governance to Adosia's stake pool and dReps) alongside a portable **CIP-68 Reputation NFT**. |

### Compliance Boundary (Zero Custody, Zero MTLs)

- **No cross-asset swaps:** Buyer payments settle directly to the operator's own payment account (Stripe / riverArk / Strike); Adosia is pure non-custodial software.
- **No pooled refund treasury:** Slashed ADA from a missed shipping deadline is donated natively into the **Cardano Protocol Treasury** using Conway-era Plutus V3 `tx.treasury_donation` (CIP-1694) - zero wallet address, zero private keys, zero custody, zero MTLs.
- **Split payment & staking credentials:** Every bond UTxO locks principal under the Plutus V3 script hash (`payment_credential = Script(policy_id)`) while delegating staking yield to `params.protocol_stake_key_hash` (`stake_credential = VerificationKey(protocol_stake_key_hash)`). Principal remains 100% refundable to the operator after cooldown.

---

## Contract Lifecycle (`validators/printer_bond.ak` & `validators/test_print_pool.ak`)

One multi-purpose Plutus V3 validator (`mint` + `spend`) manages both the CIP-68 identity pair and the ADA bond:

1. **`RegisterPrinter` (`mint`)**
   - Consumes a unique `seed_utxo` to derive globally unique 32-byte CIP-68 asset names:
     - `(100)` Reference NFT -> locked at this script address (paired with `params.protocol_stake_key_hash`) with inline `PrinterDatum`, `>= bond_lovelace + 2 ADA`, and **exactly one policy token** on the bond output.
     - `(222)` User NFT -> minted to the operator's wallet as portable identity.
   - Enforces field bounds (`operator_pkh == 28B`, `1..64B` `machine_id`/`region_code`, empty initial `last_attestation_hash`).

2. **`TopUp { added_lovelace }` (`spend`)**
   - Operator adds ADA to increase their active USD order capacity (and reactivates from `Inactive` / `Cooldown` once `bond_lovelace >= min_bond_lovelace`).

3. **`RecordShipments` / `RecordShipmentWithRoyalty` (`spend`)**
   - Verifies an expiring v2 domain-separated Ed25519 oracle attestation (`verify_ed25519_signature`, bound to `policy_id`, `ref_name`, `machine_id`, monotonic `attestation_nonce`, and `expires_at`).
   - `RecordShipmentWithRoyalty` enforces atomic P2P designer royalty + protocol oracle fee payouts tagged with `InlineDatum(own_ref)` to prevent cross-validator double-satisfaction.

4. **`Slash` / `SlashToReprintBounty` (`spend`)**
   - Triggered when a paid order misses its carrier shipping deadline.
   - `Slash` donates 100% of `actual_slash` natively to the Cardano Protocol Treasury (`tx.treasury_donation`).
   - `SlashToReprintBounty` pays a distinct backup operator (output tagged with `InlineDatum(own_ref)`) while enforcing a **>= 40% Cardano Treasury share** (`treasury * 3 >= bounty * 2`, preserved proportionally even on full-bond clamping) so collusion is strictly unprofitable.

5. **`RequestCooldown { unlock_time }` -> `Withdraw` (`spend`)**
   - Operator enters `Cooldown` from **either `Active` or `Inactive`** (so any post-slash remainder below `min_bond_lovelace` can always exit cleanly) for `params.cooldown_ms` (7 days).
   - After `unlock_time`, `Withdraw` returns 100% of `bond_lovelace` to the operator while leaving the `(100)` Reference NFT + 2 ADA min-UTxO intact - **preserving their portable CIP-68 reputation history forever**.

6. **`test_print_pool.ak` (`FundPool`, `ClaimBounty`, `WithdrawPool`)**
   - Sponsor-funded test-print bounty pool allowing at most one pool input per transaction (blocking multi-UTxO drain), requiring `InlineDatum(own_ref)`-tagged operator payouts, and verifying expiring v2 Ed25519 vouchers bound to `script_hash` + `own_ref`.

---

## Deterministic Ed25519 Attestation Wire Format (v2)

Both the on-chain validators (`lib/printer_bond/types.ak`, `validators/test_print_pool.ak`) and the off-chain shipping oracle (`../riverark-space-fab/spacefab/cardano_bond.py`) sign and verify the exact same domain-separated byte sequences:

- **Shipment:** `"ADOSIA:SHIP:v2|" || policy_id_28b || "|" || ref_name_32b || "|" || machine_id || "|" || be64(nonce) || "|" || be64(count) || "|" || be64(expires_at) || "|" || batch_hash_32b`
- **Shipment + Royalty:** `"ADOSIA:SHIP_ROY:v2|" || policy_id_28b || "|" || ref_name_32b || "|" || machine_id || "|" || be64(nonce) || "|" || be64(count) || "|" || designer_pkh_28b || "|" || be64(royalty) || "|" || oracle_fee_pkh_28b || "|" || be64(oracle_fee) || "|" || be64(expires_at) || "|" || batch_hash_32b`
- **Slash:** `"ADOSIA:SLASH:v2|" || policy_id_28b || "|" || ref_name_32b || "|" || machine_id || "|" || be64(nonce) || "|" || be64(slash_lovelace) || "|" || be64(expires_at) || "|" || order_hash_32b`
- **Reprint Bounty:** `"ADOSIA:REPRINT:v2|" || policy_id_28b || "|" || ref_name_32b || "|" || machine_id || "|" || be64(nonce) || "|" || be64(bounty) || "|" || be64(treasury) || "|" || backup_pkh_28b || "|" || be64(expires_at) || "|" || order_hash_32b`
- **Test-Print Pool Claim:** `"ADOSIA:TESTPRINT:v2|" || script_hash_28b || "|" || utxo_tx_hash_32b || "|" || be64(utxo_idx) || "|" || operator_pkh_28b || "|" || be64(reward) || "|" || be64(expires_at) || "|" || evidence_hash_32b`

Unit tests in `validators/printer_bond.ak`, `validators/test_print_pool.ak`, and `../riverark-space-fab/tests/test_spacefab.py` verify real Ed25519 signatures generated by Python's `cryptography` library (38/38 Aiken checks passing).

## Build & Test

```bash
cd printer-bond
aiken check
aiken build
```

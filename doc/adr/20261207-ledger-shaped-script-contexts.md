# Ledger-shaped script contexts

- Status: accepted
- Date: 2026-12-07
- Tags: tests, scenarios

Technical Story: [#271](https://github.com/IntersectMBO/UPLC-CAPE/issues/271), [#273](https://github.com/IntersectMBO/UPLC-CAPE/issues/273)

## Context and Problem Statement

Under the [previous decision](20261113-script-contexts-for-scripts-with-several-purposes.md), the order of fixture patches could change which input a validator saw first. A spending context could also point to an input absent from the transaction. Both affect what a benchmark measures.

## Considered Options

- Require each scenario to supply inputs, signatories and redeemers in ledger order and check its spending reference.
- Enforce these rules in the shared builder for every scenario.

## Decision Outcome

The shared builder enforces the rules for existing and new fixtures.

Inputs are sorted by transaction reference, signatories are sorted and deduplicated, and outputs follow patch order. Duplicate input references and duplicate explicit redeemer purposes are fixture errors. A spending run designates one input at a script payment credential. A rewarding redeemer requires a script credential. The transaction redeemers follow ledger order and include the running purpose with its current redeemer.

The spending baseline uses a positive fee and 28-byte credential placeholders. Address hash references resolve to the bytes they name, while literal address hashes retain their ASCII encoding. Correcting the HTLC and linear vesting contexts changes their benchmark measurements. Scenarios still check value conservation, consistency with mint and withdrawals, and redeemers for other script runs.

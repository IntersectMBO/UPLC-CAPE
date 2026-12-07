# Ledger-shaped script contexts

- Status: accepted
- Date: 2026-12-07
- Supersedes the ordering and baseline defaults in [Script Contexts for Scripts with Several Purposes](20261113-script-contexts-for-scripts-with-several-purposes.md).

## Decision

Inputs are sorted by transaction reference, signatories are sorted and deduplicated, and outputs follow patch order. Duplicate input references and duplicate explicit redeemer purposes are fixture errors. A spending run designates one input at a script payment credential. The transaction redeemers follow ledger order and include the running purpose with its current redeemer.

The spending baseline uses a positive fee and 28-byte credential placeholders. Address hash references resolve to the bytes they name, while literal address hashes retain their ASCII encoding. Correcting the HTLC and linear vesting contexts changes their benchmark measurements. Scenarios still check value conservation, consistency with mint and withdrawals, and redeemers for other script runs.

[Issue #271](https://github.com/IntersectMBO/UPLC-CAPE/issues/271) and [issue #273](https://github.com/IntersectMBO/UPLC-CAPE/issues/273)

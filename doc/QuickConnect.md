# Quick Connect for SKYGRID Protocol (skygrid-protocol.net)

The SKYGRID Emergency Data On-Ramp has an optional local startup check.
Run it separately from the Haskell node. Keep `userDbPath` set to `testUser.db`
in the test configuration. No background service or startup hook is installed.

## Check the shipped configuration

Use Python 3.12 with SQLite and the Python `cryptography` package with Ed25519
support. Run these commands from the repository root.

```sh
python3 -B -m unittest discover -s tests -p test_quick_connect.py -v
python3 quick_connect.py connect
```

The second command returns **HOLD** (exit 2). The checked-in
[policy](../config/quick-connect.ch) contains no approved feeds, sender or
receiver keys, or exchange providers. Tests create temporary keys, aliases and
invented measurements in an isolated directory. They grant no live authority.

## Review a local channel

1. Keep the repository policy and the user's private state directory under
   operator control. Use a reviewed, local working copy to pin approved logical
   feed aliases and distinct sender and receiver public keys. Each role has
   `{"id":"party-alias","ed25519":"<64 lowercase hex characters>"}`. Confirm
   that separate parties control the keys. Remove a revoked key from the
   trusted configuration immediately. Never put private keys or device IDs here.
2. Initialize the local replay database **once** using
   `python3 quick_connect.py init-ledger`. It refuses to overwrite an existing
   file. Keep the same user, home directory, trusted clock and ledger. This
   ledger protects one installation. It cannot detect rollback or reuse on a
   different machine.
3. A consented local collector supplies a private JSON snapshot named
   `~/.local/state/skygrid-quick-connect/latest.ch` or a local `--input` file
   ending in `.ch`. This program never scans, pairs or uploads observations.
   Keep raw measurements on the collecting device. The collector must supply
   fresh emergency status, health and operator consent. The program checks
   these claims and timestamps but cannot independently measure them.
4. Use `challenge` to display the proposed feed and digest. Each party must
   review the exact request and policy in its trusted local context before
   acknowledging it. Do not approve an unexplained digest. Supply both
   role-bound acknowledgments in the same envelope, then run `connect` with
   the identical purpose. No signing keys are accepted by this CLI.

```sh
python3 quick_connect.py challenge --consent-for feed_switch_preview
python3 quick_connect.py connect --consent-for feed_switch_preview
```

The first operation reports `AWAITING_ACKS` and consumes nothing.
The second consumes a valid nonce once, including a verified request for a
blocked token preview. `PREVIEW_ONLY` is a recommendation. Gate 9, exchange
execution, wallet signing, broadcast, device activation and network switching
remain disabled, even with two verified acknowledgments. Never use exit 0 as
permission to execute. Exit 2 indicates a hold or invalid arguments.

## Local .ch envelope

This is a local JSON profile, separate from Aura-Core's synthetic XML lab.
The example below deliberately has expired timestamps and no signatures.
Use a new random 16-byte nonce encoded as lowercase hex for each request.
All timestamps are integer Unix milliseconds. Unknown and duplicate fields
are rejected. Files must be regular, at most 64 KiB and not symlinks.

```json
{
  "request": {
    "schema": "skygrid.quick-connect.v1",
    "nonce": "0123456789abcdef0123456789abcdef",
    "purpose": "feed_switch_preview",
    "intent": null,
    "issued_ms": 1700000002000,
    "expires_ms": 1700000027000,
    "consent_for": "feed_switch_preview",
    "consent_ms": 1700000000000,
    "emergency": false,
    "emergency_ms": 1700000001000,
    "active_feed": "west",
    "feeds": [
      {"alias":"west","rssi_dbm":-72,"sampled_ms":1700000001500,"healthy":true},
      {"alias":"east","rssi_dbm":-47,"sampled_ms":1700000001600,"healthy":true}
    ]
  },
  "acks": {}
}
```

Consent lasts under 30 seconds and must match the CLI purpose. Emergency
status must be explicitly false and under 60 seconds old. The exchange window
is at most 120 seconds. The earliest deadline wins. Only healthy, approved
feeds sampled after consent and no later than issuance are eligible. RSSI
must be an integer from -127 to 20 dBm. The strongest eligible signal wins.
A tie favors the current feed, then alphabetical order. The active feed may
be null. Supply at most 128 distinct aliases. Use short logical aliases with
lowercase letters, digits, underscores and hyphens, starting with a letter.

For `token_swap_preview`, use that purpose in all three places and supply an
intent such as `{"network":"eip155:8453","provider":"fixture-only","asset_in":"test-a","asset_out":"test-b","amount_in_units":"1"}`.
The amount is a positive base-unit string. This binds the exact intent to
the preview. The local snapshot of
[Aura-Core policy](https://github.com/MVPuknowme/Aura-core/blob/86d5f3a84e011fc63634d40138f8edf466f2b29e/config/pnpk-exchange-preflight.v1.json)
permits the Base network and lists zero providers. The hash is the canonical
policy hash emitted by that revision's evaluator. It is a static snapshot.
Provider or policy changes require separate review. The swap always returns
`HOLD` here. There is no price request, live quote or transaction.

## Binding and replay

`challenge()` hashes the domain, full request, trusted policy and selected
alias with SHA-256. Canonical JSON uses sorted keys, ASCII and compact
separators. Each signer signs the bytes returned by
`message(exchange_sha256, role)` using Ed25519. The ACK domain is
`skygrid.quick-connect.v1/ack`. The role is `sender` or `receiver`, and
the decision is `ACK`. The `acks` object maps each role to its 128-character
lowercase hexadecimal signature. See [the executable fixture](../tests/test_quick_connect.py).
The CLI rechecks freshness inside a SQLite write transaction. The ledger
saves only the nonce and exchange digest. Keep local previews private.

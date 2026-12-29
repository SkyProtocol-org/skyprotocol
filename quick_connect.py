"""Opt-in, local Quick Connect preflight. No network, wallet or device actions."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import sqlite3
import sys
import time
from contextlib import closing

POLICY = Path(__file__).resolve().parent / "config" / "quick-connect.ch"
STATE = Path.home() / ".local" / "state" / "skygrid-quick-connect"
LEDGER = STATE / "used.sqlite3"
ROLES = ("sender", "receiver")
DOMAIN = "skygrid.quick-connect.v1"
POLICY_HASH = "sha256:7a8dcf8b466caff0873e311d894073f7c27a6ca2c9f6a521f715b6bf4c36607e"
LIMIT = 65536


class Hold(ValueError):
    pass


def require(condition, code):
    if not condition:
        raise Hold(code)


def exact(obj, names):
    require(type(obj) is dict and set(obj) == set(names.split()), "INVALID_FIELDS")


def unique(pairs):
    value = dict(pairs)
    require(len(value) == len(pairs), "DUPLICATE_FIELD")
    return value


def read_json(path):
    require(path.is_file() and not path.is_symlink(), "INPUT_UNAVAILABLE")
    with path.open("rb") as stream:
        raw = stream.read(LIMIT + 1)
    require(0 < len(raw) <= LIMIT, "INPUT_SIZE")
    return json.loads(raw.decode("utf-8"), object_pairs_hook=unique)


def canonical(value):
    return json.dumps(value, sort_keys=True, separators=(",", ":"), allow_nan=False).encode()


def digest(value):
    return hashlib.sha256(canonical(value)).hexdigest()


def now_ms():
    return time.time_ns() // 1_000_000


def label(value):
    return isinstance(value, str) and re.fullmatch("[a-z][a-z0-9_-]{0,31}", value)


def hex_string(value, size):
    return isinstance(value, str) and re.fullmatch(f"[0-9a-f]{{{size}}}", value)


def check_policy(policy):
    exact(policy, "schema service mode fail_closed u approved_feeds sender receiver exchange")
    require(policy["schema"] == "skygrid.quick-connect.policy.v1"
            and policy["service"] == "SKYGRID Emergency Data On-Ramp"
            and policy["mode"] == "controlled_pilot" and policy["fail_closed"] is True
            and type(policy["u"]) is int and policy["u"] == 2, "POLICY_INVALID")
    # A review is required if Aura-Core ever changes its exchange policy.
    require(policy["exchange"] == {"network": "eip155:8453", "approved_providers": [],
                                   "policy_hash": POLICY_HASH}, "EXCHANGE_POLICY_MISMATCH")
    feeds = policy["approved_feeds"]
    require(type(feeds) is list and len(feeds) <= 128 and all(map(label, feeds))
            and len(set(feeds)) == len(feeds), "INVALID_FEED_POLICY")
    require(feeds, "NO_APPROVED_FEEDS")
    for role in ROLES:
        party = policy[role]
        require(party is not None, "PARTIES_NOT_PINNED")
        exact(party, "id ed25519")
        require(label(party["id"]) and hex_string(party["ed25519"], 64), "INVALID_PIN")
    for field in ("id", "ed25519"):
        require(policy["sender"][field] != policy["receiver"][field], "PARTIES_NOT_DISTINCT")


def check_intent(request):
    intent = request["intent"]
    if request["purpose"] == "feed_switch_preview":
        require(intent is None, "UNEXPECTED_INTENT")
        return
    require(request["purpose"] == "token_swap_preview", "PURPOSE")
    exact(intent, "network provider asset_in asset_out amount_in_units")
    require(intent["network"] == "eip155:8453" and label(intent["provider"]),
            "UNSUPPORTED_ROUTE")
    require(label(intent["asset_in"]) and label(intent["asset_out"])
            and intent["asset_in"] != intent["asset_out"]
            and isinstance(intent["amount_in_units"], str)
            and re.fullmatch("[1-9][0-9]{0,76}", intent["amount_in_units"]), "INVALID_ASSETS")


def select_feed(request, policy, now):
    exact(request, "schema nonce issued_ms expires_ms consent_ms emergency emergency_ms "
                   "active_feed feeds purpose intent consent_for")
    require(request["schema"] == DOMAIN and hex_string(request["nonce"], 32), "INVALID_EXCHANGE")
    check_intent(request)
    require(request["consent_for"] == request["purpose"], "CONSENT_SCOPE")
    issued, expires = request["issued_ms"], request["expires_ms"]
    require(type(issued) is int and type(expires) is int
            and 0 < issued <= now < expires <= issued + 120_000, "OUTSIDE_WINDOW")
    consent = request["consent_ms"]
    require(type(consent) is int and 0 < consent <= issued and now - consent < 30_000,
            "CONSENT_REQUIRED")
    emergency = request["emergency_ms"]
    require(request["emergency"] is False and type(emergency) is int
            and 0 < emergency <= issued and now - emergency < 60_000, "EMERGENCY_PRIORITY")
    active = request["active_feed"]
    approved = policy["approved_feeds"]
    require(active is None or active in approved, "UNKNOWN_ACTIVE_FEED")
    feeds = request["feeds"]
    require(type(feeds) is list and 1 <= len(feeds) <= 128, "INVALID_FEEDS")
    eligible, seen = [], set()
    for item in feeds:
        exact(item, "alias rssi_dbm sampled_ms healthy")
        alias, rssi, at = item["alias"], item["rssi_dbm"], item["sampled_ms"]
        require(label(alias) and alias not in seen, "INVALID_ALIAS")
        seen.add(alias)
        require(type(rssi) is int and -127 <= rssi <= 20 and type(item["healthy"]) is bool
                and type(at) is int and 0 < at <= issued, "INVALID_SAMPLE")
        if (alias in approved and item["healthy"] and consent <= at
                and now - at < 60_000):
            eligible.append((-rssi, alias != active, alias))
    require(eligible, "NO_ELIGIBLE_FEED")
    return min(eligible)[2]


def challenge(request, policy, selected):
    return digest({"domain": DOMAIN, "request": request, "policy": policy, "selected": selected})


def message(exchange, role):
    return canonical({"domain": DOMAIN + "/ack", "role": role, "decision": "ACK",
                      "exchange_sha256": exchange})


def verify_acks(acks, exchange, policy):
    from cryptography.exceptions import InvalidSignature
    from cryptography.hazmat.primitives.asymmetric.ed25519 import Ed25519PublicKey

    require(type(acks) is dict and set(acks) == set(ROLES), "TWO_ACKS_REQUIRED")
    for role in ROLES:
        require(hex_string(acks[role], 128), "INVALID_ACK")
        key = Ed25519PublicKey.from_public_bytes(bytes.fromhex(policy[role]["ed25519"]))
        try:
            key.verify(bytes.fromhex(acks[role]), message(exchange, role))
        except InvalidSignature as exc:
            raise Hold("INVALID_ACK") from exc


def init_ledger(path):
    path.parent.mkdir(mode=0o700, parents=True, exist_ok=True)
    os.close(os.open(path, os.O_WRONLY | os.O_CREAT | os.O_EXCL, 0o600))
    with closing(sqlite3.connect(path)) as db, db:
        db.execute("CREATE TABLE used(nonce TEXT PRIMARY KEY, exchange_hash TEXT UNIQUE)")
        db.execute("PRAGMA user_version=1")


def preflight(envelope, policy, ledger, *, prepare=False):
    check_policy(policy)
    exact(envelope, "request acks")
    request = envelope["request"]
    selected = select_feed(request, policy, now_ms())
    exchange = challenge(request, policy, selected)
    preview = {"selected_feed": selected, "purpose": request["purpose"],
               "active_feed": request["active_feed"], "intent": request["intent"],
               "valid_until_ms": min(request["expires_ms"], request["consent_ms"] + 30_000,
                                     request["emergency_ms"] + 60_000),
               "would_switch": request["active_feed"] is not None and selected != request["active_feed"]}
    if prepare:
        return {"decision": "AWAITING_ACKS", "exchange_sha256": exchange, "preview": preview}
    verify_acks(envelope["acks"], exchange, policy)
    require(ledger.is_file() and not ledger.is_symlink(), "LEDGER_UNAVAILABLE")
    with closing(sqlite3.connect(ledger.resolve().as_uri() + "?mode=rw", uri=True,
                                 timeout=2)) as db, db:
        db.execute("PRAGMA trusted_schema=OFF")
        db.execute("PRAGMA synchronous=FULL")
        db.execute("BEGIN IMMEDIATE")
        require(db.execute("PRAGMA user_version").fetchone() == (1,), "LEDGER_UNAVAILABLE")
        require(select_feed(request, policy, now_ms()) == selected, "FEED_CHANGED")
        try:
            db.execute("INSERT INTO used VALUES (?, ?)", (request["nonce"], exchange))
        except sqlite3.IntegrityError as exc:
            raise Hold("REPLAY") from exc
    result = {"decision": "PREVIEW_ONLY", "exchange_sha256": exchange,
              "verified_acks": 2, "preview": preview}
    if request["purpose"] == "token_swap_preview":
        result.update(decision="HOLD", reason="NO_APPROVED_PROVIDER")
    return result


def main():
    parser = argparse.ArgumentParser(description=__doc__, allow_abbrev=False)
    parser.add_argument("operation", choices=("init-ledger", "challenge", "connect"))
    parser.add_argument("--input", type=Path, default=STATE / "latest.ch")
    parser.add_argument("--consent-for", choices=("feed_switch_preview", "token_swap_preview"),
                        help="local operator approval of this preview only")
    args = parser.parse_args()
    result = {"service": "SKYGRID Emergency Data On-Ramp", "u": 2, "verified_acks": 0,
              "decision": "HOLD", "gate_9": "HOLD", "exchange": "HOLD",
              "exchange_reason": "NO_APPROVED_PROVIDER", "quote_obtained": False,
              "execution_allowed": False,
              "wallet_signing": False, "broadcast": False, "network_switch": False}
    try:
        if args.operation == "init-ledger":
            init_ledger(LEDGER)
            result["decision"] = "LEDGER_INITIALIZED"
        else:
            policy = read_json(POLICY)
            check_policy(policy)
            require(args.input.suffix == ".ch", "CHANNEL_FILE_REQUIRED")
            envelope = read_json(args.input)
            exact(envelope, "request acks")
            require(args.consent_for and type(envelope["request"]) is dict
                    and args.consent_for == envelope["request"].get("purpose"), "CONSENT_REQUIRED")
            result.update(preflight(envelope, policy, LEDGER, prepare=args.operation == "challenge"))
    except Hold as exc:
        result["reason"] = str(exc)
    except FileExistsError:
        result["reason"] = "LEDGER_ALREADY_EXISTS"
    except (ValueError, OSError, RecursionError, sqlite3.Error, ImportError, OverflowError):
        result["reason"] = "INPUT_DEPENDENCY_OR_STATE_ERROR"
    print(json.dumps(result, sort_keys=True))
    return 2 if result["decision"] == "HOLD" else 0


if __name__ == "__main__":
    sys.exit(main())

"""Local protocol tests. Ephemeral keys and invented feeds confer no authority."""
import json
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import patch

from cryptography.hazmat.primitives import serialization
from cryptography.hazmat.primitives.asymmetric.ed25519 import Ed25519PrivateKey

import quick_connect as qc


def fixture(now):
    policy = qc.read_json(qc.POLICY)
    keys = {role: Ed25519PrivateKey.generate() for role in qc.ROLES}
    for role, key in keys.items():
        public = key.public_key().public_bytes(serialization.Encoding.Raw,
                                              serialization.PublicFormat.Raw)
        policy[role] = {"id": "lab-" + role, "ed25519": public.hex()}
    policy["approved_feeds"] = ["west", "east"]
    request = {"schema": qc.DOMAIN, "nonce": "10" * 16, "issued_ms": now,
               "expires_ms": now + 25_000, "consent_ms": now - 2_000,
               "consent_for": "feed_switch_preview", "emergency": False,
               "emergency_ms": now - 500, "active_feed": "west",
               "purpose": "feed_switch_preview", "intent": None,
               "feeds": [
                   {"alias": "west", "rssi_dbm": -72, "sampled_ms": now - 300, "healthy": True},
                   {"alias": "east", "rssi_dbm": -47, "sampled_ms": now - 200, "healthy": True},
                   {"alias": "unknown", "rssi_dbm": -10, "sampled_ms": now, "healthy": True}]}
    return policy, keys, {"request": request, "acks": {}}


def sign_fixture(keys, exchange):
    return {role: key.sign(qc.message(exchange, role)).hex() for role, key in keys.items()}


def swap(request):
    request.update(purpose="token_swap_preview", consent_for="token_swap_preview",
                   intent={"network": "eip155:8453", "provider": "fixture-only",
                           "asset_in": "test-a", "asset_out": "test-b", "amount_in_units": "1"})


class QuickConnect(unittest.TestCase):
    def setUp(self):
        folder = tempfile.TemporaryDirectory()
        self.addCleanup(folder.cleanup)
        self.root = Path(folder.name)
        self.ledger = self.root / "ledger.db"
        qc.init_ledger(self.ledger)
        self.now = qc.now_ms()
        self.policy, self.keys, self.packet = fixture(self.now)
        self.request = self.packet["request"]
        self.feeds = self.request["feeds"]
        self.ack()

    def run_gate(self, prepare=False):
        return qc.preflight(self.packet, self.policy, self.ledger, prepare=prepare)

    def ack(self):
        exchange = self.run_gate(prepare=True)["exchange_sha256"]
        self.packet["acks"] = sign_fixture(self.keys, exchange)

    def reject(self, code):
        with self.assertRaisesRegex(qc.Hold, code):
            self.run_gate()

    def test_strongest_approved_and_redacted(self):
        result = self.run_gate()
        self.assertEqual(result["decision"], "PREVIEW_ONLY")
        self.assertEqual(result["verified_acks"], 2)
        self.assertEqual(result["preview"]["selected_feed"], "east")
        self.assertTrue(result["preview"]["would_switch"])
        for field in ["rssi", "unknown", "signature", self.request["nonce"]]:
            self.assertNotIn(field, json.dumps(result))

    def test_tie_keeps_active(self):
        self.feeds[0]["rssi_dbm"] = -47
        self.ack()
        self.assertFalse(self.run_gate()["preview"]["would_switch"])

    def test_unhealthy_or_pre_consent_ineligible(self):
        self.feeds[1]["healthy"] = False
        self.assertEqual(self.run_gate(prepare=True)["preview"]["selected_feed"], "west")
        self.feeds[0]["sampled_ms"] -= 61_000
        self.reject("NO_ELIGIBLE_FEED")

    def test_invalid_samples(self):
        for value in [True, 1.2, -128, 127, "0", None]:
            with self.subTest(value=value):
                self.feeds[0]["rssi_dbm"] = value
                self.reject("INVALID_SAMPLE")

    def test_unexpected_field(self):
        self.feeds[1]["mac"] = "forbidden"
        self.reject("INVALID_FIELDS")

    def test_duplicate_alias(self):
        self.feeds[1]["alias"] = "west"
        self.reject("INVALID_ALIAS")

    def test_duplicate_json_key(self):
        file = self.root / "duplicate.ch"
        file.write_text('{"u":1,"u":2}')
        with self.assertRaisesRegex(qc.Hold, "DUPLICATE_FIELD"):
            qc.read_json(file)

    def test_oversize(self):
        file = self.root / "large.ch"
        file.write_bytes(b" " * (qc.LIMIT + 1))
        with self.assertRaisesRegex(qc.Hold, "INPUT_SIZE"):
            qc.read_json(file)

    def test_invalid_times(self):
        for key, value, code in [
            ("expires_ms", self.now, "OUTSIDE_WINDOW"),
            ("expires_ms", self.now + 120_001, "OUTSIDE_WINDOW"),
            ("issued_ms", self.now + 5_000, "OUTSIDE_WINDOW"),
            ("emergency_ms", self.now - 60_000, "EMERGENCY_PRIORITY"),
            ("consent_ms", self.now - 30_000, "CONSENT_REQUIRED"),
            ("consent_ms", True, "CONSENT_REQUIRED"),
            ("consent_for", "token_swap_preview", "CONSENT_SCOPE")
        ]:
            with self.subTest(key=key), patch.dict(self.request, {key: value}):
                self.reject(code)

    def test_future_sample(self):
        self.feeds[0]["sampled_ms"] = self.now + 1
        self.reject("INVALID_SAMPLE")

    def test_emergency_active_or_unknown(self):
        for value in [True, None, 0, "false"]:
            self.request["emergency"] = value
            self.reject("EMERGENCY_PRIORITY")

    def test_two_required(self):
        del self.packet["acks"]["receiver"]
        self.reject("TWO_ACKS_REQUIRED")

    def test_distinct_parties_and_keys(self):
        for field in ["id", "ed25519"]:
            with patch.dict(self.policy["receiver"], {field: self.policy["sender"][field]}):
                self.reject("PARTIES_NOT_DISTINCT")

    def test_role_substitution(self):
        self.packet["acks"]["receiver"] = self.packet["acks"]["sender"]
        self.reject("INVALID_ACK")

    def test_ack_binds_samples_and_policy(self):
        self.feeds[1]["rssi_dbm"] += 1
        self.reject("INVALID_ACK")
        self.feeds[1]["rssi_dbm"] -= 1
        self.policy["approved_feeds"].append("south")
        self.reject("INVALID_ACK")

    def test_bad_ack_does_not_consume_nonce(self):
        with patch.dict(self.packet["acks"], {"receiver": "00" * 64}):
            self.reject("INVALID_ACK")
        self.assertEqual(self.run_gate()["verified_acks"], 2)

    def test_replay_and_nonce_reuse(self):
        self.run_gate()
        self.reject("REPLAY")
        self.feeds[1]["rssi_dbm"] -= 1
        self.ack()
        self.reject("REPLAY")

    def test_no_ledger_reset(self):
        with self.assertRaises(FileExistsError):
            qc.init_ledger(self.ledger)
        self.ledger.unlink()
        self.reject("LEDGER_UNAVAILABLE")
        self.assertFalse(self.ledger.exists())

    def test_expiry_at_commit(self):
        with patch.object(qc, "now_ms", side_effect=[self.now, self.now + 25_000]):
            self.reject("OUTSIDE_WINDOW")

    def test_no_provider_override(self):
        self.policy["exchange"]["approved_providers"] = ["fixture-only"]
        self.reject("EXCHANGE_POLICY_MISMATCH")

    def test_swap_hold_even_with_two_acks(self):
        swap(self.request)
        self.ack()
        self.request["intent"]["amount_in_units"] = "2"
        self.reject("INVALID_ACK")
        self.request["intent"]["amount_in_units"] = "1"
        result = self.run_gate()
        self.assertEqual(result["decision"], "HOLD")
        self.assertEqual(result["reason"], "NO_APPROVED_PROVIDER")
        self.assertEqual(result["preview"]["selected_feed"], "east")

    def test_unapproved_network(self):
        swap(self.request)
        self.request["intent"]["network"] = "eip155:84532"
        self.reject("UNSUPPORTED_ROUTE")

    def test_shipped_policy(self):
        self.policy = qc.read_json(qc.POLICY)
        self.reject("NO_APPROVED_FEEDS")

    def test_db_path_regression(self):
        root = qc.POLICY.parents[1]
        paths = [s for s in (root / "config/test-config.yaml").read_text().splitlines()
                 if s.strip().startswith("userDbPath:")]
        self.assertEqual(paths, ['userDbPath: "testUser.db"'])
        self.assertIsInstance(qc.read_json(root / "testUser.db"), list)

    def test_cli_consent_and_replay_across_processes(self):
        script = self.root / "quick_connect.py"
        shutil.copyfile(qc.__file__, script)
        (self.root / "config").mkdir()
        (self.root / "config/quick-connect.ch").write_bytes(qc.canonical(self.policy))
        path = self.root / "input.ch"
        path.write_bytes(qc.canonical(self.packet))

        def call(op, *extra, expected=0):
            process = subprocess.run([sys.executable, str(script), op, "--input", str(path), *extra],
                                     env={"HOME": str(self.root)}, capture_output=True, timeout=5)
            self.assertEqual(process.returncode, expected, process.stderr)
            value = json.loads(process.stdout)
            for key in ["execution_allowed", "wallet_signing", "network_switch", "broadcast",
                        "quote_obtained"]:
                self.assertIs(value[key], False)
            self.assertEqual(value["gate_9"], "HOLD")
            return value

        consent = ["--consent-for", "feed_switch_preview"]
        call("init-ledger")
        self.assertEqual(call("connect", expected=2)["reason"], "CONSENT_REQUIRED")
        self.assertEqual(call("challenge", *consent)["decision"], "AWAITING_ACKS")
        self.assertEqual(call("connect", *consent)["decision"], "PREVIEW_ONLY")
        self.assertEqual(call("connect", *consent, expected=2)["reason"], "REPLAY")


if __name__ == "__main__":
    unittest.main()

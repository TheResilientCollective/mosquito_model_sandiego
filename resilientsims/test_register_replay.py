"""Contract tests for the new named Sims config. No live credentials or API writes."""
import unittest
from copy import deepcopy
from register_replay import payloads, ensure, Client, NAME, CONFIG

class Fake:
    def __init__(self):
        self.items = {}
        self.posts = 0
    def list(self, path):
        return list(self.items.values())
    def call(self, method, path, body=None):
        if method == "POST":
            self.posts += 1
            self.items[1] = {**deepcopy(body), "id": 1}
            return {"id": 1}
        if method == "GET":
            return self.items[1]
        raise AssertionError("write other than create")

class ConfigTests(unittest.TestCase):
    def test_payload_source_and_three_bounded_runs(self):
        sim, cfg, runs = payloads()
        self.assertEqual(sim["name"], NAME)
        self.assertEqual(cfg["name"], CONFIG)
        self.assertEqual(set(runs), {"baseline", "larval", "adult"})
        self.assertTrue(all(p["parameters"]["replay_days"] == 28 for p in runs.values()))
        self.assertTrue(all("output_template" not in p for p in runs.values()))
        self.assertIn("STANDIN", cfg["content"]["traps.csv"]["path"])

    def test_create_once_reuse_and_no_overwrite(self):
        sim, _, _ = payloads()
        fake = Fake()
        path = "/api/v1/simulators/"
        fields = ("name", "version", "code_files", "parameter_schema")
        self.assertEqual(ensure(fake, path, sim, fields)["id"], 1)
        self.assertEqual(ensure(fake, path, sim, fields)["id"], 1)
        self.assertEqual(fake.posts, 1)
        fake.items[1]["version"] = "different"
        with self.assertRaises(RuntimeError):
            ensure(fake, path, sim, fields)
        self.assertEqual(fake.posts, 1)

    def test_requires_https_and_key(self):
        for base, key in [("http://example.com", "key"), ("https://example.com/path", "key"), ("https://example.com", ""), ("https://user:password@example.com", "key")]:
            with self.assertRaises(ValueError):
                Client(base, key)

if __name__ == "__main__":
    unittest.main()

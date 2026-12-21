"""Create/reuse only the named public-input research simulator and configuration.

Run from an authorized operator checkout. No PATCH/DELETE, no automatic POST
retry, no external output bucket, no credentials in arguments or receipts.
The Sims protected flag is NOT an access-control guarantee.
"""
import argparse
import csv
import io
import json
import math
import os
from pathlib import Path
import subprocess
import time
import tomllib
from urllib.parse import urlsplit
from urllib.request import Request, build_opener, HTTPRedirectHandler
from urllib.error import HTTPError, URLError

ROOT = Path(__file__).resolve().parent
PAYLOAD = ROOT / "payloads/deployed"
REF = "release/vector-replay-20261221"
REVISION = "42326aaa993adceecd0bead24c6c2199da2d6a17"
REPO = "https://github.com/TheResilientCollective/mosquito_model_sandiego"
NAME = "LANL Aedes San Diego - Historical Replay R1"
CONFIG = "sd_aedes_replay_2024_v1"
PARTS = ("baseline", "larval", "adult")
EXPECTED_END = {"baseline": -0.208120158652397,
                "larval": -0.299969943221259, "adult": -0.368834863880064}


def read(name):
    return json.loads((PAYLOAD / name).read_text())


def payloads():
    # Check the existing rs-wrap source manifest and deployed payload identity.
    manifest = tomllib.loads((ROOT / "wrap.toml").read_text())
    sim = read("simulator.json")
    cfg = read(f"configuration.{CONFIG}.json")
    assert sim["name"] == manifest["simulator"]["name"] == NAME
    assert sim["version"] == manifest["simulator"]["version"] == "0.2.0"
    assert sim["description"] == manifest["simulator"]["description"]
    assert sim["parameter_schema"] == json.loads((ROOT / "parameter_schema.json").read_text())
    assert sim["execution_command"] == manifest["simulator"]["execution_command"]
    assert cfg["name"] == CONFIG
    assert cfg["description"] == manifest["configurations"][CONFIG]["description"]
    assert set(cfg["content"]) == {"weather.csv", "traps.csv"}
    assert "STANDIN_traps_daystep_only.csv" in cfg["content"]["traps.csv"]["path"]
    assert manifest["git"] == {"repo_url": REPO, "ref": REF}
    for ref in [*sim["code_files"].values(), *cfg["content"].values()]:
        assert ref["type"] == "git_repository" and ref["ref"] == REF and ref["repo_url"] == REPO
    assert set(sim["code_files"]) == set(manifest["code_files"])
    runs = {}
    for part in PARTS:
        p = read(f"run.replay_{part}.json")
        spec = manifest["runs"][f"replay_{part}"]
        assert spec["configuration"] == CONFIG
        assert p == {"config": "<CONFIGURATION_ID>", "parameters": spec["parameters"]}
        runs[part] = p
    return sim, cfg, runs


class NoRedirect(HTTPRedirectHandler):
    def redirect_request(self, *args, **kwargs):
        return None


class Client:
    def __init__(self, base, key):
        u = urlsplit(base)
        if u.scheme != "https" or not u.hostname or u.username or u.password or u.path not in ("", "/") or u.query or u.fragment:
            raise ValueError("EPIMODEL_SIMS_URL must be the approved HTTPS Sims origin")
        if not key:
            raise ValueError("Set EPIMODEL_SIMS_API_KEY on the authorized operator host")
        self.base, self.key = base.rstrip("/"), key

    def call(self, method, path, body=None):
        if not path.startswith("/api/v1/") or path.startswith("//"):
            raise ValueError("unexpected API route")
        request = Request(self.base + path, method=method,
                          data=json.dumps(body).encode() if body is not None else None,
                          headers={"Authorization": "ApiKey " + self.key,
                                   "Accept": "application/json", "Content-Type": "application/json"})
        try:
            with build_opener(NoRedirect()).open(request, timeout=30) as response:
                return json.load(response)
        except (HTTPError, URLError, TimeoutError) as exc:
            status = getattr(exc, "code", "transport failure")
            # Do not echo arbitrary response bodies or repeat a possibly accepted POST.
            raise RuntimeError(f"{method} {path.split('?')[0]}: {status}; reconcile before retrying a write") from None

    def list(self, path):
        result = []
        seen = set()
        while path:
            if path in seen or len(seen) >= 200:
                raise RuntimeError("pagination loop/limit")
            seen.add(path)
            page = self.call("GET", path)
            if isinstance(page, list):
                return result + page
            if not isinstance(page, dict) or not isinstance(page.get("results"), list):
                raise RuntimeError("unexpected list response")
            result.extend(page["results"])
            nxt = page.get("next")
            if nxt is None:
                return result
            if not isinstance(nxt, str):
                raise RuntimeError("invalid next page")
            u = urlsplit(nxt)
            if u.netloc and (u.scheme + "://" + u.netloc != self.base):
                raise RuntimeError("cross-origin pagination refused")
            path = u.path + ("?" + u.query if u.query else "")
        return result


def ensure(client, path, payload, fields):
    same = [r for r in client.list(path) if r.get("name") == payload["name"]]
    if len(same) > 1:
        raise RuntimeError("duplicate names; reconcile manually")
    if same:
        obj = client.call("GET", path + str(same[0]["id"]) + "/")
    else:
        obj = client.call("POST", path, payload)
        obj = client.call("GET", path + str(obj["id"]) + "/")
    if any(obj.get(k) != payload[k] for k in fields):
        raise RuntimeError("registered identity differs from approved payload; refusing update")
    if type(obj.get("id")) is not int or obj["id"] <= 0:
        raise RuntimeError("invalid ID")
    return obj


def wait(client, path, limit=900):
    deadline = time.monotonic() + limit
    while True:
        status = client.call("GET", path).get("task_status")
        if status == "SUCCESS":
            return
        if status in {"FAILURE", "FAILED", "REVOKED"}:
            raise RuntimeError(f"upstream task failed: {status}")
        if time.monotonic() >= deadline:
            raise RuntimeError("upstream task still pending; resume by rerunning, do not duplicate")
        time.sleep(10)


def verify_result(obj, part, config_id, params):
    if obj.get("task_status") != "SUCCESS" or obj.get("config") != config_id or obj.get("protected") is not True:
        raise RuntimeError("run identity/status mismatch")
    summary = obj.get("summary") or {}
    expected = dict(evidence_kind="historical_counterfactual", input_basis="date_only_standin",
                    calibration_verified=False, forecast=False, unit="log_model_population_plus_0.5",
                    first_date="2024-07-01", last_date="2024-07-28", days=28, lifestage="ActMosq")
    if any(summary.get(k) != v for k, v in expected.items()):
        raise RuntimeError("scientific provenance mismatch")
    if any(summary.get("scenario_parameters", {}).get(k) != v for k, v in params.items()):
        raise RuntimeError("scenario echo mismatch")
    f = (obj.get("output_files") or {}).get("mosquito_population.csv") or {}
    if f.get("type") != "text" or not isinstance(f.get("content"), str):
        raise RuntimeError("expected database text CSV absent; inspect authorized run artifact")
    rows = list(csv.DictReader(io.StringIO(f["content"])))
    if len(rows) != 28:
        raise RuntimeError("wrong replay length")
    for i, r in enumerate(rows):
        if r["date"] != f"2024-07-{i+1:02d}" or int(r["daystep"]) != 4566 + i or r["lifestage"] != "ActMosq" or not math.isfinite(float(r["log_population"])):
            raise RuntimeError("invalid result row")
    values = [float(r["log_population"]) for r in rows]
    if not math.isclose(values[-1], EXPECTED_END[part], rel_tol=1e-8, abs_tol=1e-10):
        raise RuntimeError("reference endpoint parity failure")
    return values


def register(client, submit):
    sim, cfg, runs = payloads()
    s = ensure(client, "/api/v1/simulators/", sim,
               ("name", "version", "language", "execution_command", "code_files", "parameter_schema", "package_dependencies", "resource_requirements"))
    base = f"/api/v1/simulators/{s['id']}/"
    print(f"simulator_id={s['id']}", flush=True)
    wait(client, base + "status/")
    c = ensure(client, base + "configurations/", cfg, ("name", "content"))
    if c.get("simulator") != s["id"]:
        raise RuntimeError("configuration belongs to different simulator")
    print(f"configuration_id={c['id']}", flush=True)
    if not submit:
        return
    values = {}
    for part, spec in runs.items():
        params = spec["parameters"]
        same = [r for r in client.list(base + "runs/") if r.get("config") == c["id"] and r.get("parameters") == params and r.get("protected") is True]
        if len(same) > 1:
            raise RuntimeError("duplicate matching runs; reconcile manually")
        run = same[0] if same else client.call("POST", base + "runs/",
                  {"config": c["id"], "parameters": params, "protected": True})
        rid = run["id"]
        if type(rid) is not int or rid <= 0:
            raise RuntimeError("invalid run ID")
        print(f"{part}_run_id={rid}", flush=True)
        wait(client, base + f"runs/{rid}/status/")
        obj = client.call("GET", base + f"runs/{rid}/")
        if obj.get("id") != rid or obj.get("simulator") != s["id"]:
            raise RuntimeError("unexpected returned run")
        values[part] = verify_result(obj, part, c["id"], params)
    for part in ("larval", "adult"):
        if any(not math.isclose(a, b, rel_tol=1e-8, abs_tol=1e-10) for a,b in zip(values[part][:7],values["baseline"][:7])):
            raise RuntimeError("pre-intervention parity failure")
    print("SIMS_REPLAY_ACCEPTANCE_PASS (historical model units; not forecast or calibrated counts)", flush=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--apply", action="store_true", help="authorize registration on configured Sims")
    parser.add_argument("--submit", action="store_true", help="also submit/reuse three named research runs")
    args = parser.parse_args()
    sim, cfg, runs = payloads()
    print(f"Payload check passed: {sim['name']} / {cfg['name']}; {len(runs)} bounded runs")
    if not args.apply:
        if args.submit:
            parser.error("--submit requires --apply")
        return
    # Verify the release branch still points at the tested model commit before any API write.
    ref = subprocess.run(["git", "ls-remote", REPO, "refs/heads/" + REF],
                         check=True, capture_output=True, text=True, timeout=20).stdout.split()
    if len(ref) != 2 or ref[0] != REVISION:
        raise RuntimeError("release branch drift; refusing registration")
    register(Client(os.environ.get("EPIMODEL_SIMS_URL", ""),
                    os.environ.get("EPIMODEL_SIMS_API_KEY", "")), args.submit)


if __name__ == "__main__":
    main()

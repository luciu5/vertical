"""Select CI dependency refs before checkout. Never accept branches for certification."""
import json
import os
import re
from pathlib import Path

packages = ("antitrust", "coordination", "trade")
manual = os.environ["RELEASE_CERTIFICATION"] == "true"
exact = manual or os.environ["GITHUB_REF"].startswith("refs/heads/release/") or any(
    os.getenv(name, "").startswith("release/") for name in ("GITHUB_HEAD_REF", "GITHUB_BASE_REF")
)

if exact:
    pins = json.loads(Path("ci/release-dependencies.json").read_text())
    if not isinstance(pins, dict) or set(pins) != set(packages):
        raise SystemExit("Expected exactly antitrust, coordination and trade release pins")

for package in packages:
    if exact:
        # Manual certification may test an explicit alternative coordination SHA.
        ref = os.getenv(package.upper() + "_RELEASE_SHA", "") if manual else pins[package]
        if not isinstance(ref, str) or not re.fullmatch("[a-fA-F0-9]{40}", ref):
            raise SystemExit(f"Expected full release SHA for {package}")
        ref = ref.lower()
        if manual and package != "coordination" and pins[package] != ref:
            raise SystemExit(f"Explicit {package} SHA must match ci/release-dependencies.json")
    else:
        ref = os.environ[package.upper() + "_REQUESTED_REF"]
        if not ref or any(char.isspace() for char in ref):
            raise SystemExit(f"Invalid development ref for {package}")
    print(f"{package}={ref}")
print(f"exact={str(exact).lower()}")

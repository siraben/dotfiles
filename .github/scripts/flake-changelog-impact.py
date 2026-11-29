"""Compare planned Home Manager derivations using two lockfiles, without building."""

import json
import shutil
import subprocess
import sys
import tarfile
import tempfile
from collections import defaultdict
from pathlib import Path

PACKAGE_LIST = '''map (p: let parsed = builtins.parseDrvName p.name; in {
  pname = p.pname or parsed.name;
  version = p.version or parsed.version;
  drv = p.drvPath;
})'''
MAX_EXAMPLES = 10


def nix_json(*args):
    result = subprocess.run(
        ["nix", *args, "--no-write-lock-file"],
        check=True, stdout=subprocess.PIPE, timeout=240,
    )
    return json.loads(result.stdout)


def snapshot(root, configuration):
    ref = f'{root}#homeConfigurations."{configuration}"'
    closure = nix_json("derivation", "show", "--recursive", f"{ref}.activationPackage")
    # Nix versions differ in whether the map is nested under `derivations`.
    closure = closure.get("derivations", closure)
    if not closure:
        raise ValueError("empty recursive derivation graph")
    drv_paths = set(closure)
    del closure
    packages = nix_json("eval", "--json", f"{ref}.config.home.packages", "--apply", PACKAGE_LIST)
    inventory = defaultdict(lambda: defaultdict(set))
    for package in packages:
        inventory[package["pname"]][package["version"]].add(package["drv"])
    return inventory, drv_paths


def versions(inventory):
    return ", ".join(version or "(unversioned)" for version in sorted(inventory))


def display(label, items, limit=MAX_EXAMPLES):
    examples = "; ".join(items[:limit])
    if len(items) > limit:
        examples += f"; … {len(items) - limit} more"
    print(f"- {label} ({len(items)} package names): {examples or 'none'}")


def compare(before, after):
    old, old_drvs = before
    new, new_drvs = after
    print(f"- Activation build graph: {len(old_drvs)} → {len(new_drvs)} derivations "
          f"({len(new_drvs - old_drvs)} new paths, {len(old_drvs - new_drvs)} old paths absent).")
    display("Added to home.packages", [f"{p} ({versions(new[p])})" for p in sorted(new.keys() - old.keys())])
    display("Removed from home.packages", [f"{p} ({versions(old[p])})" for p in sorted(old.keys() - new.keys())])
    display("Version set changed", [
        f"{p} ({versions(old[p])} → {versions(new[p])})"
        for p in sorted(old.keys() & new.keys()) if old[p].keys() != new[p].keys()
    ], limit=30)
    display("Same versions, different derivations", [
        p for p in sorted(old.keys() & new.keys()) if old[p].keys() == new[p].keys() and old[p] != new[p]
    ])


def main(old_lock, new_lock):
    print("## Evaluated Home Manager impact (before vs. after)")
    print("\nOnly flake.lock differs; both evaluations use the same committed configuration. "
          "The activation build graph includes build-time dependencies. Changed derivations "
          "do not prove a rebuild ran or a runtime closure changed. Package rows describe "
          "home.packages, not every transitive dependency.")
    with tempfile.TemporaryDirectory(prefix="flake-impact-") as tmp:
        roots = [Path(tmp) / name for name in ("base", "update")]
        archive = Path(tmp) / "source.tar"
        subprocess.run(["git", "archive", "--output", str(archive), "HEAD"], check=True)
        for root, lock in zip(roots, (old_lock, new_lock)):
            root.mkdir()
            with tarfile.open(archive) as tar:
                tar.extractall(root, filter="data")
            shutil.copyfile(lock, root / "flake.lock")
        try:
            configurations = nix_json("eval", "--json", f"{roots[0]}#homeConfigurations", "--apply", "builtins.attrNames")
        except (subprocess.SubprocessError, ValueError):
            print("\nCould not enumerate Home Manager configurations; no evaluated impact available.")
            return
        for configuration in configurations:
            print(f"\n### {configuration}")
            try:
                compare(*(snapshot(root, configuration) for root in roots))
            except (subprocess.SubprocessError, ValueError):
                print("- Evaluation unavailable; no impact comparison for this configuration.")


if __name__ == "__main__":
    main(*sys.argv[1:])

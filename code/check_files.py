"""Verify the frozen inputs and regenerated data, estimates and tables offline."""
import argparse
from hashlib import sha256
from pathlib import Path


def digest(data):
    return sha256(data).hexdigest()


def check(stage):
    manifest = Path("checks") / (stage + ".sha256")
    expected = {name: h for h, name in (line.split(maxsplit=1)
                for line in manifest.read_text().splitlines())}
    actual = {name: digest(Path(name).read_bytes()) for name in expected}
    if stage != "derived":
        folder = Path("data" if stage == "inputs" else stage)
        disk = {str(p) for p in folder.iterdir() if p.is_file()
                and not p.name.startswith(".") and p.suffix != ".md"}
        if disk != set(expected):
            raise ValueError(f"Unexpected {stage} files: {disk ^ set(expected)}")
    errors = sorted(k for k in set(expected) | set(actual) if expected.get(k) != actual.get(k))
    if errors:
        raise ValueError(f"{stage}: changed SHA-256 fingerprints: {errors}")
    print(f"{stage}: matched {len(actual)} of {len(expected)} reference fingerprints.")


if __name__ == "__main__":
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("stage", choices=["inputs","derived","outputs","tables"])
    args = ap.parse_args()
    check(args.stage)

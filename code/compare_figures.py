"""Verify the seven vector figures without requiring a copy of the paper.

Checksums omit creation dates, object numbers and compression. Run with
bash reproduce.sh --strict to check these against the reference graphics.
"""
import hashlib
from pathlib import Path

import fitz

EXPECTED = {
    "frontier": "026ea55b9319faf230b3e3a4996941e121fbb09c3ba6e3768fa538bb960706d9",
    "market": "0e27e4e2abf24590977a1d37d56cf0c9ec118e1563cef40265ff3e5072ec56cc",
    "rights": "b9572aa418eb06f539a69d32280e9da0ed0b762235de850a3c4ca26098f900d4",
    "decomp": "c3882b6818a17756e5434322ee14508d4f1737d3b5fed74326c40948be0158d1",
    "sequence": "2a2841d16cb126e76481ce9fafb8a7e1ec9a913dbd6bc552a9aa20476da21e72",
    "price": "7588f158e669cb29d480accbcbca745976a10224871a251f51befdc751d8fd3e",
    "timing": "973fbf9980b9596ee8945f97bdb1be7ec93eb3641a84c38c323bb1ad601aec24",
}


def main():
    for stem, digest in EXPECTED.items():
        with fitz.open(Path("figures") / (stem + ".pdf")) as chart:
            if len(chart) != 1 or chart[0].get_images():
                raise SystemExit(f"{stem}: expected a single vector PDF page")
            stream = chart[0].read_contents().strip()
            if hashlib.sha256(stream).hexdigest() != digest:
                raise SystemExit(f"{stem}: drawing commands differ from reference. Check the plot data, fonts and graphics versions.")
            print(f"{stem}: exact match to reference drawing commands")


if __name__ == "__main__":
    main()

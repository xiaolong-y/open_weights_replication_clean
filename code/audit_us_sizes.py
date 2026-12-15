"""US comparison for the publisher-size audit. No additions to the catalog.

Transcription of the 'Llama Models' rows (Meta, Llama 2 to 4) and the two
general-purpose gpt-oss sizes announced by OpenAI, consulted 2026-12-14.
A product can have multiple editions. Compare each size once per generation.
The Llama 4 names in the catalog omit the parameter and expert counts. The
Llama 3.2 names omit the vision label. Dates are informative only.
"""
import csv
from datetime import date
from pathlib import Path
import re

meta = "https://github.com/meta-llama/llama-models/blob/main/README.md#llama-models"
oai = "https://openai.com/index/introducing-gpt-oss/"
lineups = [
    ("Meta", "2023-07-18", "Llama 2", "7B 13B 70B"),
    ("Meta", "2024-04-18", "Llama 3", "8B 70B"),
    ("Meta", "2024-07-23", "Llama 3.1", "8B 70B 405B"),
    ("Meta", "2024-09-25", "Llama 3.2", "1B 3B"),
    ("Meta", "2024-09-25", "Llama 3.2-Vision", "11B 90B"),
    ("Meta", "2024-12-04", "Llama 3.3", "70B"),
    ("Meta", "2025-04-05", "Llama 4", "Scout-17B-16E Maverick-17B-128E"),
    ("OpenAI", "2025-08-05", "gpt-oss", "20b 120b"),
]


def key(s):
    s = re.sub(r"[- ]", "", s.lower()).replace("vision", "").replace("instruct", "")
    return re.sub(r"17b(?:16|128)e$", "", s)


def read(f):
    with Path(f).open(encoding="utf-8", newline="") as f:
        return list(csv.DictReader(f))


firm = {r["row_id"]: r["firm"] for r in read("data/analysis_keys.csv") if r["open"] == "1"}
catalog = read("data/frame_20261212.csv")
rows = []
for org, when, family, sizes in lineups:
    for size in sizes.split():
        ids = [r for r in catalog if firm.get(r["row_id"]) == org
               and key(r["Model"]) == key(f"{family} {size}")]
        assert ids, (org, family, size)
        original = [r for r in ids if "instruct" not in r["Model"].lower()]
        assert len(original) == 1
        canonical = original[0]
        dt = canonical["Publication date"]
        rows.append(dict(firm=org, series=family, variant=size, supplier_date=when,
                         catalog_date=dt, day_gap=(date.fromisoformat(dt)-date.fromisoformat(when)).days,
                         row_id=canonical["row_id"], name=canonical["Model"],
                         all_matched_ids="|".join(r["row_id"] for r in ids),
                         source_url=meta if org == "Meta" else oai, checked_at="2026-12-14"))
assert len(rows) == len({r["row_id"] for r in rows}) == 17
assert max(abs(r["day_gap"]) for r in rows) == 2
with Path("outputs/us_sizes.csv").open("w", encoding="utf-8", newline="") as out:
    writer = csv.DictWriter(out, fieldnames=rows[0], lineterminator="\n")
    writer.writeheader()
    writer.writerows(rows)
print("Publisher checks: the catalog includes 15/15 Llama 2–4 variants and both initial gpt-oss sizes.")

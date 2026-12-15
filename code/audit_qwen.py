"""Compare first-party Qwen sizes with the frozen catalog in this paper.

The input records one canonical repository per general-purpose size in nine
specified Qwen Team collections. Read the title as a product name. The license
tag is the card header at the audit date, left empty if absent. A tag is not
legal advice or a statement of the terms at the original release date.

For a future update, open each collection_url, retain each Qwen-owned repository
named exactly as the series plus its size (including active size for mixtures),
and read its card_url. Ignore task-specific families, third-party derivatives,
and extra formats and editions. The input is frozen so builds run offline.
"""
import csv
import re
from pathlib import Path


def read(name):
    with Path(name).open(encoding="utf-8", newline="") as file:
        return list(csv.DictReader(file))


def key(name):
    # Keep decimal points and total/active sizes. Qwen-1_8B denotes 1.8B.
    # Spaces, underscores or dashes can separate the series, size and edition.
    x = re.sub(r"(?<=\d)_(?=\d)", ".", name.strip().lower())
    x = re.sub(r"[\s_()\-]", "", x)
    # Catalog titles use "Qwen2.5 Instruct (32B)" and "Qwen3-... (Jul 2025)".
    x = re.sub(r"(?:jul2025|2507)$", "", x)
    return re.sub(r"(?:instruct|thinking|base|chat)", "", x)


sizes = read("data/qwen_sizes.csv")
frame = read("data/frame_20261212.csv")
panel = read("data/panel.csv")
kept = {r["row_id"]: r for r in panel if r["keep"] == "True" and r["classified"] == "True"}
alibaba = {r["row_id"] for r in read("data/analysis_keys.csv") if r["firm"] == "Alibaba"}
assert len(alibaba) == 106 and sum(kept[i]["status"] == "Open" for i in alibaba) == 89
assert len({key(r["official_name"]) for r in sizes}) == len(sizes) == 46
assert len({r["series"] for r in sizes}) == 9
out = []
for source in sizes:
    name, series = source["official_name"], source["series"]
    assert source["collection_url"] == "https://huggingface.co/collections/Qwen/" + series.lower().replace(".", "")
    assert source["card_url"] == "https://huggingface.co/Qwen/" + name
    assert re.fullmatch(re.escape(series) + r"-(?:MoE-A)?\d+(?:[._]\d+)?[BT](?:-A\d+B)?", name)
    hits = [r for r in frame if key(r["Model"]) == key(name)]
    retained = [kept[r["row_id"]] for r in hits if r["row_id"] in alibaba]
    if hits:
        # Distinguish the canonical title from other versions of this size.
        canonical = [r for r in retained if re.sub(r"[ -]", "", r["Model"]).lower()
                     == re.sub(r"[ -]", "", name).lower()]
        assert len(canonical) == 1 and all(r["status"] == "Open" for r in retained), name
        main = canonical[0]
    else:
        main = {}
    out.append(dict(source, matched=int(bool(retained)),
                    row_id=main.get("row_id", ""), catalog_name=main.get("Model", ""),
                    catalog_access=main.get("access", ""),
                    all_source_row_ids="|".join(r["row_id"] for r in hits),
                    all_retained_row_ids="|".join(r["row_id"] for r in retained)))

missing = {r["official_name"] for r in out if not r["matched"]}
assert missing == {"Qwen-1_8B", "Qwen1.5-0.5B", "Qwen1.5-1.8B", "Qwen1.5-4B",
                   "Qwen1.5-MoE-A2.7B", "Qwen2.5-0.5B"}
latest = [r for r in out if r["series"] in {"Qwen3.5", "Qwen3.6", "Qwen3.8", "Qwen4"}]
assert len(latest) == 13 and all(r["matched"] and kept[r["row_id"]]["year"] == "2026" for r in latest)
assert sum(r["series"] == "Qwen3.5" and r["card_license_tag"] == "apache-2.0"
           and r["catalog_access"] == "Open weights (restricted use)" for r in out) == 6
assert sum(kept[i]["year"] == "2026" and kept[i]["status"] == "Open" for i in alibaba) == 14
assert {kept[i]["Model"] for i in alibaba
        if kept[i]["year"] == "2026" and kept[i]["status"] == "Open"} - {
            r["catalog_name"] for r in latest} == {"Qwen3-Coder-Next"}
with Path("outputs/qwen_coverage.csv").open("w", encoding="utf-8", newline="") as dest:
    writer = csv.DictWriter(dest, fieldnames=out[0], lineterminator="\n")
    writer.writeheader()
    writer.writerows(out)
print(f"Qwen coverage: {sum(r['matched'] for r in out)}/{len(out)} sizes in nine collections, "
      f"including {len(latest)}/{len(latest)} in four 2026 series.")

# Separate commercial coverage check. Ask whether the underlying product
# family and size of each listing occurs at least once. This never adds rows
# to the release panel or relaxes the stricter price-to-ECI matching rule.
listed = []
for r in read("data/price_snapshot.csv"):
    if r["variant"] != "standard" or r["is_open_weight"] != "True" or not r["id"].startswith("qwen/"):
        continue
    owner, model = r["hugging_face_id"].split("/")
    assert owner == "Qwen"
    hits = [i for i in sorted(alibaba, key=int) if kept[i]["status"] == "Open"
            and key(kept[i]["Model"]) == key(model)]
    listed.append(dict(listing=r["id"], official_name=model,
                       card_url="https://huggingface.co/" + r["hugging_face_id"],
                       matched_product_size=int(bool(hits)), catalog_ids="|".join(hits)))
assert len(listed) == len({r["listing"] for r in listed}) == 26
assert {r["official_name"] for r in listed if not r["matched_product_size"]} == {
    "Qwen3.8-Flash-Next", "Qwen3-Coder-30B-A3B-Instruct"}
with Path("outputs/qwen_listings.csv").open("w", encoding="utf-8", newline="") as dest:
    writer = csv.DictWriter(dest, fieldnames=listed[0], lineterminator="\n")
    writer.writeheader()
    writer.writerows(listed)
print(f"Qwen coverage: {sum(r['matched_product_size'] for r in listed)}/{len(listed)} "
      "standard open-weight OpenRouter listings matched by product and size.")

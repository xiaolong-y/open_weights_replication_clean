"""Verify or reconstruct the selected Hub parent-child panel and audit source cards."""
import argparse
import csv
import hashlib
import io
from pathlib import Path
import shutil
import urllib.request

HERE = Path(__file__).resolve().parents[1] / "data"
HUB = "https://huggingface.co"
REV = "d7ee08c6953f9b92a2928a572a04bbd82e27af88"
URL = f"{HUB}/datasets/cfahlgren1/hub-stats/resolve/{REV}/models.parquet"
PARQUET_HASH = "71d5aa2aa02b2b50fbd0d9d25bda2379c400c07735d06f2c407c5daf73d500c8"
OUTPUT = HERE / "foreign_edges.csv"
# Map the immediate base checkpoint, without inferring more distant ancestors.
FAMILIES = {
    "qwen/qwen": ("Qwen", "China"),
    "qwen/qwq": ("Qwen", "China"),
    "deepseek-ai/deepseek": ("DeepSeek", "China"),
    "moonshotai/kimi": ("Kimi", "China"),
    "zai-org/glm": ("GLM", "China"),
    "thudm/glm": ("GLM", "China"),
    "meta-llama/": ("Llama", "US"),
    "google/gemma": ("Gemma", "US"),
    "openai/gpt-oss": ("GPT-OSS", "US"),
    "mistralai/mistral": ("Mistral", "France"),
    "mistralai/mixtral": ("Mistral", "France"),
}
FIELDS = ["publisher", "publisher_country", "child", "created_at", "year", "parent",
          "family", "origin", "pipeline", "precedes_parent", "first_roster_date"]


def require(test, message):
    if not test:
        raise ValueError(message)


def digest(path):
    h = hashlib.sha256()
    with path.open("rb") as f:
        for chunk in iter(lambda: f.read(2 ** 20), b""):
            h.update(chunk)
    return h.hexdigest()


def roster():
    # Eligible accounts include the zero counts. See SOURCES.md for exclusions.
    with (HERE / "hub_roster.csv").open(encoding="utf-8", newline="") as f:
        rows = list(csv.DictReader(f))
    pubs = {r["publisher"]: (r["publisher_country"], r["first_roster_date"]) for r in rows}
    require(len(rows) == len(pubs) == 72, "eligible Hub roster")
    require(all(c not in ("China", "") for c, _ in pubs.values()), "ambiguous location")
    require(not {"dreamgen", "alpindale"} & pubs.keys(), "exclude mirrors")
    return pubs


def family(parent):
    return next((v for k, v in FAMILIES.items() if parent.lower().startswith(k)), None)


def extract(path, publishers):
    import duckdb
    require(digest(path) == PARQUET_HASH, "Wrong Hub parquet checksum")
    with duckdb.connect() as db:
        db.execute("SET threads=2")
        db.execute("SET memory_limit='1GB'")
        db.read_parquet(str(path)).create_view("hub")
        db.execute("CREATE TABLE publishers(pub VARCHAR)")
        db.executemany("INSERT INTO publishers VALUES (?)", [(k,) for k in publishers])
        rows = db.sql("""
            WITH children AS (
                SELECT DISTINCT pub, id, createdAt AS created, pipeline_tag,
                       baseModels.models[1].id AS parent
                FROM hub
                INNER JOIN publishers ON lower(split_part(id, '/', 1)) = pub
                WHERE createdAt >= '2023-01-01' AND createdAt < '2026-12-01'
                  AND baseModels.relation = 'finetune' AND len(baseModels.models) = 1
            )
            SELECT c.*, h.createdAt AS parent_created
            FROM children c LEFT JOIN hub h ON h.id = c.parent
            WHERE c.pub <> lower(split_part(c.parent, '/', 1))
            ORDER BY c.pub, c.created, c.id
        """).fetchall()
    buf = io.StringIO(newline="")
    writer = csv.writer(buf, lineterminator="\n")
    writer.writerow(FIELDS)
    for pub, child, dt, pipeline, parent, parent_dt in rows:
        if family(parent):
            country, first = publishers[pub]
            writer.writerow([pub, country, child, dt.date(), dt.year, parent, *family(parent),
                             pipeline or "", int(dt < parent_dt) if parent_dt else "", first])
    return buf.getvalue().encode()


def verify(data, publishers, cards):
    rows = csv.DictReader(io.StringIO(data.decode()))
    require(rows.fieldnames == FIELDS, "wrong table header")
    matched = {}
    for row in rows:
        pub, child = row["publisher"], row["child"]
        require(pub == child.lower().split("/")[0] and child not in matched, f"check child {child}")
        require(publishers[pub] == (row["publisher_country"], row["first_roster_date"]), pub)
        require(family(row["parent"]) == (row["family"], row["origin"]), row["parent"])
        require(row["precedes_parent"] == "0", child)
        require(row["parent"].lower().split("/")[0] != pub, child)
        require("2023-01-01" <= row["created_at"] < "2026-12-01"
                and row["year"] == row["created_at"][:4], child)
        matched[child] = row
    require(len(matched)==242 and len({r["publisher"] for r in matched.values()})==37,
            "unexpected number of children or publishers")
    with (HERE / "card_checks.csv").open(newline="") as src:
        for note in csv.DictReader(src):
            child = note["child"]
            require(matched[child]["parent"] == note["parent"], f"review {child}")
            if cards:
                url = f"{HUB}/{child}/raw/{note['revision']}/README.md"
                with urllib.request.urlopen(url, timeout=90) as f:
                    raw = f.read()
                require(hashlib.sha256(raw).hexdigest() == note["sha256"], f"changed {url}")
                for marker in [note["parent"], note["teacher"], note["judge"], note["anchor"]]:
                    require(marker.lower() in raw.decode().lower(), f"missing {marker} in {url}")
    print(f"{len(matched)} edges, {len(set(r['publisher'] for r in matched.values()))} namespaces,"
          f" {len(publishers)} eligible. SHA256 {hashlib.sha256(data).hexdigest()}")


def main():
    cli = argparse.ArgumentParser(description=__doc__)
    sources = cli.add_mutually_exclusive_group()
    sources.add_argument("--fetch", type=Path, help="download the pinned Parquet into a NEW file")
    sources.add_argument("--parquet", type=Path, help="rebuild using existing pinned Parquet")
    cli.add_argument("--cards", action="store_true", help="also check seven pinned primary model cards online")
    cli.add_argument("--out", type=Path, help="write a NEW panel instead of comparing to checked-in panel")
    args = cli.parse_args()
    publishers = roster()
    if args.fetch:
        with urllib.request.urlopen(URL, timeout=300) as f, args.fetch.open("xb") as out:
            shutil.copyfileobj(f, out)
    path = args.fetch or args.parquet
    if args.out and not path:
        cli.error("--out needs --fetch or --parquet")
    data = extract(path, publishers) if path else OUTPUT.read_bytes()
    verify(data, publishers, args.cards)
    if args.out:
        with args.out.open("xb") as out:
            out.write(data)
    else:
        require(data == OUTPUT.read_bytes(), "Hub edge file changed")


if __name__ == "__main__":
    main()

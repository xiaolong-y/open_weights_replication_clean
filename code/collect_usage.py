"""OECD (2026), OpenRouter data, OpenRouter. See SOURCES.md for credit and terms.
Check frozen aggregates offline or reconstruct the source tables on request.
"""
import argparse
import csv
import gzip
import hashlib
import io
import json
from collections import defaultdict
from pathlib import Path
from urllib.request import Request, urlopen

HERE = Path(__file__).resolve().parents[1] / "data"
API = "https://observatory.oecdai.org/graphql/v1"
MONTHS = set(range(202501, 202513)) | set(range(202601, 202608))
# Frozen ISO 3166-1 alpha-3 codes. All geographies, including territories.
ISO3 = frozenset("""
ABW AFG AGO AIA ALA ALB AND ARE ARG ARM ASM ATA ATF ATG AUS AUT AZE BDI BEL BEN BES BFA BGD BGR
BHR BHS BIH BLM BLR BLZ BMU BOL BRA BRB BRN BTN BVT BWA CAF CAN CCK CHE CHL CHN CIV CMR COD COG
COK COL COM CPV CRI CUB CUW CXR CYM CYP CZE DEU DJI DMA DNK DOM DZA ECU EGY ERI ESH ESP EST ETH
FIN FJI FLK FRA FRO FSM GAB GBR GEO GGY GHA GIB GIN GLP GMB GNB GNQ GRC GRD GRL GTM GUF GUM GUY
HKG HMD HND HRV HTI HUN IDN IMN IND IOT IRL IRN IRQ ISL ISR ITA JAM JEY JOR JPN KAZ KEN KGZ KHM
KIR KNA KOR KWT LAO LBN LBR LBY LCA LIE LKA LSO LTU LUX LVA MAC MAF MAR MCO MDA MDG MDV MEX MHL
MKD MLI MLT MMR MNE MNG MNP MOZ MRT MSR MTQ MUS MWI MYS MYT NAM NCL NER NFK NGA NIC NIU NLD NOR
NPL NRU NZL OMN PAK PAN PCN PER PHL PLW PNG POL PRI PRK PRT PRY PSE PYF QAT REU ROU RUS RWA SAU
SDN SEN SGP SGS SHN SJM SLB SLE SLV SMR SOM SPM SRB SSD STP SUR SVK SVN SWE SWZ SXM SYC SYR TCA
TCD TGO THA TJK TKL TKM TLS TON TTO TUN TUR TUV TWN TZA UGA UKR UMI URY USA UZB VAT VCT VEN VGB
VIR VNM VUT WLF WSM YEM ZAF ZMB ZWE
""".split())
NONSTANDARD = {"International waters", "Unknown", "Kosovo"}
WEIGHTS = {"Open weights": "open", "Closed weights": "closed", "None": "unknown"}
METRICS = ("total_tokens", "completion_tokens", "upstream_usage")
QUERIES = {
    "full": ("request_country model_author_country model_is_open_source", ""),
    "check": ("request_country", ""),
    "provider": ("request_country provider_country model_is_open_source",
                 'model_author_country:{_eq:"CHN"},'),
}
HEADER = ["month", "requester", "origin", "weights", "total_m", "completion_m", "cost", "is_geo"]
HOST_HEADER = ["month", "requester", "weights", "host", *HEADER[4:]]


def require(test, message):
    if not test:
        raise ValueError(message)


def fetch(folder):
    folder.mkdir(exist_ok=False, parents=True)
    for name, (dims, where) in QUERIES.items():
        query = ('query { o2__openrouter { tokens_and_costs(filter: {' + where
                 + ' month:{_gte:202501,_lte:202607}}){month ' + dims
                 + ' ' + ' '.join(METRICS) + '} } }')
        req = Request(API, json.dumps({"query": query}).encode(), {"Content-Type": "application/json"})
        with urlopen(req, timeout=180) as response:
            payload = response.read()
        doc = json.loads(payload)
        require("errors" not in doc, f"{name}: query failed {doc.get('errors')}")
        (folder / (name + ".json")).write_bytes(payload)


def read_api(folder, name):
    doc = json.loads((folder / (name + ".json")).read_bytes())
    require("errors" not in doc, f"{name}: query failed")
    dims = ["month"] + QUERIES[name][0].split()
    seen = set()
    for row in doc["data"]["o2__openrouter"]["tokens_and_costs"]:
        key = tuple(row[d] for d in dims)
        if "ALL" in key:  # the same observations also appear as marginal and grand totals
            continue
        require(key not in seen, f"{name}: duplicate {key}")
        seen.add(key)
        # Millions of tokens -> integer tokens. Cost -> millionths of the source unit.
        amounts = tuple(round(row[col] * 1_000_000) for col in METRICS)
        yield key, amounts


def grouped(rows, key):
    sums = defaultdict(lambda: [0, 0, 0])
    for k, amounts in rows:
        target = sums[key(k)]
        for i, value in enumerate(amounts):
            target[i] += value
    return dict(sums)


def equal(a, b):
    require(a.keys() == b.keys(), f"different populations: {list(a.keys() ^ b.keys())[:4]}")
    for k in a:
        require(all(abs(x-y) <= 1 for x, y in zip(a[k], b[k])), f"marginal mismatch {k}: {a[k]} {b[k]}")


def group_country(code):
    return {"CHN": "China", "USA": "US"}.get(code, "Other")


def derive(folder):
    usage = grouped(read_api(folder, "full"), lambda k: (*k[:2], group_country(k[2]), WEIGHTS[k[3]]))
    hosts = grouped(read_api(folder, "provider"), lambda k: (*k[:2], WEIGHTS[k[3]], group_country(k[2])))
    # Reconcile against a separate API query for all model origins and weight classes.
    equal(grouped(usage.items(), lambda k: k[:2]), dict(read_api(folder, "check")))
    return usage, hosts


def validate(usage, hosts):
    require(len(ISO3) == 249, "incomplete list of geographies")
    for table in (usage, hosts):
        require({k[0] for k in table} == MONTHS, "unexpected date range")
        for k, (total, output, cost) in table.items():
            require(k[1] in ISO3 or k[1] in NONSTANDARD, f"unexpected requester {k}")
            require(total >= 0 and cost >= 0, f"negative total or cost {k}")
            require(k[2 if table is usage else 3] in {"US", "China", "Other"}, f"origin {k}")
            require(k[3 if table is usage else 2] in WEIGHTS.values(), f"weights {k}")
    equal({(m, r, w): v for (m, r, o, w), v in usage.items() if o == "China"},
          grouped(hosts.items(), lambda k: k[:3]))
    print(f"{len(usage):,} usage cells, {len(hosts):,} China-provider cells, "
          f"{len(set(k[:2] for k in usage)):,} requester-months, "
          f"{len({k[1] for k in usage} & ISO3)} ISO geographies")


def render(header, records):
    buf = io.StringIO(newline="")
    writer = csv.writer(buf, lineterminator="\n")
    writer.writerow(header)
    for k, v in sorted(records.items()):
        writer.writerow([*k, *(f"{a/1_000_000:.6f}" for a in v), int(k[1] in ISO3)])
    return buf.getvalue().encode()


def parse(buf, header):
    rows = csv.reader(io.StringIO(buf.decode()))
    require(next(rows) == header, "header mismatch")
    output = {}
    for m, r, a, b, t, c, v, geo in rows:
        k = int(m), r, a, b
        require(k not in output and int(geo) == int(r in ISO3), f"duplicate or invalid flag {k}")
        output[k] = [round(float(f)*1_000_000) for f in (t, c, v)]
    return output


def main():
    cli = argparse.ArgumentParser(description=__doc__)
    inputs = cli.add_mutually_exclusive_group()
    inputs.add_argument("--fetch", type=Path, help="write three API responses to a NEW directory")
    inputs.add_argument("--raw", type=Path, help="read previously downloaded response directory")
    cli.add_argument("--out", type=Path, help="save new derived panels here instead of comparing to snapshot")
    args = cli.parse_args()
    if args.fetch:
        fetch(args.fetch)
    folder = args.fetch or args.raw
    if args.out and not folder:
        cli.error("--out needs --fetch or --raw")
    panels = [("usage.csv.gz", HEADER), ("cn_hosts.csv.gz", HOST_HEADER)]
    if folder:
        tables = derive(folder)
    else:
        tables = [parse(gzip.decompress((HERE / name).read_bytes()), head) for name, head in panels]
    validate(*tables)
    for (name, head), table in zip(panels, tables):
        data = render(head, table)
        print(hashlib.sha256(data).hexdigest(), name.removesuffix(".gz"))
        if args.out:
            args.out.mkdir(exist_ok=True, parents=True)
            with (args.out / name).open("xb") as raw:
                with gzip.GzipFile(fileobj=raw, mode="wb", filename="", mtime=0) as z:
                    z.write(data)
        else:
            require(data == gzip.decompress((HERE / name).read_bytes()), f"{name} has changed")


if __name__ == "__main__":
    main()

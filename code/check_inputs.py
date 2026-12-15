"""Validate the paper's non-release inputs and extract Shenzhen's proposal table.

Called by reproduce.sh before sample construction. No network, analysis results or precomputed award
table are required. All external extracts and hand-coded fields are frozen.
"""
from pathlib import Path
import subprocess
import sys

import pandas as pd
import xlrd


def require(test, message):
    if not test:
        raise ValueError(message)


def data(name):
    return pd.read_csv(Path("data") / (name + ".csv"), encoding="utf-8")


def proposals():
    sheet = xlrd.open_workbook("data/shenzhen_original.xls").sheet_by_index(0)
    # Locate the award section by its heading rather than matching entity names.
    heading = sheet.col_values(0).index("人工智能软件开源奖励项目")
    require("万元" in sheet.cell_value(heading+1, 4), "unexpected award units")
    raw = []
    i = heading + 2
    while i < sheet.nrows and sheet.cell_type(i, 0) == xlrd.XL_CELL_NUMBER:
        seq, entity, project, grade, amount = sheet.row_values(i)
        require(seq == len(raw)+1 and entity and project and grade, "malformed award row")
        cny = amount * 10_000
        require(cny > 0 and cny == int(cny), "noninteger yuan or nonpositive proposal")
        raw.append((i+1, entity, project, int(cny)))
        i += 1
    # Unknown access to model weights is a manual coding decision, not an
    # observed field in the published list. Amounts are proposals, not payments.
    rows = pd.DataFrame(raw, columns=["row", "entity", "project", "proposed_cny"])
    review = data("shenzhen_review")
    require(rows.row.tolist() == sorted(review.row) == [13, 14, 15, 16], "project roster")
    table = rows.merge(review[["row","project_llm_weights"]], on="row", validate="1:1")
    require(table.proposed_cny.sum() == 1_100_000, "proposed funding total")
    require(table.project_llm_weights.eq("unknown").all(), "unexpected LLM access coding")
    table.to_csv("data/shenzhen_awards.csv", index=False, lineterminator="\n")
    print(f"Shenzhen: {len(table)} proposed projects, RMB {table.proposed_cny.sum():,}")


def pricing():
    e = data("eci_20261212").set_index("Model", verify_integrity=True)
    bounds = e[["eci_ci_low", "eci_ci_high"]]
    unbounded = bounds.isna().any(axis=1)
    require(bounds[unbounded].isna().all().all(), "one-sided ECI interval")
    require(e.eci[unbounded].to_dict() == {"Claude 3.5 Sonnet":130, "GPT-5":150},
            "ECI scale anchors")
    require(e.eci.between(e.eci_ci_low, e.eci_ci_high)[~unbounded].all(), "ECI interval")
    p = data("price_snapshot").set_index("id", verify_integrity=True)
    require(p.variant.eq("standard").all() and not p.index.str.contains(":").any(),
            "nonstandard price variant")
    # Keep invalid prices through duplicate-name screening. Never replace missing
    # prices with free quotes. The later matching scripts require two positive fees.
    eligible = p.prompt_per_million.gt(0) & p.completion_per_million.gt(0)
    require((len(e), len(p), eligible.sum()) == (269, 354, 340), "snapshot coverage")
    m = data("openrouter_IV8").set_index("model", verify_integrity=True)
    for key in ("share_spend", "share_tokens"):
        require(len(m)==41 and m[key].between(0,1).all() and 0 < m[key].sum() <= 1,
                "November point extract")
    print(f"ECI: {len(e)} scores. Prices: {len(p)} standard listings, "
          f"{eligible.sum()} positive on both sides. Separate November chart: {len(m)} models.")


def provenance():
    terms = data("terms").set_index("row_id", verify_integrity=True)
    require(terms.terms_screen.value_counts().to_dict() ==
            {"general_approval":4, "no_approval_seen":64, "scale_or_provider":7,
             "unresolved":2, "upstream_threshold":7}, "license screen")
    require(terms.source.str.startswith("https://").all() and len(terms) == 84,
            "license source or coverage")
    cards = data("card_checks").set_index("child", verify_integrity=True)
    cfg = data("config_screen").set_index("row_id", verify_integrity=True)
    for source in (cards, cfg):
        require(source.revision.str.fullmatch("[a-f0-9]{40}", na=False).all(), "revision ID")
    require(len(cards) == 7 and cards.sha256.str.fullmatch("[a-f0-9]{64}", na=False).all(),
            "card audit")
    ok = cfg.config_status.eq(200)
    require(cfg.config_status.value_counts().to_dict()=={200:123,404:3}, "config counts")
    require(cfg.config_sha256.str.fullmatch("[a-f0-9]{64}", na=False).equals(ok) and
            cfg.config_sha256[~ok].isna().all(), "archived config hashes")
    filers = data("filers").set_index("firm", verify_integrity=True)
    notices = data("milestones").set_index("city", verify_integrity=True)
    require(len(filers)==14 and len(notices)==4 and notices.clock.eq("milestone").all()
            and set(filers.city)==set(notices.index), "unexpected filing-city sample")
    print(f"Registers: {len(terms)} license screens, {len(cards)} cards, {len(cfg)} configurations,"
          f" {len(filers)} firms and {len(notices)} notices.")


if __name__ == "__main__":
    # The default invocation of both collectors is a local integrity check.
    for script in ("collect_usage.py", "collect_edges.py"):
        subprocess.run([sys.executable, str(Path(__file__).with_name(script))], check=True)
    pricing()
    provenance()
    proposals()

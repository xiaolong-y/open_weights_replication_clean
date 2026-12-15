"""Check the R supplementary results against independent calculations."""
import csv
from decimal import Decimal
from pathlib import Path

import numpy as np
import pandas as pd


def read(table):
    return pd.read_csv(Path("data") / f"{table}.csv")


def indicators(s):
    return pd.get_dummies(s, drop_first=True, dtype=float).to_numpy()


def wls(x, y, w):
    z = x * np.sqrt(w)[:, None]
    b, _, rank, _ = np.linalg.lstsq(z, y * np.sqrt(w), rcond=None)
    assert rank == x.shape[1]
    return b


def timing():
    r = read("releases_enriched")
    for field in ["checked_date", "documented_by", "milestone"]:
        r[field] = pd.to_datetime(r[field])
    r["delta"] = (r.checked_date - r.milestone).dt.days
    early = r[r.delta < 0].groupby("firm").open.max()
    out = {"priorOpen": early.sum(), "priorClosed": (early == 0).sum(),
           "noPrior": r.firm.nunique() - len(early),
           "everOpen": r.groupby("firm").open.max().sum()}
    assert set(early[early == 0].index) == {"Baidu", "Moonshot"}
    assert set(r.firm).difference(early.index) == {"Xiaomi"}

    # Rebuild the one-year panel from dated releases, without using R's days.csv.
    keep = ((r.documented_by < r.milestone) & (r.documented_by < r.checked_date)
            & r.delta.abs().between(1, 365))
    d = (r[keep].groupby(["city", "firm", "checked_date", "delta"], as_index=False)
         .open.mean())
    d["post"] = d.delta.gt(0).astype(int)
    d = d[d.groupby("firm").post.transform("nunique") == 2]
    assert len(d) == 87 and d.firm.nunique() == 8
    for city in d.city.unique():
        s = d[d.city.ne(city)]
        x = np.column_stack([np.ones(len(s)), s.post, indicators(s.firm),
                             indicators(s.checked_date.dt.to_period("Q"))])
        w = 1 / s.groupby(["firm", "post"]).open.transform("size").to_numpy()
        out["omit" + city] = 100 * wls(x, s.open.to_numpy(), w)[1]
    return out


def history(a):
    # Count all same-day launches as simultaneous; eligibility uses prior dates.
    days = a.groupby(["firm", "date"]).size().rename("n").reset_index()
    days["priorEntries"] = days.groupby("firm").n.cumsum() - days.n
    days["priorDates"] = days.groupby("firm").cumcount()
    h = a.merge(days, on=["firm", "date"], validate="many_to_one")
    assert (h.priorEntries == h.prior_rows).all() and (h.priorDates == h.prior_days).all()
    out = {}
    for tag in ["priorEntries", "priorDates"]:
        s = h[(h[tag] >= 4) & h.unrestricted.notna()].reset_index(drop=True)
        cn = s.region.eq("China").astype(int)
        specialist = s.type.eq("specialist").astype(int)
        x = np.column_stack([np.ones(len(s)), cn, specialist, cn * specialist,
                             s.multimodal, indicators(pd.to_datetime(s.date).dt.to_period("Q"))])
        y = 100 * (s.open - s.unrestricted).to_numpy()
        w = 1 / s.groupby("firm").open.transform("size").to_numpy()
        b = wls(x, y, w)
        score = pd.DataFrame(x * (w * (y - x @ b))[:, None]).groupby(s.firm).sum().to_numpy()
        n, k = x.shape
        g = len(score)
        bread = np.linalg.inv(x.T @ (w[:, None] * x))
        v = (bread @ score.T @ score @ bread) * g * (n - 1) / ((g - 1) * (n - k))
        out[tag + "N"] = n
        out[tag + "Firms"] = g
        for name, indices in [("Gap", [1, 3]), ("Interaction", [3])]:
            c = np.zeros(k)
            c[indices] = 1
            out[tag + name] = c @ b
            out[tag + name + "SE"] = np.sqrt(c @ v @ c)
    return out


def releases(a):
    panel = read("panel")
    op = panel[panel.keep & panel.classified & panel.status.eq("Open")]
    out = {}
    for year in ["2025", "2026"]:
        country = op.loc[op.date.between(year + "-01-01", year + "-12-11"), "region"]
        out["cn" + year] = country.eq("China").sum()
        out["rest" + year] = len(country) - out["cn" + year]
    s = a[a.type.eq("specialist") & a["count"].ge(5)]
    t = s[s.open.eq(1)].merge(read("terms"), on=["firm", "row_id"], validate="1:1", how="left")
    assert t.terms_screen.notna().all()
    for tag, region in [("cn", "China"), ("us", "US")]:
        entries = s.loc[s.region.eq(region), "open"]
        terms = t.loc[t.region.eq(region), "terms_screen"]
        denom = terms.ne("unresolved").sum()
        gates = terms.isin(["general_approval", "scale_or_provider", "upstream_threshold"]).sum()
        assert gates + terms.eq("no_approval_seen").sum() == denom
        out.update({tag + "SpecialistEntries": len(entries), tag + "SpecialistOpen": entries.sum(),
                    tag + "SpecialistPct": entries.mean() * 100, tag + "Approved": gates,
                    tag + "Resolved": denom, tag + "ApprovalPct": 100 * gates / denom})
    inherited = t[(t.region == "US") & (t.terms_screen == "upstream_threshold")]
    assert set(inherited.firm) == {"Nous Research"}
    out["inheritedNous"] = len(inherited)

    # Manual classification of the seven own-provider or own-scale conditions
    # from the terms register. Count release dates, not license amendment dates.
    candidates = t[(t.terms_screen == "scale_or_provider") & (t.region == "China")]
    revenue = {"Kimi K3.1 Pro", "Kimi K3", "GLM-5.3", "MiniMax-M3"}
    other = {"Baichuan-Omni-1.5", "Baichuan 2-7B", "Baichuan2-13B"}
    assert set(candidates.model) == revenue | other
    dated = candidates[candidates.model.isin(revenue)].merge(
        read("releases_enriched")[["firm", "row_id", "milestone", "checked_date"]],
        on=["firm", "row_id"], validate="1:1")
    assert len(dated) == 4 and dated.checked_date.str.startswith("2026-").all()
    out["revenueEarly"] = (dated.checked_date < dated.milestone).sum()
    out["revenueLate"] = (dated.checked_date > dated.milestone).sum()
    return out


def main():
    a = read("analysis_keys")
    values = {**timing(), **history(a), **releases(a)}
    from market_coverage import checked_eci
    e = checked_eci(lambda filename: pd.read_csv(Path("data")/filename))
    a = e[(e.Organization=="Alibaba") & (e.date<="2026-12-11")]
    by_access = a.groupby("Accessibility group").eci.max()
    values["aliHighOpen"] = by_access["Open weights"]
    values["aliHighClosed"] = by_access["Closed weights"]
    assert (a.loc[a.eci>values["aliHighOpen"],"Accessibility group"].tolist()
            == ["Closed weights"]*4)
    # Independent dictionary lookup anchored on exact upstream repository IDs.
    open_rows = read("releases_enriched").query("open == 1").set_index("row_id", verify_integrity=True)
    screen = read("config_screen").set_index("row_id", verify_integrity=True)
    matched = {}
    for idx, entry in screen.iterrows():
        row = open_rows.loc[idx]
        lag = (pd.Timestamp(entry.created[:10]) - pd.Timestamp(row.date)).days
        if (entry.config_status == 200 and abs(lag) <= 90 and entry.candidate == entry.resolved_id
                and .8 <= entry.size_ratio <= 1.2):
            assert entry.candidate not in matched and len(entry.config_sha256) == 64
            assert (entry.candidate, entry.revision) == (row.candidate, row.revision)
            assert row.config_url == f"https://huggingface.co/{entry.candidate}/blob/{entry.revision}/config.json"
            matched[entry.candidate] = idx
    assert set(matched.values()) == set(open_rows.index[open_rows.config_match.eq(1)])
    bases = open_rows.loc[list(matched.values())]
    edges = read("foreign_edges").query("origin == 'China'").copy()
    assert edges.child.is_unique
    edges["row_id"] = edges.parent.map(matched)
    found = edges.dropna(subset=["row_id"]).copy()
    found["row_id"] = found.row_id.astype(int)
    for key in ["checked_date", "config_url", "Training code accessibility"]:
        found[key] = found.row_id.map(bases[key])
    found = found.rename(columns={"Training code accessibility": "status_code"})
    assert found.created_at.ge(found.checked_date).all()
    assert set(found.status_code.dropna()) == {"Unreleased"}
    out = pd.read_csv("outputs/architecture_reuse.csv")
    pd.testing.assert_frame_equal(found[out.columns].reset_index(drop=True), out)
    nc = found[found.status_code.eq("Unreleased")]
    values.update(archOpen=len(open_rows), archCandidates=len(screen), archMatch=len(matched),
                  archNoCode=bases["Training code accessibility"].eq("Unreleased").sum(),
                  archOutside=screen.config_status.eq(200).sum() - len(matched),
                  archLinks=len(found), archParents=found.parent.nunique(), archUnknown=found.status_code.isna().sum(),
                  archNCLinks=len(nc), archNCBases=nc.parent.nunique(), archNCAccounts=nc.publisher.nunique(),
                  archNCLate=nc.created_at.ge(nc.first_roster_date).sum(),
                  archLate=found.created_at.ge(found.first_roster_date).sum())
    assert set(nc.loc[nc.parent.eq("zai-org/GLM-4.7"), "child"]) == {
        f"cerebras/GLM-4.7-REAP-{n}B-A32B" for n in (218, 268)}
    card = read("card_checks").set_index("child").loc["aisingapore/Qwen-SEA-LION-v5-397B-A17B-Plus"]
    assert edges.set_index("child").loc[card.name, "parent"] == card.parent == "Qwen/Qwen3.5-397B-A17B"
    assert (card.teacher, card.judge) == ("Qwen/Qwen3.8-2.4T-A95B", "deepseek-ai/DeepSeek-V4.1-Flash-1017")

    revision = pd.read_csv("outputs/revision_checks.csv").set_index("key", verify_integrity=True).value
    values.update(filingFirst=revision["pre_first_after_filing"],
                  filingPre=revision["first_before_filing"],
                  licenseRev=revision["revenue_all"], brandRev=revision["revenue_branding"],
                  brandOld=revision["revenue_branding_2025"], noXLearly=revision["no_xl_pre_90"],
                  noXLraw=revision["no_xl_raw"], noXLadj=revision["no_xl_adjusted"],
                  allType=revision["all_5_interaction"], omitType=revision["omit_5_interaction"],
                  moveType=revision["move_5_interaction"], shiftDiv=revision["move_5_div_gap"])
    with open("outputs/supplement.csv", encoding="utf-8") as f:
        rows = list(csv.DictReader(f))
    assert len(rows) == len(values) and {r["key"] for r in rows} == set(values)
    for row in rows:
        key = row["key"]
        np.testing.assert_allclose(values[key], float(row["value"]), atol=1e-7, rtol=1e-12, err_msg=key)
        digits = int(row["digits"])
        raw = Decimal(row["value"])
        assert digits in (0, 1, 2) and (digits or raw == int(raw))
    print(f"Supplementary R/Python agreements: {len(values)}")


if __name__ == "__main__":
    main()

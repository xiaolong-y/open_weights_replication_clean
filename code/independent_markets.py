"""Additional catalogue and market checks from the two frozen cross-sections."""
import numpy as np


def extra_markets(read, record, out):
    """Call after catalogue() and usage() in check.py."""
    raw = read("panel.csv")
    kept = raw[raw.keep]
    record("discards", (~raw.keep).sum())
    record("kept", len(kept))
    record("excludeunknown", kept.status.eq("Unreleased").sum())
    known = kept[kept.classified]
    record("fresh", (known.region.isin(["US", "China"]) & known.org_category.eq("Industry")).sum())
    record("rawpooled", out["China_open_pct"] - out["US_open_pct"])
    opened = known[known.status.eq("Open")]
    record("cn_all_share", 100 * opened.region.eq("China").mean())
    other = opened[opened.year.eq(2026) & opened.publisher.ne("Alibaba")]
    record("noaliCN", other.region.eq("China").sum())
    record("noaliN", len(other))
    unresolved = kept[kept.year.eq(2026) & ~kept.classified & kept.status.ne("Unreleased")]
    record("lateunresolved", unresolved.region.ne("China").sum())
    record("lower2026", 100 * out["cn_open_2026"] / (out["open_2026"] + out["lateunresolved"]))
    record("ECIN", read("eci_20261212.csv").date.le("2026-12-11").sum())

    # Separate relative spend per token from relative shares of total spend.
    record("noncn", 100 - out["cn_host_total_m_pct_2026"])
    record("volchange", out["cn_open_total_m_pct_2026"] - out["cn_open_total_m_pct_2025"])
    us = out["us_closed_cost_pct_2026"] / out["us_closed_total_m_pct_2026"]
    cn = out["cn_open_cost_pct_2026"] / out["cn_open_total_m_pct_2026"]
    record("priceRatio", us / cn)
    for year in (2025, 2026):
        record(f"geo{year}", out[f"geographies_{year}"])
        record(f"trillions{year}", out[f"total_m_{year}"] / 1e6)

    # Retain requesters with positive cost and volume in each of the six months.
    u = read("usage.csv.gz")
    months = [202505, 202506, 202507, 202605, 202606, 202607]
    matched = u[u.is_geo.eq(1) & ~u.requester.isin(["CHN", "HKG", "MAC", "USA"])
                & u.month.isin(months)].copy()
    matched["cn_open"] = matched.total_m.where(matched.origin.eq("China") &
                                               matched.weights.eq("open"), 0)
    wide = matched.groupby(["requester", "month"])[["cost", "total_m", "cn_open"]].sum().unstack()
    assert sorted(wide.total_m.columns) == months
    wide = wide[(wide.cost.gt(0) & wide.total_m.gt(0)).all(axis=1)]
    record("balanced", len(wide))
    def shares(window):
        tokens = wide.total_m[window].sum(axis=1)
        own = wide.cn_open[window].sum(axis=1)
        return 100 * own / tokens, tokens / tokens.sum()
    s0, w0 = shares(months[:3])
    s1, w1 = shares(months[3:])
    change = s1 - s0
    record("rise", change.gt(0).sum())
    record("geoEqual", s0.mean())
    record("geoEqualEnd", s1.mean())
    for key, value in zip(("qone", "med", "qthree"), np.percentile(change, [25, 50, 75])):
        record(key, value)
    record("within", change.dot((w0 + w1) / 2))
    record("mix", (w1 - w0).dot((s0 + s1) / 2))
    np.testing.assert_allclose(out["within"] + out["mix"], s1.dot(w1) - s0.dot(w0), atol=1e-10)

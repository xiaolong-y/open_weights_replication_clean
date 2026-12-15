"""Independent reconstruction from frozen research inputs. Called by reproduce.sh after building the model samples.

All shares and coefficients use percent / percentage point units unless their name
marks a total or an ECI score. The CR1 diagnostic clusters by publisher and
does not account for common national shocks. No policy standard errors.
"""
from pathlib import Path
import numpy as np
import pandas as pd

out = {}


def record(key, val):
    assert key not in out and np.isfinite(val), key
    out[key] = val


def read(name):
    return pd.read_csv(Path("data") / name)


def same(series, other):
    assert ((series == other) | (series.isna() & other.isna())).all()


def dummies(series):
    return pd.get_dummies(series, drop_first=True, dtype=float).to_numpy()


def fit(x, y, weight, cluster=None):
    """Whiten the rows, solve by least squares, sum scores by publisher for CR1."""
    x = np.asarray(x, float)
    y = np.asarray(y, float) * 100
    w = np.sqrt(np.asarray(weight, float))
    a, b = x * w[:, None], y * w
    n, k = x.shape
    coef, _, rank, _ = np.linalg.lstsq(a, b, rcond=None)
    assert rank == k
    if cluster is None:
        return coef
    cov0 = np.linalg.inv(a.T @ a)
    score = a * (b - a @ coef)[:, None]
    score_by_firm = pd.DataFrame(score).groupby(np.asarray(cluster)).sum().to_numpy()
    groups = len(score_by_firm)
    v = cov0 @ score_by_firm.T @ score_by_firm @ cov0
    v *= (groups / (groups - 1)) * ((n - 1) / (n - k))
    return coef, v


def catalogue():
    raw = read("panel.csv")
    assert raw.row_id.is_unique
    record("catalogue_rows", len(raw))
    use = raw[raw.keep & raw.classified].copy()
    assert set(use.status) == {"Open", "Closed"}
    record("classified", len(use))
    op = use[use.status == "Open"]
    record("world_open", len(op))
    for country in ["China", "US"]:
        sub = use[use.region == country]
        record(country + "_classified", len(sub))
        record(country + "_open", sub.status.eq("Open").sum())
        record(country + "_open_pct", 100 * sub.status.eq("Open").mean())
    for yr, s in op.groupby("year"):
        record(f"open_{yr}", len(s))
        record(f"cn_open_{yr}", s.region.eq("China").sum())
        record(f"cn_pct_{yr}", 100 * s.region.eq("China").mean())
        record(f"us_open_{yr}", s.region.eq("US").sum())
    z = op[(op.year == 2026) & (op.publisher != "Alibaba")]
    record("cn_pct_2026_no_alibaba", 100 * z.region.eq("China").mean())

    # Restore the industry sample directly from the panel, checking the key file.
    industry = use[(use.org_category == "Industry") & use.region.isin(["China", "US"])].copy()
    industry["firm"] = industry.publisher.replace({
        "Google Brain": "Google", "Google Research": "Google",
        "Alibaba DAMO Academy": "Alibaba", "IBM Research": "IBM",
        "Salesforce Research": "Salesforce"})
    industry["count"] = industry.groupby("firm").row_id.transform("size")
    z = industry[industry["count"] >= 2].copy()
    z["type"] = z.firm.map(read("firm_coding.csv").set_index("firm").type)
    z["open"] = z.status.eq("Open").astype(int)
    z["unrestricted"] = z.access.eq("Open weights (unrestricted)").astype(float).mask(z.access.eq("Missing"))
    z["multimodal"] = z.Domain.str.contains("Multimodal", na=False).astype(int)
    assert z.type.notna().all()
    same(z.quarter, pd.to_datetime(z.date).dt.to_period("Q").astype(str))
    for name, sample in [("analysis_keys.csv", z),
                         ("releases_enriched.csv", z[z.region.eq("China") & z["count"].ge(5)])]:
        other = read(name).rename(columns={"firm_type": "type"}).set_index("row_id").sort_index()
        samp = sample.set_index("row_id").sort_index()
        assert samp.index.is_unique and samp.index.equals(other.index)
        for field in ["firm", "date", "type", "open", "unrestricted", "multimodal",
                      "region", "count", "Model", "quarter", "Domain", "access", "status"]:
            if field in other:
                same(samp[field], other[field])
    return z


def capabilities():
    from market_coverage import checked_eci
    eci = checked_eci(read)
    for year in range(2023, 2027):
        last = f"{year}-12-31" if year != 2026 else "2026-12-11"
        by_then = eci[eci.date <= last]
        for country, access, key in [("China", "Open", "cn_open"),
                                     ("United States of America", "Closed", "us_closed"),
                                     ("United States of America", "Open", "us_open")]:
            eligible = by_then[(by_then["Country (of organization)"] == country) &
                               (by_then["Accessibility group"] == access + " weights")]
            record(f"eci_{key}_{year}", eligible.eci.max())
        record(f"eci_gap_{year}", out[f"eci_us_closed_{year}"] - out[f"eci_cn_open_{year}"])


def usage():
    a, b = read("usage.csv.gz"), read("cn_hosts.csv.gz")
    fields = ["total_m", "completion_m", "cost"]
    base = ["month", "requester", "weights"]
    assert not a.duplicated(base + ["origin"]).any() and not b.duplicated(base + ["host"]).any()
    # Reconcile the two cuts of Chinese usage, never append the provider slice.
    origin = a[a.origin.eq("China")].set_index(base)[fields].sort_index()
    provider = b.groupby(base)[fields].sum().sort_index()
    assert origin.index.equals(provider.index)
    np.testing.assert_allclose(origin, provider, rtol=0, atol=1.01e-6)
    for year in [2025, 2026]:
        def period(data):
            return data[(data.is_geo == 1) & ~data.requester.isin(["CHN", "USA", "HKG", "MAC"]) &
                        data.month.between(100 * year + 5, 100 * year + 7)]
        subset = period(a)
        record(f"geographies_{year}", subset.requester.nunique())
        sums = subset.groupby(["origin", "weights"])[fields].sum()
        # Include unassigned observations in the denominator. Explicitly represent empty baskets.
        for col in fields:
            record(f"{col}_{year}", sums[col].sum())
            for region, access in a.groupby(["origin","weights"]).groups:
                prefix = {"US":"us", "China":"cn", "Other":"other"}[region]
                item = sums[col].get((region, access), 0)
                record(f"{prefix}_{access}_{col}_pct_{year}", 100 * item / sums[col].sum())
            op = sums.xs("open", level="weights")[col]
            record(f"cn_within_open_{col}_pct_{year}", 100 * op.China / op.sum())
            hosts = period(b)
            hs = hosts[hosts.weights.eq("open")].groupby("host")[col].sum()
            record(f"cn_host_{col}_pct_{year}", 100 * hs.China / hs.sum())
            record(f"us_host_{col}_pct_{year}", 100 * hs.US / hs.sum())


def firms(sample):
    for threshold in [2, 5]:
        s = sample[sample["count"] >= threshold].copy()
        tag = f"n{threshold}"
        record(tag + "_rows", len(s))
        record(tag + "_firms", s.firm.nunique())
        cn = s.region.eq("China").astype(int)
        sp = s.type.eq("specialist").astype(int)
        raw = np.column_stack([np.ones(len(s)), cn, sp, cn * sp])
        w = 1 / s["count"]
        coef = fit(raw, s.open, w)
        record(tag + "_raw_interaction", coef[3])
        cells = s.groupby(["region", "type", "firm"]).open.mean().groupby(level=[0, 1]).mean()
        for (reg, typ), val in cells.items():
            record(f"{tag}_{reg}_{typ}_pct", 100 * val)
        np.testing.assert_allclose(coef[3], 100 * (cells["China","specialist"] - cells["US","specialist"]
                                            - cells["China","diversified"] + cells["US","diversified"]))
        adj = np.column_stack([raw, s.multimodal, dummies(s.quarter)])
        beta, variance = fit(adj, s.open, w, s.firm)
        for label, positions in [("interaction",[3]), ("div_gap",[1]), ("spec_gap",[1,3])]:
            contrast = np.zeros(len(beta))
            contrast[positions] = 1
            record(f"{tag}_{label}", contrast @ beta)
            record(f"{tag}_{label}_cr1", np.sqrt(contrast @ variance @ contrast))


def matched_outcomes(sample):
    """Keep the original roster, then restore equal publisher weights on common rows."""
    for minimum in [2, 5]:
        s = sample[sample["count"].ge(minimum) & sample.unrestricted.notna()].copy()
        c = s.region.eq("China").astype(int)
        t = s.type.eq("specialist").astype(int)
        x = np.column_stack([np.ones(len(s)), c, t, c * t, s.multimodal, dummies(s.quarter)])
        wt = 1 / s.groupby("firm").row_id.transform("size")
        np.testing.assert_allclose(wt.groupby(s.firm).sum(), 1)
        outcomes = {"weights": s.open, "unrestricted": s.unrestricted,
                    "restricted": s.open - s.unrestricted}
        coef = {}
        for outcome, y in outcomes.items():
            assert y.isin([0, 1]).all()
            tag = f"m_{minimum}_{outcome}"
            record(tag + "_n", len(y))
            estimate, covariance = fit(x, y, wt, s.firm)
            coef[outcome] = estimate
            for label, positions in [("interaction", [3]), ("div_gap", [1]), ("spec_gap", [1, 3])]:
                contrast = np.zeros(len(estimate))
                contrast[positions] = 1
                record(f"{tag}_{label}", contrast @ estimate)
                record(f"{tag}_{label}_cr1", np.sqrt(contrast @ covariance @ contrast))
        np.testing.assert_allclose(coef["weights"], coef["unrestricted"] + coef["restricted"], atol=1e-10)


def benchmark():
    """Shares are of all platform traffic and spending, ranks only among plotted models."""
    data = read("openrouter_IV8.csv").sort_values("share_spend", ascending=False)
    assert data.model.is_unique
    assert data.model.iloc[:2].tolist() == ["Claude Opus 5.5", "Kimi K3.1 Pro"]
    assert data.share_spend.iloc[0] > data.share_spend.iloc[1] > data.share_spend.iloc[2]
    assert data.share_tokens.sum() <= 1 and data.share_spend.sum() <= 1
    record("benchmarkN", len(data))
    record("kimishare", 100 * data.share_spend.iloc[1])
    record("kimivol", 100 * data.share_tokens.iloc[1])
    record("claudeshare", 100 * data.share_spend.iloc[0])
    record("benchmarkTotal", 100 * data.share_spend.sum())


def municipal():
    r = read("releases_enriched.csv")
    f = read("filers.csv").set_index("firm")
    m = read("milestones.csv").query("clock == 'milestone'").set_index("city")
    same(r.city, r.firm.map(f.city))
    same(r.documented_by, r.firm.map(f.documented_by))
    same(r.milestone, r.city.map(m.date))
    same(r.checked_date, r.date_check.fillna(r.audit_date))
    same(r.code, r["Training code accessibility"].map({"Unreleased": 0, "Open (restricted use)": 1, "Open source": 1}))
    same(r.unrestricted, r.screen_unrestrict)
    op = r[r.open == 1]
    record("cn5_rows", len(r))
    record("cn5_open", len(op))
    for name in ["unrestricted","code","no_approval"]:
        record("cn5_open_" + name, op[name].sum())
        record("cn5_open_" + name + "_observed", op[name].count())
    specialist = op[op.firm_type == "specialist"]
    items = read("terms.csv").set_index("row_id")
    same(specialist.terms_screen, specialist.row_id.map(items.terms_screen))
    record("cn5_specialist_open", len(specialist))
    record("changed_dates", (r.date != r.checked_date).sum())
    before = op[op.checked_date < op.milestone]
    record("pre_open", len(before))
    record("pre_open_firms", before.firm.nunique())
    record("pre_open_firms_prior_location", before[before.checked_date > before.documented_by].firm.nunique())
    for date in ["checked_date", "date"]:
        dif = (pd.to_datetime(r[date]) - pd.to_datetime(r.milestone)).dt.days
        valid = (r[date] > r.documented_by) & (r.documented_by < r.milestone) & dif.abs().between(1, 365)
        eligible = r[valid].copy()
        eligible["post"] = (dif[valid] > 0).astype(int)
        both = eligible.groupby("firm").post.nunique().eq(2)
        paired = eligible[eligible.firm.isin(both[both].index)]
        d = paired.groupby(["firm", date, "post"], as_index=False).open.mean()
        quarter = pd.to_datetime(d[date]).dt.to_period("Q")
        side_counts = d.groupby(["firm", "post"]).open.transform("size")
        x = np.column_stack([np.ones(len(d)), d.post, dummies(d.firm), dummies(quarter)])
        est = fit(x, d.open, 1 / side_counts)
        cells = d.groupby(["firm","post"]).open.mean().unstack()
        record(f"{date}_firms", d.firm.nunique())
        record(f"{date}_rows", len(paired))
        record(f"{date}_days", len(d))
        record(f"{date}_pre_pct", 100 * cells[0].mean())
        record(f"{date}_post_pct", 100 * cells[1].mean())
        record(f"{date}_raw", 100 * (cells[1] - cells[0]).mean())
        record(f"{date}_fe", est[1])

        # Residualize the post indicator on firm and quarter. These are linear
        # regression weights, not estimates of heterogeneous treatment effects.
        controls = np.delete(x, 1, axis=1)
        root = np.sqrt(1 / side_counts.to_numpy())
        gamma = np.linalg.lstsq(controls * root[:, None], x[:, 1] * root, rcond=None)[0]
        residual = x[:, 1] - controls @ gamma
        weight = residual * root**2
        weight /= weight @ x[:, 1]
        np.testing.assert_allclose(100 * weight @ d.open, est[1], atol=1e-9)
        record(f"{date}_pct_post_variation", 400 * np.average(residual**2, weights=root**2))
        post = d.post.eq(1)
        negative = weight[post & (weight < -1e-10)]
        record(f"{date}_post_days", post.sum())
        record(f"{date}_negative_post_days", len(negative))
        record(f"{date}_negative_post_weight", negative.sum())
        if date == "checked_date":
            for firm in ["Tencent", "Zhipu"]:
                record(f"{date}_post_weight_{firm}", weight[post & d.firm.eq(firm)].sum())
            cross = d.groupby(quarter).post.nunique()
            record(f"{date}_mixed_quarters", cross.eq(2).sum())
            record(f"{date}_total_quarters", len(cross))



if __name__ == "__main__":
    sample = catalogue()
    capabilities()
    usage()
    from market_coverage import check_coverage
    check_coverage(read,record)
    firms(sample)
    matched_outcomes(sample)
    benchmark()
    municipal()
    from independent_firms import extra_firms
    from independent_city import extra_city
    from independent_markets import extra_markets
    from independent_rights import extra_rights
    extra_firms(sample,record,fit,dummies,out)
    extra_markets(read,record,out)
    extra_city(read,record,fit,dummies,out)
    extra_rights(sample,read,record)
    from independent_appendix import extra_appendix
    extra_appendix(read,record,sample)
    Path("outputs").mkdir(exist_ok=True)
    pd.Series(out, name="value").rename_axis("key").to_csv("outputs/independent.csv", float_format="%.14g")
    print(f"Rebuilt {len(out)} independent diagnostics.")

"""Audit sensitivities, using the frozen inputs. Run via reproduce.sh.

Counts date releases bearing the reviewed terms, not license negotiations.
Differences are percentage points. All regressions are descriptive.
"""
import numpy as np
import pandas as pd
from supplement import indicators, read, wls


def chronology(r):
    """Separate the first recorded open launch from any launch after filing."""
    r = r.assign(delta=(r.checked_date - r.milestone).dt.days)
    public = r[r.open.eq(1)].sort_values("checked_date")
    first = public.drop_duplicates("firm")
    prior = public[public.delta.lt(0)]
    after = prior[prior.documented_by.lt(prior.checked_date)]
    out = dict(publishers=len(first), pre_firms=prior.firm.nunique(),
               pre_releases=len(prior), pre_90=first.delta.lt(-90).sum(),
               first_before_filing=first.checked_date.lt(first.documented_by).sum(),
               pre_first_after_filing=first.row_id.isin(after.row_id).sum(),
               pre_any_after_filing=after.firm.nunique(),
               pre_releases_after_filing=len(after))

    # Rebuild the one-year sample and give each firm-side the same total weight.
    keep = ((r.documented_by < r.milestone) & (r.documented_by < r.checked_date)
            & r.delta.abs().between(1, 365))
    s = r[keep].assign(post=r.loc[keep, "delta"].gt(0).astype(int))
    s = s[s.groupby("firm").post.transform("nunique").eq(2)]
    d = s.groupby(["firm", "checked_date", "post"], as_index=False).open.mean()
    side = d.groupby(["firm", "post"]).open
    means = side.mean().unstack()
    x = np.column_stack([np.ones(len(d)), d.post, indicators(d.firm),
                         indicators(d.checked_date.dt.to_period("Q"))])
    out.update(rows=len(s), days=len(d), firms=len(means),
               raw=100 * (means[1] - means[0]).mean(),
               adjusted=wls(x, 100 * d.open.to_numpy(), 1 / side.transform("size").to_numpy())[1])
    return out


def clauses(r):
    # Manual reading of the ten revenue conditions in terms.csv. Where both
    # duties apply, the prior agreement or review takes precedence over branding.
    approval = {23, 88, 118, 156}
    branding = {140, 186, 252, 315, 322, 473}
    terms = read("terms")
    rev = terms[terms.note.str.contains("revenue", case=False, na=False)]
    assert len(terms) == 84 and set(rev.row_id) == approval | branding
    d = rev.merge(r[["firm", "row_id", "checked_date", "milestone"]], how="left",
                  on=["firm", "row_id"], validate="1:1")
    assert d.checked_date.notna().all()
    gate = d.terms_screen.eq("scale_or_provider")
    assert set(d.loc[gate, "row_id"]) == approval
    assert set(d.loc[d.terms_screen.eq("no_approval_seen"), "row_id"]) == branding
    out = {"revenue_all": len(d)}
    for label, mask in [("approval", gate), ("branding", ~gate)]:
        year = d.loc[mask, "checked_date"].dt.year
        out["revenue_" + label] = len(year)
        for y in (2025, 2026):
            out[f"revenue_{label}_{y}"] = year.eq(y).sum()
    out["revenue_approval_post"] = (gate & d.checked_date.gt(d.milestone)).sum()
    return out


def gaps(s):
    """Equation 3 on all classified entries, including missing license tags."""
    cn = s.region.eq("China").astype(int)
    lab = s.type.eq("specialist").astype(int)
    x = np.column_stack([np.ones(len(s)), cn, lab, cn * lab, s.multimodal,
                         indicators(pd.to_datetime(s.date).dt.to_period("Q"))])
    weights = 1 / s.groupby("firm").open.transform("size").to_numpy()
    b = wls(x, 100 * s.open.to_numpy(), weights)
    return dict(div_gap=b[1], lab_gap=b[1] + b[3], interaction=b[3])


def main():
    r = read("releases_enriched")
    for col in ["checked_date", "documented_by", "milestone"]:
        r[col] = pd.to_datetime(r[col])
    assert r.loc[r.row_id.eq(920), "Model"].item() == "TokenFlow-XL"
    out = {**chronology(r), **clauses(r)}
    qwen = read("early").query("model == 'Qwen-7B'").date.item()
    dual = r.copy()
    dual.loc[dual.Model.eq("Qwen-7B"), "checked_date"] = pd.Timestamp(qwen)
    # https://api-docs.deepseek.com/news/news250120/ announces all six students.
    students = dual.Model.str.startswith("DeepSeek-R1-Distill-")
    assert students.sum() == 6 and qwen == "2023-08-03"
    dual.loc[students, "checked_date"] = pd.Timestamp("2025-01-20")
    for prefix, frame in [("no_xl", r[r.row_id.ne(920)]), ("dual_dates", dual)]:
        out.update({f"{prefix}_{k}": v for k, v in chronology(frame).items()})

    a = read("analysis_keys")
    owner = a.firm.isin(["DeepSeek", "xAI"])
    for label, sub in [("all", a), ("omit", a[~owner]),
                       ("move", a.assign(type=a.type.mask(owner, "diversified"))),
                       ("no_xl", a[a.row_id.ne(920)])]:
        # Recompute thresholds after exclusions. "move" is a hypothetical
        # grouping, not a finding about legal control at the time of release.
        n = sub.groupby("firm").open.transform("size")
        for minimum in (5, 2):
            out.update({f"{label}_{minimum}_{k}": v
                        for k, v in gaps(sub[n.ge(minimum)]).items()})

    assert out["pre_firms"] == out["no_xl_pre_firms"] == 11
    assert out["pre_first_after_filing"] == 4 and out["pre_any_after_filing"] == 9
    assert out["revenue_approval_2026"] == 4 and out["revenue_branding_2025"] == 3
    np.testing.assert_allclose([out["raw"], out["adjusted"], out["all_5_interaction"]],
                               [43.10534951, -9.25250827, 61.70600259], atol=1e-7)
    pd.Series(out, name="value").to_csv("outputs/revision_checks.csv", index_label="key",
                                       float_format="%.10g")
    print(f"Revision diagnostics: {len(out)} release, licensing and publisher checks")


if __name__ == "__main__":
    main()

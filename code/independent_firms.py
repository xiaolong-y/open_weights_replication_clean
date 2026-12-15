"""Extra portfolio checks from original release rows and the firm classification."""
from itertools import product

import numpy as np


def extra_firms(sample, record, fit, dummies, out):
    """Check firm composition, alternative weights, overlap and classification uncertainty."""
    main = sample[sample["count"] >= 5].copy()
    byfirm = main.groupby(["region", "type", "firm"]).open.mean() * 100
    bytype = byfirm.groupby(level=[0, 1])
    means = bytype.mean().unstack()
    counts = bytype.size().unstack()
    shares = counts.div(counts.sum(axis=1), axis=0)
    diff = means.loc["China"] - means.loc["US"]
    record("n5_China_specialist_firms", counts.loc["China", "specialist"])
    record("cnWithin", means.loc["China", "specialist"] - means.loc["China", "diversified"])
    record("usBelow", means.loc["US", "diversified"] - means.loc["US", "specialist"])
    record("rawSP", diff.specialist)
    bycountry = byfirm.groupby(level=0).mean()
    record("equalgap", bycountry.China - bycountry.US)
    # Symmetric shift in portfolio shares and type-specific publication rates.
    contributions = diff * shares.mean()
    record("typespec", contributions.specialist)
    record("typediv", contributions.diversified)
    record("typemix", (shares.loc["China"] - shares.loc["US"]) @ means.mean())
    np.testing.assert_allclose(out["equalgap"], contributions.sum() + out["typemix"])

    specialists = sample[sample.type.eq("specialist")]
    rates = specialists.groupby(["region", "firm"]).open.mean().groupby(level=0).mean()
    record("smallraw", 100 * (rates.China - rates.US))
    added = specialists[specialists["count"].between(2, 4)]
    for region, rows in added.groupby("region"):
        record("added" + region, rows.firm.nunique())
        record("addedrate" + region, 100 * rows.groupby("firm").open.mean().mean())

    def overlap(rows):
        sizes = rows[["quarter", "region", "type"]].drop_duplicates().groupby("quarter").size()
        return sizes.index[sizes == 4]

    def estimate(rows, restricted=True, daily=False):
        # Full set of group indicators replaces the intercept and interaction.
        china = rows.region.eq("China")
        spec = rows.type.eq("specialist")
        design = np.column_stack([china & spec, ~china & spec, china & ~spec, ~china & ~spec,
                                  dummies(rows.multimodal), dummies(rows.quarter)])
        if daily:
            freq = rows.groupby(["firm", "date"]).row_id.transform("size")
            w = 1 / (freq * rows.groupby("firm").date.transform("nunique"))
        else:
            w = 1 / rows.groupby("firm").row_id.transform("size")
        y = rows.open - rows.unrestricted if restricted else rows.open
        coef = fit(design, y, w)
        return coef[0] - coef[1], coef[2] - coef[3]

    def interaction(rows, daily=False):
        s, d = estimate(rows, daily=daily)
        return s - d

    record("commonQ", len(overlap(main)))
    record("allQ", main.quarter.nunique())
    spec_gap, div_gap = estimate(main, restricted=False)
    record("primary_spec_gap", spec_gap)
    record("primary_div_gap", div_gap)
    record("missU", main.unrestricted.isna().sum())
    record("reducedM", sample.unrestricted.isna().sum())
    for minimum, group in [(2, sample), (5, main)]:
        observed = group.dropna(subset=["unrestricted"])
        prefix = f"rob{minimum}"
        record(prefix + "day", interaction(observed, daily=True))
        record(prefix + "language", interaction(observed[observed.Domain.eq("Language")]))
        record(prefix + "overlap", interaction(observed[observed.quarter.isin(overlap(observed))]))

    observed = main.dropna(subset=["unrestricted"])
    record("restrictFrac", 100 * estimate(observed)[0] / estimate(observed, restricted=False)[0])
    omissions = [interaction(observed[observed.firm.ne(name)]) for name in observed.firm.unique()]
    record("resmin", min(omissions))
    record("resmax", max(omissions))
    missing = main.unrestricted.isna()
    possibilities = []
    for assignment in product([0, 1], repeat=int(missing.sum())):
        main.loc[missing, "unrestricted"] = assignment
        possibilities.append(interaction(main))
    record("resLow", min(possibilities))
    record("resHigh", max(possibilities))

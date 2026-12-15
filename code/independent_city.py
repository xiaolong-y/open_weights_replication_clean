"""Sensitivity checks for city announcement dates from frozen release records."""
import numpy as np
import pandas as pd


def extra_city(read, record, fit, dummies, out):
    r = read("releases_enriched.csv")
    for field in ("checked_date", "documented_by", "milestone"):
        r[field] = pd.to_datetime(r[field])
    assert r.groupby("firm").city.nunique().eq(1).all()
    r["distance"] = (r.checked_date - r.milestone).dt.days
    record("maj", r.city.isin(["Beijing", "Hangzhou"]).sum())
    record("prior90", r.loc[r.open.eq(1) & r.distance.lt(-90), "firm"].nunique())

    # Collapse releases to publisher-days before forming equal-weight side means.
    eligible = r.loc[(r.documented_by < r.checked_date) & (r.documented_by < r.milestone)]
    def paired_days(span=365, lag=0, strict=False):
        use = eligible.distance.between(-span, -1) | eligible.distance.between(lag + 1, span)
        if strict:
            use &= eligible.confidence.eq("high")
        s = eligible.loc[use].copy()
        s["post"] = s.distance.gt(0).astype(int)
        days = s.groupby(["firm", "checked_date", "post"], as_index=False).open.mean()
        return days.loc[days.groupby("firm").post.transform("nunique").eq(2)]

    def changes(days):
        means = days.groupby(["firm", "post"]).open.mean().unstack()
        return 100 * (means[1] - means[0])

    def adjusted(days):
        quarter = days.checked_date.dt.to_period("Q")
        cols = np.column_stack([np.ones(len(days)), days.post, dummies(days.firm), dummies(quarter)])
        counts = days.groupby(["firm", "post"]).open.transform("size")
        return fit(cols, days.open, 1 / counts)[1]

    for tag, days in [("high", paired_days(strict=True)), ("half", paired_days(span=180)),
                      ("lag", paired_days(lag=90))]:
        record(tag + "_firms", days.firm.nunique())
        record(tag + "_days", len(days))
        record(tag + "_raw", changes(days).mean())
        record(tag + "_fe", adjusted(days))

    base = paired_days()
    record("risers", changes(base).gt(0).sum())
    omissions = [adjusted(base[base.firm.ne(name)]) for name in base.firm.unique()]
    record("tmin", min(omissions))
    record("tmax", max(omissions))

    # Attachment to a particular license can change even when overall access does not.
    for name, y in [("tag", eligible.unrestricted),("municipalR", eligible.open-eligible.unrestricted)]:
        sub=eligible.copy()
        sub["component"]=y
        q=base.merge(sub.groupby(["firm","checked_date"]).component.mean().reset_index(),
                     on=["firm","checked_date"],validate="1:1")
        assert len(q)==len(base) and q.component.notna().all()
        q["open"]=q.component
        record(name+"_raw",changes(q).mean())
        record(name+"_fe",adjusted(q))

"""Build the three model samples from the paper's frozen inputs.

Called by reproduce.sh after checking inputs. The 2026-12-12 Epoch frame retains all 3,738
input rows for the denominator in Table A1. The organization's category is a
lookup from the Epoch master extract, and publisher aliases reflect the study's
existing crosswalk. The date reviews are observational records, not additional
model launches. The separate service and weight records remain distinct.
"""
from pathlib import Path
import pandas as pd

DATA = Path("data")
US = "United States of America"
EU = set(("Austria Belgium Bulgaria Croatia Cyprus Czechia Denmark Estonia Finland "
          "France Germany Greece Hungary Ireland Italy Latvia Lithuania Luxembourg Malta "
          "Netherlands Poland Portugal Romania Slovakia Slovenia Spain Sweden").split())
EU.add("Czech Republic")


def read(name, key="row_id"):
    d = pd.read_csv(DATA / (name + ".csv"), keep_default_na=False, dtype=str)
    if key == "row_id":
        d[key] = d[key].astype(int)
    return d.set_index(key, verify_integrity=True)


def region(names):
    if not names:
        return "Unknown"
    c = {x.strip() for x in names.split(",")}
    if {"China", US} <= c:
        return "China+US"
    if c == {"China"}:
        return "China"
    if c == {US}:
        return "US"
    if c <= EU:
        return "EU27"
    return "Mixed" if len(c) > 1 or "Multinational" in c else "Other"


def release_panel(reviews):
    f = read("frame_20261212")
    scope = f.Domain.str.contains(r"(?:^|,)(?:Language|Multimodal)(?:,|$)")
    p = f[scope & f["Publication date"].between("2022-01-01", "2026-12-11")].copy()
    p.rename(columns={"Publication date": "date", "Model accessibility": "access"}, inplace=True)
    p["access"] = p.access.replace("", "Missing")
    p["region"] = p["Country (of organization)"].map(region)
    p["status"] = p.access.replace({"API access": "Closed", "Hosted access (no API)": "Closed",
                                    "Limited access": "Limited"}).replace(r"^Open weights.*", "Open", regex=True)
    assert p.status.eq("Open").equals(p["Open model weights?"].eq("Yes"))
    org = read("organization_types", "Organization")
    assert set(p.Organization) == set(org.index)
    p["org_category"] = p.Organization.map(org.org_category)
    p["publisher"] = p.Organization.map(org.publisher).replace("", pd.NA).fillna(p.Organization)
    p["source_date"], p["source_status"] = p.date, p.status
    p["evidence"], p["keep"] = "Epoch", True

    # A hosted offer does not demonstrate that the developer withheld weights.
    # Retain unresolved labels outside the open/closed analysis.
    hub = read("hub_review")
    evidence = read("new_evidence")
    for status, ids, label in [
        ("Open", hub.index[hub.decision == "open"], "research/links"),
        ("Hosted", reviews.index[reviews.review == "hosted"], "research/links"),
        (evidence.decision, evidence.index, "new_evidence"),
    ]:
        assert p.loc[ids, "status"].eq("Missing").all()
        p.loc[ids, "status"] = status
        p.loc[ids, "evidence"] = label
    for i, row in read("adjudications").iterrows():
        assert p.at[i, "Model"] == row.Model
        p.at[i, "evidence"] = "adjudications"
        if row.action == "Exclude":
            p.at[i, "keep"] = False
        elif row.action == "Conflict":
            p.at[i, "status"] = "Conflict"
        else:
            p.at[i, "date"] = pd.Timestamp(row.action).date().isoformat()
    p["classified"] = p.keep & p.status.isin(["Open", "Closed"])
    dates = pd.to_datetime(p.date)
    p["quarter"], p["year"] = dates.dt.to_period("Q").astype(str), dates.dt.year
    assert (len(f), len(p), p.keep.sum(), p.classified.sum()) == (3738, 1611, 1605, 1283)
    return p[["source_row", "Model", "date", "Domain", "Organization",
              "Country (of organization)", "access", "Open model weights?", "Notability criteria",
              "region", "status", "quarter", "year", "org_category", "source_status",
              "source_date", "publisher", "evidence", "keep", "classified"]]


def industry_sample(p):
    d = p[p.classified & p.region.isin(["China", "US"]) & p.org_category.eq("Industry")].copy()
    d["firm"] = d.publisher.replace({"Google Brain": "Google", "Google Research": "Google",
                                      "Alibaba DAMO Academy": "Alibaba", "IBM Research": "IBM",
                                      "Salesforce Research": "Salesforce"})
    d["count"] = d.groupby("firm").date.transform("size")
    k = d[d["count"] >= 2].sort_index().copy()
    k["type"] = k.firm.map(read("firm_coding", "firm").type)
    assert k.type.notna().all()
    # For a release on t, count only entries and publication days strictly before t.
    dates = k.groupby("firm").date
    k["days"] = dates.transform("nunique")
    k["prior_rows"] = dates.rank(method="min").astype(int) - 1
    k["prior_days"] = dates.rank(method="dense").astype(int) - 1
    k["pre26"] = k.year.lt(2026).groupby(k.firm).transform("sum")
    k["open"] = k.status.eq("Open").astype(int)
    k["unrestricted"] = k.access.eq("Open weights (unrestricted)").astype("Int64").mask(k.access.eq("Missing"))
    k["multimodal"] = k.Domain.str.contains("Multimodal").astype(int)
    assert len(k) == 738 and k.firm.nunique() == 56 and (k["count"] >= 5).sum() == 662
    return k["firm region date type count days prior_rows prior_days pre26 open unrestricted multimodal".split()]


def local_sample(p, k, reviews):
    r = k[k.region.eq("China") & k["count"].ge(5)].rename(columns={"type":"firm_type"}).copy()
    r = r.join(p[["Model","quarter","Domain","status","access"]])
    r = r.join(read("filers","firm")[["city","confidence","documented_by"]], on="firm")
    milestones = pd.read_csv(DATA / "milestones.csv")
    notices = milestones[milestones.clock.eq("milestone")].set_index("city", verify_integrity=True)
    r["milestone"] = r.city.map(notices.date)
    assert r.milestone.notna().all() and r.documented_by.notna().all()
    fields = read("release_fields")
    assert set(fields.index) <= set(r.index)
    r = r.join(fields).join(read("terms")[["terms_screen"]])
    r["code"] = r["Training code accessibility"].map(
        {"Unreleased":0,"Open (restricted use)":1,"Open source":1}).astype("Int64")
    r["no_approval"] = r.terms_screen.map({"no_approval_seen":1,"general_approval":0,
                                            "scale_or_provider":0,"upstream_threshold":0}).astype("Int64")
    r["screen_unrestrict"] = r.unrestricted
    # First-stage dates replace catalog dates where reviewed. The subsequent
    # review takes precedence, including checks that agree with catalog dates.
    r["audit_date"] = reviews.loc[reviews.review.eq("first"),"date"].reindex(r.index).fillna(r.date)
    r["date_check"] = reviews.loc[reviews.review.eq("second"),"date"]
    r["checked_date"] = r.date_check.fillna(r.audit_date)
    assert (r.checked_date != r.date).sum() == 26
    assert ((r.checked_date < r.milestone) != (r.date < r.milestone)).sum() == 2
    # Mirror the configuration screen in Appendix A.6 before matching derivatives.
    c = read("config_screen")
    assert r.loc[c.index,"open"].eq(1).all()
    age = (pd.to_datetime(c.created.str[:10]) - pd.to_datetime(r.loc[c.index,"date"])).dt.days
    match = (c.config_status.eq("200") & c.candidate.eq(c.resolved_id) & age.abs().le(90)
             & pd.to_numeric(c.size_ratio, errors="coerce").between(0.8,1.2))
    r = r.join(c.loc[match, ["candidate","revision"]])
    r["config_match"] = r.index.isin(c.index[match]).astype(int)
    r["config_match"] = r.config_match.astype("Int64").mask(r.open.eq(0))
    r["config_url"] = "https://huggingface.co/" + r.candidate + "/blob/" + r.revision + "/config.json"
    assert (len(r),r.firm.nunique(),r.open.sum(),r.config_match.sum()) == (272,14,210,103)
    cols = ["Model","firm","date","quarter","Domain","open","unrestricted","terms_screen","firm_type",
            "city","confidence","documented_by","milestone","multimodal","status","access",
            "Training code accessibility","expert_pool","experts_selected","candidate","revision","config_url",
            "audit_date","code","config_match","no_approval","screen_unrestrict","date_check","checked_date"]
    return r.sort_values(["firm","date","row_id"])[cols]


if __name__ == "__main__":
    dates = read("release_dates")
    p = release_panel(dates)
    k = industry_sample(p)
    r = local_sample(p,k,dates)
    for name, d in (("panel",p),("analysis_keys",k),("releases_enriched",r)):
        d.to_csv(DATA / (name+".csv"),lineterminator="\n")
        print(f"{name}: {len(d):,} rows")

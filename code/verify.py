"""Verify the numerical results and plot inputs after the R and Python runs."""
import argparse
import csv
from pathlib import Path

import numpy as np
import pandas as pd
import xlrd

from market_coverage import checked_eci


def check_charts():
    """Check vector marks and lettering separately from drawing fingerprints."""
    import fitz

    heights = {"frontier": 5.05, "market": 4.10, "rights": 4.08, "decomp": 3.38,
               "sequence": 4.38, "price": 3.10, "timing": 2.56}
    assert {f.stem for f in Path("figures").glob("*.pdf")} == set(heights)
    for name, height in heights.items():
        with fitz.open(Path("figures") / (name + ".pdf")) as chart:
            page = chart[0]
            assert len(chart) == 1 and not page.get_images()
            # Cairo truncates the dimensions to whole PDF points.
            np.testing.assert_array_equal(
                [page.rect.width, page.rect.height], np.floor([72*6.2075, 72*height]))
            assert page.get_fonts() and page.get_text().strip(), name
            for desc in page.get_fonts():
                assert "TimesNewRoman" in desc[3] and chart.extract_font(desc[0])[3]
                assert not any(style in desc[3] for style in ["Italic", "Bold"])
            for word in page.get_text("words"):
                assert page.rect.contains(fitz.Rect(word[:4])), (name, word)
            for obj in page.get_drawings():
                for field in ["color", "fill"]:
                    if obj.get(field):
                        assert np.ptp(obj[field]) < .00001, (name, field, obj[field])


parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument("--analysis-only", action="store_true",
                    help="Check the seven figure datasets without reading chart files.")
args = parser.parse_args()

def rows(path):
    with open(path, encoding="utf-8-sig", newline="") as f:
        return list(csv.DictReader(f))


def results(filename):
    records = rows(filename)
    keyed = {r["key"]: r for r in records}
    assert len(records) == len(keyed), f"Duplicate statistic in {filename}"
    assert all(np.isfinite(float(r["value"])) for r in records), filename
    return keyed


claims = results("outputs/claims.csv")
extra_claims = results("outputs/supplement.csv")
also = set()
def compare(key, value):
    np.testing.assert_allclose(value, float(claims[key]["value"]), atol=1e-7, rtol=1e-12, err_msg=key)
    also.add(key)

# Separate permission bounds over each publisher's entire portfolio.
k = pd.read_csv("data/analysis_keys.csv")
s = k[(k["count"] >= 5) & (k["type"] == "specialist")].copy()
terms = pd.read_csv("data/terms.csv")
assert set(terms.row_id) == set(s.loc[s.open == 1, "row_id"])
s = s.merge(terms[["row_id","firm","terms_screen"]], on=["row_id","firm"], how="left", validate="1:1")
assert (s.terms_screen.isna() == (s.open == 0)).all()
s["lo"] = s.terms_screen.isin(["scale_or_provider","upstream_threshold","general_approval"])
s["hi"] = s.lo | (s.terms_screen == "unresolved")
firms = s.groupby(["region","firm"])[["lo","hi"]].mean().reset_index()
for df, low, high in [(firms,"minGate","maxGate"), (firms[firms.firm!="Baichuan"],"noBmin","noBmax")]:
    rates = 100*df.groupby("region")[["lo","hi"]].mean()
    compare(low, rates.loc["China","lo"]-rates.loc["US","hi"])
    compare(high, rates.loc["China","hi"]-rates.loc["US","lo"])
restricted = s[(s.region=="China") & (s.open==1) & (s.unrestricted==0)]
compare("restrictedChina",len(restricted))
compare("gatefree",(restricted.terms_screen=="no_approval_seen").sum())
geo = pd.read_csv("outputs/geographies.csv")
for key, number in zip(["qone","med","qthree"],np.percentile(100*(geo["s.y"]-geo["s.x"]),[25,50,75])):
    compare(key,number)

# Recalculate publisher overlap and the raw municipal contributions independently.
links = rows("data/foreign_edges.csv")
outside = {i["publisher"] for i in links if i["origin"]!="China"}
inside = {i["publisher"] for i in links if i["origin"]=="China"}
compare("mixedBases",len(inside & outside))
compare("hubChina",sum(i["origin"]=="China" for i in links))
contrib = pd.read_csv("outputs/timing_contributions.csv").set_index("firm")
compare("checked_date_raw",contrib.contribution_pp.sum())
compare("fullUnits",contrib.loc[["Baidu","Zhipu","Moonshot"],"contribution_pp"].sum())
compare("fullDates",contrib.loc[["Baidu","Zhipu","Moonshot"],"before"].sum())

# Reopen the official worksheet. CNY amounts in the source are in units of 10,000.
sheet = xlrd.open_workbook("data/shenzhen_original.xls").sheet_by_index(0)
records = rows("data/shenzhen_awards.csv")
assert [int(r["row"]) for r in records] == [13,14,15,16]
for r in records:
    line = sheet.row_values(int(r["row"])-1)
    assert line[1:3] == [r["entity"],r["project"]]
    assert int(r["proposed_cny"]) == 10000*line[4]

panel = pd.read_csv("data/releases_enriched.csv")
assert panel.groupby("firm").milestone.nunique().eq(1).all()
dates = panel[["firm","milestone"]].drop_duplicates()
early = pd.read_csv("data/early.csv").merge(dates,on="firm",validate="m:1")
before = set(early.loc[(early.model_evidence==True) & (early.date >= "2022-01-01") &
                       (early.date < early.milestone), "firm"])
documented = set(panel.loc[(panel.open==1) & (panel.checked_date<panel.milestone),"firm"])
assert documented <= before
compare("corroborated",len(documented & before))
compare("broaderEarly",len(before))

assert set(panel.row_id) == set(k.loc[(k["count"] >= 5) & (k.region == "China"), "row_id"])
assert int(extra_claims["archOpen"]["value"]) == int(float(claims["cn5_open"]["value"]))
assert int(extra_claims["archLinks"]["value"]) == sum(
    int(extra_claims[key]["value"]) for key in ("archNCLinks", "archUnknown"))
parent = panel.set_index("candidate").loc["zai-org/GLM-4.7"]
assert (parent.expert_pool, parent.experts_selected) == (160, 8)
assert set(terms.loc[terms.terms_screen == "unresolved","row_id"]) == {771,1753}
assert set(terms.loc[terms.row_id.isin([23,118]),"terms_screen"]) == {"scale_or_provider"}
assert (len(links),len(inside|outside),len(inside)) == (242,37,27)
assert sum(link["family"]=="Qwen" for link in links)==160
assert len({link["publisher_country"] for link in links}) == 12

# Independently reconstruct all plotted values.
one=pd.read_csv("outputs/figure1.csv")
e=checked_eci(lambda name:pd.read_csv(Path("data")/name))
pd.testing.assert_frame_equal(e,pd.read_csv("outputs/eci_checked.csv"),check_dtype=False,check_exact=False,atol=1e-10)
dots=pd.read_csv("outputs/figure1_models.csv")
keys=["Model","date","Organization","eci"]
eligible=e[(e["Country (of organization)"]=="China")&(e["Accessibility group"]=="Open weights")&(e.date<="2026-12-11")]
assert len(dots)==57 and dots.publisher.nunique()==7 and (dots.Organization=="Alibaba").sum()==24
pd.testing.assert_frame_equal(dots[keys].sort_values(keys).reset_index(drop=True),eligible[keys].sort_values(keys).reset_index(drop=True))

for label,origin,access in [("China Open","China","Open weights"),("US Open","United States of America","Open weights"),("US Closed","United States of America","Closed weights")]:
    records=e[(e["Country (of organization)"]==origin)&(e["Accessibility group"]==access)]
    assert (records.date <= "2026-12-11").sum() == {
        "China Open":57,"US Open":48,"US Closed":119}[label]
    series=one[one.g==label].set_index("date").eci
    candidates=records[records.date<="2026-12-11"].groupby("date").eci.max().sort_index()
    steps=candidates.cummax()
    jumps=set(steps[(steps.diff()>0)&(steps.index>"2023-12-31")].index)
    assert set(series.index)==jumps|{"2023-12-31","2024-12-31","2025-12-31","2026-12-11"}
    for date,y in series.items():
        np.testing.assert_allclose(y,records[records.date<=date].eci.max())
    for ob in one[one.g==label].itertuples():
        match=records[(records.date==ob.source_date)&(records.Model==ob.model)]
        assert len(match)==1 and ob.source_date<=ob.date
        np.testing.assert_allclose([ob.eci,ob.eci_ci_low,ob.eci_ci_high],
                                   match.iloc[0][["eci","eci_ci_low","eci_ci_high"]].astype(float))
two=pd.read_csv("outputs/figure2.csv").set_index("firm").sort_index()
pub=k[k["count"]>=5]
assert len(pub)==662 and len(two)==30
unknown=pub.unrestricted.isna().groupby(pub.firm).sum().sort_index()
np.testing.assert_array_equal(two.unknown,unknown)
assert unknown.sum()==3
check=pub.fillna({"unrestricted":0}).groupby("firm")[["open","unrestricted"]].mean().sort_index()
assert two.index.equals(check.index)
np.testing.assert_allclose(two[["open","unrestricted"]],check)
np.testing.assert_array_equal(two["count"],pub.groupby("firm").size().sort_index())
membership = pub.groupby("firm")[["type","region"]].first()
pd.testing.assert_frame_equal(membership, two[["type","region"]])
assert tuple(two.loc["01.AI",["count","tagged"]])==(7,1)
assert round(two.loc["01.AI","open"]*7)==5
# Check the Alibaba counts against the Figure 3 portfolio.
ali=two.loc["Alibaba"]
total=int(ali["count"])
public=round(ali.open*total)
compare("aliAll",total)
compare("aliW",public)
# A different sample counts new models worldwide during 2026, before firm thresholds.
universe=pd.read_csv("data/panel.csv").query("keep and classified and year==2026 and status=='Open'")
excluded=universe.publisher.isin(["Alibaba","Alibaba DAMO Academy"])
assert universe.loc[excluded,"Model"].str.startswith("Qwen").all()
compare("aliQ26",excluded.sum())
others=universe[~excluded]
chinese=int(others.region.eq("China").sum())
compare("noaliCN",chinese)
compare("noaliN",len(others))
compare("cn_pct_2026_no_alibaba",100*chinese/len(others))
three=pd.read_csv("outputs/figure3.csv").set_index("firm").sort_index()
earliest=panel[panel.open==1].groupby(["firm","city","milestone"]).checked_date.min().reset_index()
earliest.loc[earliest.firm.str.startswith("KE Holdings"),"firm"]="Beike"
earliest=earliest.set_index("firm").sort_index()
assert three.index.equals(earliest.index)
assert (three[["city","milestone","checked_date"]]==earliest[["city","milestone","checked_date"]]).all().all()
np.testing.assert_array_equal(three.delta,(pd.to_datetime(earliest.checked_date)-pd.to_datetime(earliest.milestone)).dt.days)
assert three.event_delta.dropna().to_dict()=={"Zhipu":-307,"Baidu":-35,"Moonshot":-43}
# Intervals in Figure 4 use the 0.975 t quantile at G-1 degrees of freedom.
lines=pd.read_csv("outputs/plot_decomp.csv")
assert len(lines)==18 and not lines.duplicated(["firms","outcome","contrast"]).any()
for k,n,crit in [(5,30,2.045229642132703),(2,56,2.004044783289146)]:
    tab=pd.read_csv(f"outputs/matched_{k}.csv").set_index("outcome")
    for row in lines[lines.firms==n].itertuples():
        b=tab.loc[row.outcome,row.contrast]
        se=tab.loc[row.outcome,row.contrast+"_cr1"]
        np.testing.assert_allclose([row.b,row.se,row.lower,row.upper],[b,se,b-crit*se,b+crit*se])
# Figure 4 squares, circles and diamonds are beta, beta + delta and delta.
for _,frame in lines.groupby(["firms","outcome"]):
    by=frame.set_index("contrast").b
    np.testing.assert_allclose(by["spec_gap"]-by["div_gap"],by["interaction"],atol=1e-10)
# The traffic and timing panels take their numbers from the same results as A4 and A5.
markets=pd.read_csv("outputs/markets.csv").query('weights in ("open","closed")')
assert len(markets)==12
calls=pd.read_csv("data/usage.csv.gz")
f2=pd.read_csv("outputs/figure_markets.csv").set_index("market")
calls26=calls[calls.month.between(202605,202607)]
large=calls26.groupby("requester").total_m.sum().nlargest(10).index.tolist()
shown=large+["CHN","MAC"]
assert list(f2.index)==["World25","World26"]+shown+["Rest"]
for market,row in f2.iterrows():
    subset=calls26
    if market=="World25":
        subset=calls[calls.month.between(202505,202507)]
    elif market=="Rest":
        subset=calls26[~calls26.requester.isin(shown)]
    elif market!="World26":
        subset=calls26[calls26.requester==market]
    cn=(subset.origin=="China")&(subset.weights=="open")
    us=(subset.origin=="US")&(subset.weights=="closed")
    actual=[subset.total_m.sum()/1e6,subset.cost.sum()]
    for measure in ("total_m","cost"):
        actual.extend([100*subset.loc[mask,measure].sum()/subset[measure].sum() for mask in (cn,us)])
    np.testing.assert_allclose(row[["volume","total_cost","cnTok","usTok","cnCost","usCost"]].astype(float),actual,rtol=1e-11)
coverage=pd.read_csv("outputs/market_coverage.csv")
for yr,n in ((2025,239),(2026,243)):
    detail=coverage[(coverage.year==yr)&(coverage.scope=="gateway")]
    assert detail.market.nunique()==n
    cols=["total_m","completion_m","cost"]
    raw=calls[calls.month.between(100*yr+5,100*yr+7)]
    calc=raw.groupby(["requester","origin","weights"])[cols].sum().sort_index()
    got=detail.set_index(["market","origin","weights"])[cols].sort_index()
    pd.testing.assert_frame_equal(got,calc,check_names=False,check_dtype=False,atol=1e-9,rtol=1e-11)

timing=pd.read_csv("outputs/timing.csv").iloc[:5]
np.testing.assert_allclose(timing.raw,timing.post_pct-timing.pre_pct)
assert (timing.fe<0).sum()==4 and (timing.raw>0).all()
# Reconstruct the model-to-price crosswalk without using the R results as inputs.
pr=pd.read_csv("data/price_snapshot.csv").query("variant=='standard'").copy()
ec=e[e.date<="2026-12-11"].copy()
norm=lambda v:v.str.lower().str.replace("[^a-z0-9]","",regex=True)
pr["key"]=norm(pr.id.str.split("/").str[-1])
ec["key"]=norm(ec.Model)
clean=lambda v:v[v.key.ne("") & ~v.key.duplicated(keep=False)]
z=clean(ec).merge(clean(pr),on="key",validate="1:1")
z["group"]=z["Country (of organization)"]+" "+z["Accessibility group"]
z=z[z.group.isin(["China Open weights","United States of America Closed weights"]) &
    (z.prompt_per_million>0)&(z.completion_per_million>0)].copy()
z["price"]=(z.prompt_per_million*4+z.completion_per_million)/5
listings=pd.read_csv("outputs/price_listings.csv")
assert len(z)==91
pd.testing.assert_frame_equal(z[listings.columns].sort_values("id").reset_index(drop=True),listings,
                              check_dtype=False,check_exact=False,atol=1e-10)
z.date=pd.to_datetime(z.date)
specialists=set(s.firm)
summary=pd.read_csv("outputs/price_summary.csv")
for i,zsub in enumerate([z,z[z.Organization.replace({"Z.ai (Zhipu AI)":"Zhipu"}).isin(specialists)]]):
    c=zsub[zsub.group.str.startswith("China")]
    u=zsub[zsub.group.str.startswith("United")]
    cand=c.merge(u,how="cross",suffixes=("_c","_u"))
    cand["day_gap"]=(cand.date_c-cand.date_u).dt.days.abs()
    cand["score_gap"]=(cand.eci_c-cand.eci_u).abs()
    q=cand[(cand.day_gap<=180)&(cand.score_gap<=2)].sort_values(
          ["id_c","score_gap","day_gap","id_u"]).drop_duplicates("id_c").reset_index(drop=True)
    ratios=q.price_c/q.price_u
    obs=summary.iloc[i]
    assert (len(c),len(u),len(q),q.id_u.nunique(),int((ratios<1).sum()))==(
        obs.cn_n,obs.us_n,obs.pairs,obs.distinct_us,obs.cn_cheaper)
    np.testing.assert_allclose([c.price.median(),u.price.median(),ratios.median()],
                               [obs.cn_median,obs.us_median,obs.median_ratio])
    if i==0:
        price_pairs=pd.read_csv("outputs/price_pairs.csv")
        assert price_pairs.chinese_id.equals(q.id_c) and price_pairs.us_id.equals(q.id_u)
        np.testing.assert_allclose(price_pairs[["score_gap","day_gap"]],q[["score_gap","day_gap"]])
        np.testing.assert_allclose(price_pairs.ratio,ratios)

diagnostics = {r["key"]: float(r["value"]) for r in rows("outputs/revision_checks.csv")}
assert len(diagnostics) == 71
for k, key in [("raw", "checked_date_raw"), ("adjusted", "checked_date_fe"),
               ("pre_firms", "pre_open_firms"), ("pre_releases", "pre_open"),
               ("pre_90", "prior90"), ("pre_any_after_filing", "pre_open_firms_prior_location")]:
    np.testing.assert_allclose(diagnostics[k], float(claims[key]["value"]), atol=1e-7)
assert diagnostics["revenue_all"] == diagnostics["revenue_approval"] + diagnostics["revenue_branding"]
assert diagnostics["no_xl_pre_firms"] == diagnostics["dual_dates_pre_firms"] == 11

checks = [
    Path("outputs/verification.txt").read_text(encoding="utf-8").splitlines()[0],
    f"Additional checks of publication, permissions, usage, adaptation and timing: {len(also)}",
    "Matched all four proposed projects to the original worksheet.",
    f"Supplementary statistics checked in R and Python: {len(extra_claims)}.",
    f"API prices: {len(listings)} listings and {len(price_pairs)} matched pairs.",
    "Checked the data for all seven figures, including 57 Chinese open models, "
    "30 publishers, 15 market aggregates and 482 location-periods.",
]
if not args.analysis_only:
    check_charts()
    checks.append("Checked all seven grayscale vector charts and their embedded fonts.")
print("\n".join(checks))
Path("audit/build_checks.txt").write_text("\n".join(checks) + "\n", encoding="utf-8")

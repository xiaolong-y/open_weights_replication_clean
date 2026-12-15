"""Independent checks of new comparisons, reconstructed from source rows."""
from itertools import product

import numpy as np
import pandas as pd


def extra_appendix(read, record, sample):
    raw=read("panel.csv")
    base=raw[raw.keep]
    record("nonPublic", (base.classified & base.status.eq("Closed")).sum())
    record("residualN", (~base.classified & base.status.ne("Unreleased")).sum())
    y=base[base.status.eq("Open") & base.classified & base.year.eq(2026)]
    assert y.publisher.notna().all()
    for tag,grp in [("batch",y),("thin",y.loc[y.publisher.ne("Alibaba")])]:
        units=grp.groupby(["date","publisher"]).region.first()
        record(tag+"N",len(units))
        record(tag+"China",units.eq("China").sum())
        record(tag+"Pct",units.eq("China").mean()*100)
    from market_coverage import checked_eci
    e=checked_eci(read)
    for key,country in [("China","China"),("US","United States of America")]:
        m=e.loc[e.date.le("2026-12-11") & e["Accessibility group"].eq("Open weights") &
                e["Country (of organization)"].eq(country)].nlargest(1,"eci").iloc[0]
        record("eciLo"+key,m.eci_ci_low)
        record("eciHi"+key,m.eci_ci_high)
    u=read("usage.csv.gz")
    record("marketN",len(u))
    record("hostN",len(read("cn_hosts.csv.gz")))
    u=u.loc[u.month.between(202605,202607) & u.is_geo.eq(1) &
            ~u.requester.isin(["USA","HKG","MAC","CHN"])]
    groups=u.groupby("requester").total_m.sum().nlargest(2)
    assert set(groups.index)=={"DEU","SGP"}
    record("topMarketShare",100*groups.sum()/u.total_m.sum())
    rest=u[~u.requester.isin(groups.index)]
    for source,label in [("total_m","tokens_pct"),("cost","cost_pct")]:
        weights=100*rest.groupby(["weights","origin"])[source].sum()/rest[source].sum()
        assert int(weights.rank(ascending=False).loc["open","China"]) == (1 if source=="total_m" else 2)
        record("lessCN"+label,weights.loc["open","China"])
        record("lessUS"+label,weights.loc["closed","US"])
    z=read("releases_enriched.csv")
    switched=z.loc[np.sign((pd.to_datetime(z.date)-pd.to_datetime(z.milestone)).dt.days) !=
                   np.sign((pd.to_datetime(z.checked_date)-pd.to_datetime(z.milestone)).dt.days)]
    assert set(switched.Model.str.split(" ").str[0])=={"Qwen2-Audio","ERNIE-4.5-VL-424B-A47B"}
    record("dateSwitch",len(switched))
    t=read("terms.csv")
    record("licenseN",len(t))
    record("unresolvedN",t.terms_screen.eq("unresolved").sum())
    record("parentN",t.terms_screen.eq("upstream_threshold").sum())
    # Compute all 512 assignments of the nine uncertain flags, including closed zeros.
    s=sample[(sample["count"]>=5)&sample.type.eq("specialist")].set_index("row_id").copy()
    s["screen"]=t.set_index("row_id").terms_screen
    s["gate"]=s.screen.isin(["general_approval","scale_or_provider"]).astype(float)
    uncertain=s.screen.isin(["unresolved","upstream_threshold"])
    assert uncertain.sum()==9
    for prefix,group in [("wide",s),("wideOut",s[s.firm!="Baichuan"])]:
        sign=np.where(group.region.eq("China"),1,-1)
        weight=sign*100/group.groupby("region").firm.transform("nunique")/group.groupby("firm").firm.transform("size")
        vary=weight.loc[uncertain.reindex(group.index)]
        scenarios=np.asarray(list(product((0,1),repeat=len(vary))))
        gaps=weight@group.gate + scenarios@vary.to_numpy()
        record(prefix+"Low",gaps.min())
        record(prefix+"High",gaps.max())

    frame=read("frame_20261212.csv")
    record("frameN",len(frame))
    eligible=frame[frame["Publication date"].between("2022-01-01","2026-12-11") &
                   frame.Domain.str.contains(r"(?:^|,)(?:Language|Multimodal)(?:,|$)",na=False)]
    assert set(eligible.row_id)==set(raw.row_id)
    exc=read("adjudications.csv").query("action=='Exclude'")
    assert set(exc.row_id)==set(raw.loc[~raw.keep,"row_id"])
    # Baseline without a minimum size. Use the same aliases as in check.catalogue.
    companies=base[base.classified & base.org_category.eq("Industry") & base.region.isin(["US","China"])].copy()
    companies["firm"]=companies.publisher.replace({"Google Brain":"Google","Google Research":"Google",
                              "IBM Research":"IBM","Alibaba DAMO Academy":"Alibaba","Salesforce Research":"Salesforce"})
    companies["open"]=companies.status.eq("Open")
    p=companies.groupby(["region","firm"]).open.agg(["size","mean"])
    for m in (1,2,5):
        d=p[p["size"].ge(m)].groupby(level=0)["mean"].agg(["size","mean"])
        vals=(d.loc["China","size"],d.loc["US","size"],100*d.loc["China","mean"],100*d.loc["US","mean"],
              100*(d.loc["China","mean"]-d.loc["US","mean"]))
        for attr,value in zip(["cn","us","cnshare","usshare","gap"],vals):
            record(f"entry{m}{attr}",value)

    # Reconstruct the foreign parent counts by matching original organization prefixes.
    e = read("foreign_edges.csv")
    assert e.child.is_unique and (e.precedes_parent == 0).all()
    cn = e.parent.str.lower().str.startswith(("qwen/","deepseek-ai/","zai-org/","thudm/","moonshotai/"))
    assert (cn == e.origin.eq("China")).all()
    for lab, group in [("hub",e),("roster",e[pd.to_datetime(e.created_at)>=pd.to_datetime(e.first_roster_date)])]:
        china = group[cn.loc[group.index]]
        record(lab+"N",len(group))
        record(lab+"Publishers",group.publisher.nunique())
        record(lab+"Countries",group.publisher_country.nunique())
        record(lab+"China",len(china))
        record(lab+"Using",china.publisher.nunique())
        record(lab+"Locations",china.publisher_country.nunique())
        record(lab+"Qwen",china.parent.str.lower().str.startswith("qwen/").sum())
    cards=read("card_checks.csv")
    checked=cards.merge(e, on=["child","parent"],validate="1:1")
    assert len(checked)==len(cards)
    sea=checked[(checked.publisher=="aisingapore")&(checked.parent=="Qwen/Qwen3-32B")]
    record("seaB",float(sea.anchor.item().split("B")[0]))

    t=pd.to_datetime(z.checked_date)
    m=pd.to_datetime(z.milestone)
    f=pd.to_datetime(z.documented_by)
    selected=(f<t)&(f<m)&(abs((t-m).dt.days).between(1,365))
    d=z.loc[selected].assign(after=(t>m)[selected])
    pairs=d.groupby(["firm","after","checked_date"]).open.mean()
    means=pairs.groupby(level=[0,1]).mean().unstack().dropna()
    changes=100*(means[True]-means[False])
    full=changes.index[changes==100]
    record("fullN",len(full))
    record("fullDates",len(pairs.loc[pairs.index.get_level_values(0).isin(full) & ~pairs.index.get_level_values(1)]))
    record("fullUnits",changes.loc[full].sum()/len(changes))
    record("fullFrac",100*changes.loc[full].sum()/changes.sum())
    record("elseChange",changes.drop(index=full).mean())

    many = e.groupby("publisher").size().loc[lambda v: v > 1].index
    on_cn = set(e.loc[cn,"publisher"])
    record("repeatChina",len(on_cn.intersection(many)))
    record("mixedBases",len(on_cn.intersection(e.loc[~cn,"publisher"])))

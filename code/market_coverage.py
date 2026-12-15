"""Validate all OECD requester strata, the ECI overlay and calendar diagnostics."""
import json
from pathlib import Path
import numpy as np
import pandas as pd


def checked_eci(read):
    e = read("eci_20261212.csv")
    p = read("panel.csv")
    p = p[p.keep & p.classified & p.status.eq("Open") & p.region.isin(["US", "China"])]
    # Exact links only. Never transfer an access tag from a similarly named hosted edition.
    e["region"] = e["Country (of organization)"].replace({"United States of America":"US"})
    m = e[e["Accessibility group"].eq("Other") & e.region.isin(["US", "China"])]
    hits = m.reset_index().merge(p, on=["Model","date","region"], validate="1:1")
    assert set(hits.Model) == {"Qwen4-35B-A3B", "INTELLECT-1"}
    e.loc[hits["index"], "Accessibility group"] = "Open weights"
    return e.drop(columns="region")


def check_coverage(read,record):
    a=read("usage.csv.gz")
    h=read("cn_hosts.csv.gz")
    fields=["total_m","completion_m","cost"]
    base=json.loads(Path("data/oecd_monthly.json").read_text())["data"]["o2__openrouter"]["tokens_and_costs"]
    totals=pd.DataFrame(base).set_index("month").sort_index()
    raw=a.groupby("month")[fields].sum()
    assert raw.index.equals(totals.index) and len(raw)==19
    np.testing.assert_allclose(raw,totals[["total_tokens","completion_tokens","upstream_usage"]],atol=1.1e-6,rtol=0)
    assert not a.requester.eq("ALL").any() and set(a.loc[a.is_geo==0,"requester"])=={"Kosovo","Unknown","International waters"}
    record("mainJune",a.loc[(a.month==202606)&(a.requester=="CHN"),"total_m"].sum()/30000)
    for y in [2025,2026]:
        f=lambda x:x[x.month.between(y*100+5,y*100+7)]
        d=f(a)
        host=f(h).query("weights == 'open'")
        for code,key in [("USA","USA"),("CHN","Main"),("HKG","HK"),("MAC","MO")]:
            sub=d[d.requester==code]
            record(f"{key}traffic{y}",100*sub.total_m.sum()/d.total_m.sum())
            record(f"{key}volume{y}",sub.total_m.sum()/1e6)
            for k in ['total_m','cost']:
                record(f"{key}co{k}{y}",100*sub[(sub.origin=="China")&(sub.weights=="open")][k].sum()/sub[k].sum())
        record(f"worldT{y}",d.total_m.sum()/1e6)
        record(f"worldUSD{y}",d.cost.sum()/1e6)
        record(f"worldCells{y}",len(d))
        for z in ['China','US']:
            record(f"worldHost{z}{y}",100*host.loc[host.host==z,"total_m"].sum()/host.total_m.sum())
        for k in fields:
            op=d[d.weights.eq("open")]
            record(f"worldWithin{k}{y}",100*op.loc[op.origin=="China",k].sum()/op[k].sum())
            for origin in ["China","US","Other"]:
                for weight in ["open","closed"]:
                    group=d[(d.origin==origin)&(d.weights==weight)]
                    record(f"world{origin}{weight}{k}{y}",100*group[k].sum()/d[k].sum())
        co=d.query("origin=='China' and weights=='open'")
        uc=d.query("origin=='US' and weights=='closed'")
        record(f"worldPriceRatio{y}",(uc.cost.sum()/uc.total_m.sum())/(co.cost.sum()/co.total_m.sum()))
    # Decompose the raw average by predicting calendar effects on the same
    # publisher-days. The fitted component is not an external trend estimate.
    r=read('releases_enriched.csv')
    r['delta']=(pd.to_datetime(r.checked_date)-pd.to_datetime(r.milestone)).dt.days
    r=r[(r.documented_by<r.milestone)&(r.documented_by<r.checked_date)&r.delta.abs().between(1,365)]
    s=r.groupby(['firm','checked_date'],as_index=False).agg(y=('open','mean'),post=('delta','first'))
    s['post']=(s.post>0).astype(int)
    s=s[s.groupby('firm').post.transform('nunique')==2].copy()
    s['q']=pd.to_datetime(s.checked_date).dt.to_period("Q").astype(str)
    assert s.groupby(["firm","q"]).post.nunique().max()==1
    w=(1/s.groupby(["firm","post"]).y.transform("size"))**.5
    q=pd.get_dummies(s.q,dtype=float,drop_first=True)
    X=pd.concat([pd.get_dummies(s.firm,dtype=float),q,s.post],axis=1)
    b,_,rank,_=np.linalg.lstsq(X.mul(w,axis=0),s.y*w*100,rcond=None)
    assert rank==X.shape[1]
    s['time']=q@b[-q.shape[1]-1:-1]
    record('fittedTime',s.groupby(['firm','post']).time.mean().unstack().diff(axis=1)[1].mean())
    record('firmquarters',s.groupby(['firm','q']).ngroups)
    for flag in [0,1]:
        d=s[(s.q=='2025Q2') & (s.post==flag)]
        record(f"spring{flag}",len(d))
        if flag==0: assert d.firm.tolist()==['MiniMax']
    # Reconstruct the grouped publisher independently of the Figure 3 crosswalk.
    p=read('panel.csv')
    z=p[p.keep & p.classified & p.region.eq('China') & p.org_category.eq('Industry')
        & p.publisher.isin(['Alibaba','Alibaba DAMO Academy'])]
    record('aliAll',len(z))
    record('aliW',(z.status=='Open').sum())
    record('aliQ26',len(z[z.status.eq('Open')&z.Model.str.startswith('Qwen')&z.year.eq(2026)]))

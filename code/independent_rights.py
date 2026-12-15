"""Rebuild the rights table and the permission comparisons without R outputs."""
import pandas as pd
import numpy as np
import xlrd


def extra_rights(sample, read, record):
    x = sample[sample["count"].ge(5)]
    f = x[x.region=="China"]
    record("cn5_firms", f.firm.nunique())
    record("cn5_rate", f.open.mean()*100)
    r = read("releases_enriched.csv").set_index("row_id")
    weights = f[f.open==1].set_index("row_id")
    code = r.loc[weights.index, "Training code accessibility"]
    supplied = code.map({"Open (restricted use)":1, "Open source":1, "Unreleased":0})
    terms = read("terms.csv").set_index("row_id")
    assert terms.index.is_unique
    a = x[x.type.eq("specialist")].set_index("row_id").copy()
    assert set(a[a.open==1].index)==set(terms.index)
    a["flag"] = terms.terms_screen
    a["perm"] = a.flag.map({"general_approval":0,"scale_or_provider":0,"upstream_threshold":0,"no_approval_seen":1})
    a["restricted"] = a.open-a.unrestricted
    cn = a[(a.open==1)&(a.region=="China")]
    us = a[(a.open==1)&(a.region=="US")]
    assert cn.perm.equals(r.loc[cn.index,"no_approval"])
    for name, col in [("unrestricted",weights.unrestricted), ("code", supplied), ("no_approval",cn.perm)]:
        prefix = f"cn5_open_{name}_"
        record(prefix+"missing", col.isna().sum())
        record(prefix+"pct", col.mean()*100)
        record(prefix+"lower", col.fillna(0).mean()*100)
        record(prefix+"upper", col.fillna(1).mean()*100)
    record("t_restricted", code.eq("Open (restricted use)").sum())
    record("held", (weights.unrestricted.eq(1)&supplied.eq(0)).sum())
    record("joint", (weights.unrestricted.eq(1)&supplied.eq(1)).sum())
    record("reviewDen",len(cn))
    record("bothknown", len(cn.dropna(subset=["unrestricted","perm"])))
    record("noncomChina",cn.access.eq("Open weights (non-commercial)").sum())
    record("restrictedChina",cn.restricted.sum())
    record("gate",cn.perm.eq(0).sum())
    record("gatefree",(cn.restricted.eq(1)&cn.perm.eq(1)).sum())
    record("contradict",(cn.unrestricted.eq(1)&cn.perm.eq(0)).sum())
    record("gatesUS",us.perm.eq(0).sum())
    record("upUS",us.flag.eq("upstream_threshold").sum())
    record("openUS",len(us))
    for label,n in cn.flag.value_counts().items():
        record(label,n)
    # Enumerate the four possible assignments instead of using the endpoints formula.
    unresolved = a.index[a.flag.eq("unresolved")]
    assert len(unresolved)==2
    runs = []
    for v1 in [0,1]:
        for v2 in [0,1]:
            a["approval"] = a.perm.eq(0).astype(int)
            a.loc[unresolved, "approval"] = [v1,v2]
            firm = a.groupby(["region","firm"])[["approval","restricted"]].mean().reset_index()
            rates = firm.groupby("region")[["approval","restricted"]].mean()*100
            reduced = firm[firm.firm!="Baichuan"].groupby("region").approval.mean()*100
            usvalue = rates.at["US","approval"]
            cnvalue = rates.at["China","approval"]
            runs.append([cnvalue,usvalue,cnvalue-usvalue,reduced.China-reduced.US])
    record("rawR",rates.at["China","restricted"]-rates.at["US","restricted"])
    for i, (lo,hi) in enumerate([("loChina","hiChina"),("loUS","hiUS"),("minGate","maxGate"),("noBmin","noBmax")]):
        record(lo,min(np.asarray(runs)[:,i]))
        record(hi,max(np.asarray(runs)[:,i]))
    awards = xlrd.open_workbook("data/shenzhen_original.xls").sheet_by_index(0)
    col = awards.col_values(4,start_rowx=12,end_rowx=16)
    record("awardrows",len(col))
    record("awardtotal",sum(col)/100)
    early = read("early.csv")
    prior = r.loc[(r.open==1)&(r.checked_date<r.milestone)]
    starts = r.groupby("firm").milestone.first()
    before = early.loc[early.model_evidence & early.date.ge("2022-01-01") &
                       early.date.lt(early.firm.map(starts))]
    record("corroborated",len(set(prior.firm)&set(before.firm)))
    record("broaderEarly",before.firm.nunique())

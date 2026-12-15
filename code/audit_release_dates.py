"""Two publisher-date sensitivities to the frozen municipal panel.

Qwen-7B: August 3 log at https://github.com/QwenLM/Qwen (data/early.csv).
DeepSeek: https://api-docs.deepseek.com/news/news250120/ announces all six
R1 distillations on January 20, 2025. The frozen panel moves one to Jan 20
and retains January 22 for the other five. These are sensitivities only.
"""
import pandas as pd
import numpy as np

panel = pd.read_csv("data/releases_enriched.csv")
q = panel.Model.eq("Qwen-7B")
r = panel.Model.str.startswith("DeepSeek-R1-Distill-")
assert q.sum() == 1 and r.sum() == 6
source = pd.read_csv("data/early.csv")
q_date = source.loc[source.model.eq("Qwen-7B"), "date"].item()
assert q_date == "2023-08-03"
results = []
for use_q, use_r in [(False,False),(True,False),(False,True),(True,True)]:
    df = panel.copy()
    if use_q:
        df.loc[q, "checked_date"] = q_date
    if use_r:
        df.loc[r, "checked_date"] = "2025-01-20"
    for col in ["documented_by", "milestone", "checked_date"]:
        df[col] = pd.to_datetime(df[col])
    df["gap"] = (df.checked_date-df.milestone).dt.days
    keep = (df.documented_by < df.checked_date) & (df.documented_by < df.milestone) & df.gap.abs().between(1,365)
    s = df.loc[keep].copy()
    s["post"] = (s.gap > 0).astype(int)
    s = s[s.groupby("firm").post.transform("nunique").eq(2)]
    d = s.groupby(["firm","checked_date","post"],as_index=False).open.mean()
    qtr = d.checked_date.dt.to_period("Q")
    w = d.groupby(["firm","post"]).open.transform("size") ** (-0.5)
    x = pd.concat([d["post"],pd.get_dummies(d.firm,dtype=float),
                   pd.get_dummies(qtr,drop_first=True,dtype=float)],axis=1)
    b = np.linalg.lstsq(x.mul(w,axis=0),d.open*w*100,rcond=None)[0]
    raw = d.groupby(["firm","post"]).open.mean().unstack().diff(axis=1)[1].mean()*100
    results.append(dict(qwen_date=use_q,r1_date=use_r,rows=len(s),days=len(d),
                        firms=d.firm.nunique(),raw=raw,adjusted=b[0]))
tab = pd.DataFrame(results)
baseline = pd.read_csv("outputs/timing.csv").iloc[0]
np.testing.assert_allclose(tab.raw.iloc[0],baseline["raw"])
np.testing.assert_allclose(tab.adjusted.iloc[0],baseline["fe"])
tab.to_csv("outputs/alternate_release_dates.csv", index=False)
print(tab.to_string(index=False))

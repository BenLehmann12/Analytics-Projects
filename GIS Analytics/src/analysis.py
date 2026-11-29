"""Step 2 - answer the project's research questions and run the statistics.

Reads data/processed/*, writes outputs/tables/*.csv, outputs/tables/stats.json,
outputs/findings.md and data/processed/precincts_analyzed.csv (used by the visuals).

Research questions
  Q1  Who won, and by how much - statewide and by county - in 2022 vs 2026?
  Q2  Where are the most Democratic and most Republican places (precincts / towns / counties)?
  Q3  Where are the most purple places, and are they consistently purple?
  Q4  Where did the electorate shift between 2022 and 2026, and did any precincts flip?
  Q5  Did turnout growth and the Unenrolled (third-party) ticket explain the shifts?
  Q6  Does the shift depend on how partisan a place was, or how dense it is?
  Q7  Are the shifts spatially clustered? (Moran's I / LISA hot-spots)
  Q8  What kinds of places exist? (k-means precinct archetypes)
"""
import json
from pathlib import Path

import geopandas as gpd
import numpy as np
import pandas as pd
import statsmodels.api as sm
from esda.moran import Moran, Moran_Local
from libpysal.weights import KNN, lag_spatial
from scipy import stats
from sklearn.cluster import KMeans
from sklearn.preprocessing import StandardScaler

ROOT = Path(__file__).resolve().parents[1]
PROC, TAB = ROOT / "data/processed", ROOT / "outputs/tables"
TAB.mkdir(parents=True, exist_ok=True)

# ---- definitions used throughout (change here to re-run the whole project) -------------------
PURPLE_BAND = (0.45, 0.55)      # two-party Democratic share counted as "purple"
LEAN_BANDS = [(0.0, 0.35, "Strong R"), (0.35, 0.45, "Lean R"), (0.45, 0.55, "Purple"),
              (0.55, 0.65, "Lean D"), (0.65, 1.01, "Strong D")]
MIN_VOTES_PRECINCT = 200        # ignore tiny precincts in rankings (noisy)
MIN_VOTES_TOWN = 1000
N_CLUSTERS = 5
RNG = 42


def lean(share):
    for lo, hi, name in LEAN_BANDS:
        if lo <= share < hi:
            return name
    return np.nan


def wmean(x, w):
    m = x.notna() & w.notna()
    return float(np.average(x[m], weights=w[m]))


def wcorr(x, y, w):
    m = x.notna() & y.notna() & w.notna()
    x, y, w = x[m].values, y[m].values, w[m].values
    mx, my = np.average(x, weights=w), np.average(y, weights=w)
    cov = np.average((x - mx) * (y - my), weights=w)
    return float(cov / np.sqrt(np.average((x - mx) ** 2, weights=w) * np.average((y - my) ** 2, weights=w)))


def main():
    P = gpd.read_file(PROC / "precincts.geojson")
    T = pd.read_csv(PROC / "towns.csv")
    C = pd.read_csv(PROC / "counties.csv")
    out, find = {}, []

    # ------------------------------------------------------------------ Q1 statewide + county
    sw = {}
    for y in (2022, 2026):
        d, r, t, tot = (P[f"{k}_{y}"].sum() for k in ("dem", "rep", "third", "total"))
        sw[y] = dict(dem=int(d), rep=int(r), third=int(t), total=int(tot),
                     dem_pct=d / tot * 100, rep_pct=r / tot * 100, third_pct=t / tot * 100,
                     two_party_dem=d / (d + r) * 100, margin_pts=(d - r) / tot * 100,
                     margin_votes=int(d - r))
    out["statewide"] = sw
    find.append(f"**Statewide.** 2022: Democrat {sw[2022]['dem_pct']:.1f}% vs Republican {sw[2022]['rep_pct']:.1f}% "
                f"(margin {sw[2022]['margin_pts']:+.1f} pts, {sw[2022]['margin_votes']:+,} votes). "
                f"2026: Democrat {sw[2026]['dem_pct']:.1f}% vs Republican {sw[2026]['rep_pct']:.1f}% "
                f"(margin {sw[2026]['margin_pts']:+.1f} pts, {sw[2026]['margin_votes']:+,} votes). "
                f"The Unenrolled ticket rose from {sw[2022]['third_pct']:.1f}% to {sw[2026]['third_pct']:.1f}%. "
                f"Total ballots in the joined data grew {sw[2026]['total'] / sw[2022]['total'] - 1:+.1%}.")

    C = C.sort_values("dem_share_2026", ascending=False)
    C[["county", "n_precincts", "total_2022", "total_2026", "dem_share_2022", "dem_share_2026",
       "margin_2022", "margin_2026", "dem_swing", "margin_swing", "turnout_change", "third_pct_2026"]
      ].to_csv(TAB / "county_summary.csv", index=False)

    # ------------------------------------------------------------------ classify
    for y in (2022, 2026):
        P[f"lean_{y}"] = P[f"dem_share_{y}"].map(lean)
        T[f"lean_{y}"] = T[f"dem_share_{y}"].map(lean)
    P["purple_both"] = (P.lean_2022 == "Purple") & (P.lean_2026 == "Purple")
    P["purple_any"] = (P.lean_2022 == "Purple") | (P.lean_2026 == "Purple")
    T["purple_both"] = (T.lean_2022 == "Purple") & (T.lean_2026 == "Purple")
    P["abs_swing"] = P["dem_swing"].abs()
    P["log_density"] = np.log10(P["pop_density"].clip(lower=1))
    P["third_change"] = P["third_pct_2026"] - P["third_pct_2022"]
    P["dem_pct_change"] = (P.dem_2026 / P.total_2026 - P.dem_2022 / P.total_2022) * 100
    P["rep_pct_change"] = (P.rep_2026 / P.total_2026 - P.rep_2022 / P.total_2022) * 100

    # ------------------------------------------------------------------ Q2 / Q3 rankings
    big_p = P[(P.total_2022 >= MIN_VOTES_PRECINCT) & (P.total_2026 >= MIN_VOTES_PRECINCT)]
    cols_p = ["WP_NAME", "county", "total_2026", "dem_share_2022", "dem_share_2026", "dem_swing"]
    big_p.nlargest(25, "avg_dem_share")[cols_p].to_csv(TAB / "top_dem_precincts.csv", index=False)
    big_p.nsmallest(25, "avg_dem_share")[cols_p].to_csv(TAB / "top_rep_precincts.csv", index=False)
    purple = big_p.assign(dist=(big_p.avg_dem_share - 0.5).abs()).nsmallest(25, "dist")
    purple[cols_p].to_csv(TAB / "most_purple_precincts.csv", index=False)

    bt = T[(T.total_2022 >= MIN_VOTES_TOWN) & (T.total_2026 >= MIN_VOTES_TOWN)].copy()
    cols_t = ["town", "county", "total_2026", "dem_share_2022", "dem_share_2026", "dem_swing", "margin_2026"]
    bt.nlargest(20, "avg_dem_share")[cols_t].to_csv(TAB / "top_dem_towns.csv", index=False)
    bt.nsmallest(20, "avg_dem_share")[cols_t].to_csv(TAB / "top_rep_towns.csv", index=False)
    bt.assign(dist=(bt.avg_dem_share - 0.5).abs()).nsmallest(20, "dist")[cols_t].to_csv(
        TAB / "most_purple_towns.csv", index=False)
    bt.nlargest(20, "dem_swing")[cols_t].to_csv(TAB / "biggest_dem_swing_towns.csv", index=False)
    bt.nsmallest(20, "dem_swing")[cols_t].to_csv(TAB / "biggest_rep_swing_towns.csv", index=False)
    bt.nlargest(20, "turnout_change")[cols_t + ["turnout_change"]].to_csv(
        TAB / "biggest_turnout_growth_towns.csv", index=False)

    # composition of the electorate by lean category (how many voters live in each type of precinct)
    comp = []
    for y in (2022, 2026):
        g = P.groupby(f"lean_{y}").agg(precincts=("OBJECTID", "size"), ballots=(f"total_{y}", "sum")).reset_index()
        g.columns = ["category", "precincts", "ballots"]
        g["share_of_ballots"] = g.ballots / g.ballots.sum() * 100
        g["year"] = y
        comp.append(g)
    comp = pd.concat(comp)
    comp.to_csv(TAB / "lean_composition.csv", index=False)
    order = [b[2] for b in LEAN_BANDS]
    c22 = comp[comp.year == 2022].set_index("category").reindex(order)
    c26 = comp[comp.year == 2026].set_index("category").reindex(order)
    out["purple"] = dict(
        precincts_2022=int(c22.loc["Purple", "precincts"]), precincts_2026=int(c26.loc["Purple", "precincts"]),
        both=int(P.purple_both.sum()),
        ballots_share_2022=float(c22.loc["Purple", "share_of_ballots"]),
        ballots_share_2026=float(c26.loc["Purple", "share_of_ballots"]),
        towns_purple_both=int(T.purple_both.sum()))
    find.append(f"**Purple places.** Using a {PURPLE_BAND[0]:.0%}-{PURPLE_BAND[1]:.0%} two-party Democratic band, "
                f"{out['purple']['precincts_2022']} precincts were purple in 2022 and {out['purple']['precincts_2026']} in 2026 "
                f"({out['purple']['both']} in both years), holding {out['purple']['ballots_share_2022']:.1f}% and "
                f"{out['purple']['ballots_share_2026']:.1f}% of ballots. {out['purple']['towns_purple_both']} towns were purple both years.")

    # transition matrix of lean categories (precinct counts and votes) - feeds the Sankey
    tm = pd.crosstab(P.lean_2022, P.lean_2026).reindex(index=order, columns=order, fill_value=0)
    tm.to_csv(TAB / "lean_transition_precincts.csv")
    changed = int((P.lean_2022 != P.lean_2026).sum())
    out["lean_changed_precincts"] = changed

    # ------------------------------------------------------------------ Q4 shifts and flips
    w = P.total_2026
    swing_w = wmean(P.dem_swing, w)
    t_stat, p_val = stats.ttest_rel(P.dem_share_2026, P.dem_share_2022, nan_policy="omit")
    wil = stats.wilcoxon(P.dem_share_2026.dropna() - P.dem_share_2022.reindex(P.dem_share_2026.dropna().index))
    out["swing"] = dict(
        weighted_mean_swing_pts=swing_w, median_swing_pts=float(P.dem_swing.median()),
        pct_precincts_toward_dem=float((P.dem_swing > 0).mean() * 100),
        paired_t=float(t_stat), paired_t_p=float(p_val), wilcoxon_p=float(wil.pvalue),
        flipped_total=int(P.flipped.sum()),
        flipped_r_to_d=int(((P.winner_2022 == "Republican") & (P.winner_2026 == "Democratic")).sum()),
        flipped_d_to_r=int(((P.winner_2022 == "Democratic") & (P.winner_2026 == "Republican")).sum()))
    # (bootstrap CI is computed just below; the finding text is written after it)
    P[P.flipped][["WP_NAME", "county", "total_2026", "dem_share_2022", "dem_share_2026", "winner_2022", "winner_2026"]
                 ].sort_values("total_2026", ascending=False).to_csv(TAB / "flipped_precincts.csv", index=False)

    # bootstrap CI for the statewide weighted swing (resampling precincts)
    rng = np.random.default_rng(RNG)
    idx = np.arange(len(P))
    boots = []
    s, ww = P.dem_swing.fillna(0).values, w.values
    for _ in range(2000):
        b = rng.choice(idx, len(idx))
        boots.append(np.average(s[b], weights=ww[b]))
    out["swing"]["ci95"] = [float(np.percentile(boots, 2.5)), float(np.percentile(boots, 97.5))]

    # county-level ANOVA/Kruskal: does swing differ across counties?
    groups = [g.dem_swing.dropna().values for _, g in P.groupby("county") if len(g) > 5]
    kw = stats.kruskal(*groups)
    out["swing"]["kruskal_county_p"] = float(kw.pvalue)
    lo, hi = out["swing"]["ci95"]
    direction = "toward Democrats" if swing_w > 0 else "toward Republicans"
    sig = "statistically distinguishable from zero" if (lo > 0 or hi < 0) else "not statistically distinguishable from zero"
    find.append(f"**Shift.** The vote-weighted average two-party swing was {abs(swing_w):.2f} pts {direction} "
                f"(bootstrap 95% CI {lo:+.2f} to {hi:+.2f}, {sig}; median precinct {P.dem_swing.median():+.2f}). "
                f"{out['swing']['pct_precincts_toward_dem']:.0f}% of precincts moved toward Democrats (paired t-test p={p_val:.2g}). "
                f"Swing differs significantly across counties (Kruskal-Wallis p={kw.pvalue:.2g}). "
                f"{out['swing']['flipped_total']} precincts flipped winner "
                f"({out['swing']['flipped_r_to_d']} R->D, {out['swing']['flipped_d_to_r']} D->R).")

    # ------------------------------------------------------------------ Q5 turnout + third party
    out["turnout"] = dict(
        statewide_change_pct=float((sw[2026]["total"] / sw[2022]["total"] - 1) * 100),
        corr_turnout_vs_swing=wcorr(P.turnout_change, P.dem_swing, w))
    # change in dem/rep as % of all ballots regressed on change in third-party % (vote-weighted)
    m = P[["dem_pct_change", "rep_pct_change", "third_change", "total_2026"]].dropna()
    X = sm.add_constant(m["third_change"])
    res_d = sm.WLS(m.dem_pct_change, X, weights=m.total_2026).fit(cov_type="HC3")
    res_r = sm.WLS(m.rep_pct_change, X, weights=m.total_2026).fit(cov_type="HC3")
    out["third_party"] = dict(
        dem_slope=float(res_d.params["third_change"]), dem_slope_p=float(res_d.pvalues["third_change"]),
        rep_slope=float(res_r.params["third_change"]), rep_slope_p=float(res_r.pvalues["third_change"]),
        dem_r2=float(res_d.rsquared), rep_r2=float(res_r.rsquared))
    tp = out["third_party"]
    gap = abs(tp["dem_slope"] - tp["rep_slope"])
    if gap < 0.1:
        who = "so the Unenrolled ticket's gains came out of both major-party tickets in roughly equal measure"
    else:
        who = ("the larger erosion was on the Democratic side" if tp["dem_slope"] < tp["rep_slope"]
               else "the larger erosion was on the Republican side")
    find.append(f"**Third-party effect (ecological).** Across precincts, each +1 pt gained by the Unenrolled ticket was "
                f"associated with {tp['dem_slope']:+.2f} pts for the Democrat and {tp['rep_slope']:+.2f} pts for the Republican "
                f"(vote-weighted, HC3 robust) - {who}. This is an association across places, not proof of individual voter behavior.")

    # ------------------------------------------------------------------ Q6 regression
    R = P[(P.total_2022 >= MIN_VOTES_PRECINCT) & (P.pop_density > 0)].dropna(
        subset=["dem_swing", "dem_share_2022", "log_density", "turnout_change"])
    R = R.assign(prior_dem_share_per10pts=R.dem_share_2022 * 10)
    Xr = sm.add_constant(R[["prior_dem_share_per10pts", "log_density", "turnout_change", "third_change"]])
    ols = sm.WLS(R.dem_swing, Xr, weights=R.total_2026).fit(cov_type="HC3")
    out["regression"] = dict(
        n=int(ols.nobs), r2=float(ols.rsquared),
        coefs={k: dict(beta=float(ols.params[k]), p=float(ols.pvalues[k]),
                       ci=[float(x) for x in ols.conf_int().loc[k]]) for k in ols.params.index})
    pd.DataFrame({"beta": ols.params, "std_err": ols.bse, "p": ols.pvalues,
                  "ci_low": ols.conf_int()[0], "ci_high": ols.conf_int()[1]}).to_csv(TAB / "regression_swing.csv")
    out["correlations"] = dict(
        dem_share_vs_density=wcorr(P.dem_share_2026, P.log_density, w),
        swing_vs_2022_share=wcorr(P.dem_swing, P.dem_share_2022, w),
        swing_vs_density=wcorr(P.dem_swing, P.log_density, w),
        share_2022_vs_2026=wcorr(P.dem_share_2022, P.dem_share_2026, w))
    find.append(f"**Drivers of swing.** Weighted OLS (n={out['regression']['n']}, R2={out['regression']['r2']:.2f}) of swing on prior "
                f"Democratic share, log density, turnout change and third-party change. Each +10 pts of prior "
                f"Democratic share goes with {out['regression']['coefs']['prior_dem_share_per10pts']['beta']:+.2f} pts of swing "
                f"(p={out['regression']['coefs']['prior_dem_share_per10pts']['p']:.2g}); a 10x denser precinct goes with "
                f"{out['regression']['coefs']['log_density']['beta']:+.2f} pts (p={out['regression']['coefs']['log_density']['p']:.2g}). "
                f"2022 and 2026 precinct shares correlate at r={out['correlations']['share_2022_vs_2026']:.3f}.")

    # ------------------------------------------------------------------ Q7 spatial autocorrelation
    pts = P.to_crs(26986).copy()
    pts["geometry"] = pts.geometry.representative_point()
    wts = KNN.from_dataframe(pts, k=8)
    wts.transform = "r"
    val = P.dem_swing.fillna(P.dem_swing.median()).values
    mi = Moran(val, wts, permutations=999)
    mi_share = Moran(P.dem_share_2026.fillna(0.5).values, wts, permutations=999)
    out["spatial"] = dict(moran_I_swing=float(mi.I), moran_p_swing=float(mi.p_sim),
                          moran_I_share2026=float(mi_share.I), moran_p_share2026=float(mi_share.p_sim))
    lisa = Moran_Local(val, wts, permutations=999, seed=RNG)
    names = {1: "High-High (D swing hot spot)", 2: "Low-High", 3: "Low-Low (R swing hot spot)", 4: "High-Low"}
    P["swing_lag"] = lag_spatial(wts, val)
    P["swing_filled"] = val
    P["lisa"] = [names[q] if sig < 0.05 else "Not significant" for q, sig in zip(lisa.q, lisa.p_sim)]
    find.append(f"**Spatial pattern.** Moran's I for swing = {mi.I:.2f} (p={mi.p_sim:.3f}); for 2026 Democratic share = {mi_share.I:.2f}. "
                f"{(P.lisa.str.startswith('High-High')).sum()} precincts sit in significant pro-Democratic swing clusters and "
                f"{(P.lisa.str.startswith('Low-Low')).sum()} in pro-Republican swing clusters.")

    # ------------------------------------------------------------------ Q8 archetypes
    feat = ["dem_share_2022", "dem_share_2026", "dem_swing", "turnout_change", "log_density"]
    Z = P[feat].replace([np.inf, -np.inf], np.nan)
    ok = Z.notna().all(axis=1)
    Zs = StandardScaler().fit_transform(Z[ok].clip(Z[ok].quantile(0.01), Z[ok].quantile(0.99), axis=1))
    km = KMeans(n_clusters=N_CLUSTERS, n_init=20, random_state=RNG).fit(Zs)
    P["cluster"] = np.nan
    P.loc[ok, "cluster"] = km.labels_
    prof = P[ok].groupby("cluster").apply(lambda g: pd.Series({
        "precincts": len(g), "ballots_2026": g.total_2026.sum(),
        "dem_share_2022": wmean(g.dem_share_2022, g.total_2026), "dem_share_2026": wmean(g.dem_share_2026, g.total_2026),
        "dem_swing": wmean(g.dem_swing, g.total_2026), "turnout_change": wmean(g.turnout_change, g.total_2026),
        "median_density": g.pop_density.median()}), include_groups=False)
    labels = {}
    for c, r in prof.iterrows():
        side = ("Strong D" if r.dem_share_2026 >= .65 else "Lean D" if r.dem_share_2026 >= .55 else
                "Purple" if r.dem_share_2026 >= .45 else "Lean R" if r.dem_share_2026 >= .35 else "Strong R")
        dens = "dense" if r.median_density > 5000 else "suburban" if r.median_density > 1000 else "rural/exurban"
        labels[c] = f"{side}, {dens}, {'D' if r.dem_swing > 0.5 else 'R' if r.dem_swing < -0.5 else 'flat'} swing"
    # make labels unique
    seen = {}
    for c in sorted(labels):
        n = seen.get(labels[c], 0)
        seen[labels[c]] = n + 1
        if n:
            labels[c] += f" ({n + 1})"
    P["archetype"] = P.cluster.map(labels)
    prof["archetype"] = prof.index.map(labels)
    prof.to_csv(TAB / "cluster_profiles.csv")
    out["clusters"] = {labels[c]: dict(precincts=int(r.precincts), dem_share_2026=float(r.dem_share_2026),
                                       dem_swing=float(r.dem_swing)) for c, r in prof.iterrows()}

    # ------------------------------------------------------------------ save
    keep = ["OBJECTID", "lean_2022", "lean_2026", "purple_both", "abs_swing", "log_density", "third_change",
            "dem_pct_change", "rep_pct_change", "lisa", "swing_lag", "swing_filled", "cluster", "archetype"]
    P[keep].to_csv(PROC / "precincts_analyzed.csv", index=False)
    T.to_csv(PROC / "towns_analyzed.csv", index=False)

    def clean(o):
        if isinstance(o, dict):
            return {str(k): clean(v) for k, v in o.items()}
        if isinstance(o, (list, tuple)):
            return [clean(v) for v in o]
        if isinstance(o, (np.floating, float)):
            return None if np.isnan(o) else float(f"{float(o):.6g}")  # significant figures keep tiny p-values
        if isinstance(o, (np.integer,)):
            return int(o)
        if isinstance(o, (np.bool_,)):
            return bool(o)
        return o
    (TAB / "stats.json").write_text(json.dumps(clean(out), indent=2))
    (ROOT / "outputs/findings.md").write_text("# Auto-generated findings\n\n" + "\n\n".join(find) + "\n")
    print("\n\n".join(find))
    print("\nCluster archetypes:\n", prof[["precincts", "dem_share_2026", "dem_swing", "median_density", "archetype"]].round(3).to_string())


if __name__ == "__main__":
    main()

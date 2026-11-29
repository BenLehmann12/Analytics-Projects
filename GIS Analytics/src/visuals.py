"""Step 3 - build the interactive Plotly visuals and the dashboard (outputs/html/*.html).

Maps use ENGINE = "geo" (SVG, no WebGL/workers/tiles) so they draw in any browser, including sandboxed
pages such as Jupyter's file viewer. Set ENGINE = "map" for MapLibre maps with a street-basemap dropdown
(these need WebGL + web workers and can come out blank in locked-down browsers).
"""
import json
import re
from pathlib import Path

import geopandas as gpd
import numpy as np
import pandas as pd
import plotly.graph_objects as go
import shapely
from plotly.subplots import make_subplots

ROOT = Path(__file__).resolve().parents[1]
PROC, TAB, OUT = ROOT / "data/processed", ROOT / "outputs/tables", ROOT / "outputs/html"
OUT.mkdir(parents=True, exist_ok=True)

# ENGINE "geo" = SVG maps (no WebGL / web workers / tiles) -> render everywhere, incl. sandboxed pages such as
#                Jupyter's file viewer. ENGINE "map" = MapLibre maps with an optional street basemap, which
#                need WebGL + workers and can come out blank in sandboxed or locked-down browsers.
ENGINE = "geo"
MAP_STYLE = "white-bg"   # only used when ENGINE == "map": "white-bg" | "open-street-map" | "carto-positron"
MIN_V = 200  # precinct size floor for scatter plots (tiny precincts are noisy)

DEM, REP, PUR, THIRD, GREY = "#2166ac", "#b2182b", "#8a5fb0", "#e6a117", "#9aa0a6"
DIV = [[0, "#b2182b"], [0.25, "#ef8a62"], [0.5, "#dccfe9"], [0.75, "#67a9cf"], [1, "#2166ac"]]
LEAN_ORDER = ["Strong R", "Lean R", "Purple", "Lean D", "Strong D"]
LEAN_COL = {"Strong R": "#b2182b", "Lean R": "#ef8a62", "Purple": "#9b72b8", "Lean D": "#67a9cf", "Strong D": "#2166ac"}
LAYOUT = dict(template="plotly_white", font=dict(family="Inter, Arial, sans-serif", size=13),
              margin=dict(l=60, r=30, t=80, b=60), hoverlabel=dict(font_size=12))
CFG = dict(displaylogo=False, responsive=True)


def apply(fig, **kw):
    """update_layout with the shared defaults, letting each chart override them."""
    fig.update_layout(**{**LAYOUT, **kw})


# Plotly geo (SVG) maps normally download a world-outline TopoJSON from cdn.plot.ly before drawing; that request
# fails offline / behind firewalls and the map stays blank. Our maps draw their own borders, so we pre-seed
# Plotly's cache with an empty placeholder and the map never needs the network.
_EMPTY = '{"type":"GeometryCollection","geometries":[]}'
GEO_SEED = ('<script>window.PlotlyGeoAssets={topojson:{world_110m:{type:"Topology",arcs:[],objects:{'
            + ",".join(f'{k}:{_EMPTY}' for k in ("land", "ocean", "lakes", "rivers", "countries", "coastlines", "subunits"))
            + '}}}};</script>')


def save(fig, name, config=None, offline_geo=False):
    path = OUT / name
    fig.write_html(path, include_plotlyjs="directory", full_html=True, config=config or CFG)
    if offline_geo:
        html = path.read_text(encoding="utf-8")
        assert "<head>" in html
        path.write_text(html.replace("<head>", "<head>" + GEO_SEED, 1), encoding="utf-8")
    print("wrote", name)


# ------------------------------------------------------------------------------------ data
def load():
    P = gpd.read_file(PROC / "precincts.geojson").merge(pd.read_csv(PROC / "precincts_analyzed.csv"), on="OBJECTID")
    T = pd.read_csv(PROC / "towns_analyzed.csv")
    C = pd.read_csv(PROC / "counties.csv")
    stats = json.loads((TAB / "stats.json").read_text())
    return P, T, C, stats


def wls_line(x, y, w):
    m = np.isfinite(x) & np.isfinite(y) & np.isfinite(w)
    b, a = np.polyfit(x[m], y[m], 1, w=np.sqrt(w[m]))
    xs = np.linspace(np.nanpercentile(x[m], 1), np.nanpercentile(x[m], 99), 50)
    return xs, a + b * xs, b


def wcorr(x, y, w):
    m = np.isfinite(x) & np.isfinite(y)
    x, y, w = x[m], y[m], w[m]
    mx, my = np.average(x, weights=w), np.average(y, weights=w)
    return np.average((x - mx) * (y - my), weights=w) / np.sqrt(
        np.average((x - mx) ** 2, weights=w) * np.average((y - my) ** 2, weights=w))


def discrete_scale(colors):
    n = len(colors)
    cs = []
    for i, c in enumerate(colors):
        cs += [[i / n, c], [(i + 1) / n, c]]
    return cs


# ------------------------------------------------------------------------------------ maps
def metric(label, z, cs, zmin, zmax, cbtitle=None, cats=None):
    z = pd.Series(z).astype(float)
    d = dict(label=label, z=[None if pd.isna(v) else round(float(v), 3) for v in z], cs=cs, zmin=zmin, zmax=zmax,
             cbtitle=cbtitle or label, tickvals=None, ticktext=None)
    if cats:
        d.update(cs=discrete_scale([c for _, c in cats]), zmin=-0.5, zmax=len(cats) - 0.5,
                 tickvals=list(range(len(cats))), ticktext=[n for n, _ in cats])
    return d


def cat_codes(series, names):
    idx = {n: i for i, n in enumerate(names)}
    return series.map(idx)


BASEMAPS = [("Basemap: none (always works)", "white-bg"), ("Basemap: OpenStreetMap (internet)", "open-street-map"),
            ("Basemap: light streets (internet)", "carto-positron")]


def outline_coords(gdf):
    """Boundary lines of every polygon as lon/lat lists separated by None (for a Scattermap line trace)."""
    lon, lat = [], []
    for geom in gdf.geometry:
        polys = geom.geoms if geom.geom_type == "MultiPolygon" else [geom]
        for poly in polys:
            for ring in [poly.exterior, *poly.interiors]:
                xs, ys = ring.xy
                lon += list(np.round(xs, 4)) + [None]
                lat += list(np.round(ys, 4)) + [None]
    return lon, lat


def county_layers(P):
    """County outline + label geometry (derived from the precincts so borders line up with the data)."""
    cg = P.dissolve(by="county").reset_index()[["county", "geometry"]]
    cg["geometry"] = cg.geometry.simplify(0.001, preserve_topology=True)
    pts = cg.geometry.representative_point()
    return cg, pd.DataFrame({"x": pts.x, "y": pts.y, "name": cg.county})


def choropleth_map(gdf, id_col, metrics, hover_cols, hover_tpl, title, fname, zoom=7.6, outline=None, labels=None):
    g = gdf.copy()
    g["geometry"] = shapely.set_precision(g.geometry.values, 1e-5)
    gj = json.loads(g[[id_col, "geometry"]].to_json(drop_id=True))
    first = metrics[0]
    use_geo = ENGINE == "geo"
    Choro, Line = (go.Choropleth, go.Scattergeo) if use_geo else (go.Choroplethmap, go.Scattermap)
    extra = dict(marker_opacity=0.92 if use_geo else 0.82)
    fig = go.Figure(Choro(
        geojson=gj, locations=g[id_col], featureidkey=f"properties.{id_col}", z=first["z"],
        colorscale=first["cs"], zmin=first["zmin"], zmax=first["zmax"], marker_line_width=0.4 if use_geo else 0.3,
        marker_line_color="white", customdata=hover_cols, hovertemplate=hover_tpl, **extra,
        colorbar=dict(title=dict(text=first["cbtitle"]), len=0.6, y=0.5, thickness=14,
                      tickvals=first["tickvals"], ticktext=first["ticktext"])))
    if outline is not None:   # county borders drawn on top of the fill
        lon, lat = outline_coords(outline)
        fig.add_trace(Line(lon=lon, lat=lat, mode="lines", line=dict(width=1.8, color="#222"),
                           hoverinfo="skip", showlegend=False, name="County borders"))
    if labels is not None:    # county names
        fig.add_trace(Line(lon=labels.x, lat=labels.y, mode="text", text=labels.name,
                           textfont=dict(size=12, color="#111"), hoverinfo="skip", showlegend=False,
                           name="County names"))
    buttons = []
    for m in metrics:   # trace index [0] = only restyle the choropleth, not the border/label traces
        buttons.append(dict(label=m["label"], method="restyle", args=[{
            "z": [m["z"]], "colorscale": [m["cs"]], "zmin": [m["zmin"]], "zmax": [m["zmax"]],
            "colorbar.title.text": [m["cbtitle"]], "colorbar.tickvals": [m["tickvals"]],
            "colorbar.ticktext": [m["ticktext"]]}, [0]]))
    menus = [dict(buttons=buttons, direction="down", x=0.01, y=0.93, xanchor="left", yanchor="top",
                  bgcolor="white", bordercolor="#bbb", showactive=True, pad=dict(r=4, t=4))]
    if use_geo:
        # fixed Massachusetts extent (fitbounds leaves too much empty space around the state)
        fig.update_layout(geo=dict(projection_type="mercator", lonaxis=dict(range=[-73.65, -69.8]),
                                   lataxis=dict(range=[41.1, 43.0]), visible=False,
                                   bgcolor="rgba(0,0,0,0)", showframe=False, showcoastlines=False, showland=False,
                                   domain=dict(x=[0, 0.93], y=[0, 1])),
                          dragmode="pan")
    else:
        fig.update_layout(map=dict(style=MAP_STYLE, center=dict(lat=42.15, lon=-71.75), zoom=zoom))
        menus.append(dict(buttons=[dict(label=lbl, method="relayout", args=[{"map.style": sty}]) for lbl, sty in BASEMAPS],
                          direction="down", x=0.01, y=0.86, xanchor="left", yanchor="top", bgcolor="white",
                          bordercolor="#bbb", showactive=True, pad=dict(r=4, t=4),
                          active=[b[1] for b in BASEMAPS].index(MAP_STYLE) if MAP_STYLE in [b[1] for b in BASEMAPS] else 0))
    fig.update_layout(
        title=dict(text=title, x=0.01, y=0.98, font_size=16),
        margin=dict(l=0, r=0, t=0, b=0), height=800, template="plotly_white",
        hoverlabel=dict(align="left", bgcolor="white", font_size=12), updatemenus=menus)
    save(fig, fname, config=dict(CFG, scrollZoom=True), offline_geo=use_geo)


def build_maps(P, T, C):
    cg_out, cg_lab = county_layers(P)
    # ---- precinct explorer
    lean22, lean26 = P.lean_2022, P.lean_2026
    purple_code = np.where(P.purple_both, 2, np.where((lean22 == "Purple") | (lean26 == "Purple"), 1, 0))
    lisa_names = ["Not significant", "High-High (D swing hot spot)", "Low-Low (R swing hot spot)", "Low-High", "High-Low"]
    lisa_cols = ["#e5e5e5", "#2166ac", "#b2182b", "#a6cee3", "#fbb4ae"]
    arch = sorted(P.archetype.dropna().unique())
    arch_cols = ["#1b9e77", "#d95f02", "#7570b3", "#e7298a", "#66a61e", "#e6ab02"][:len(arch)]
    M = [
        metric("2026 Democratic share (two-party)", P.dem_share_2026 * 100, DIV, 20, 80, "% Dem, 2026"),
        metric("2022 Democratic share (two-party)", P.dem_share_2022 * 100, DIV, 20, 80, "% Dem, 2022"),
        metric("Swing 2022→2026 (+ = toward Dem)", P.dem_swing, DIV, -8, 8, "Swing (pts)"),
        metric("2026 margin (Dem − Rep, pts of ballots)", P.margin_2026, DIV, -60, 60, "Margin (pts)"),
        metric("Lean category 2026", cat_codes(lean26, LEAN_ORDER), None, 0, 0, "Lean 2026",
               cats=[(n, LEAN_COL[n]) for n in LEAN_ORDER]),
        metric("Lean category 2022", cat_codes(lean22, LEAN_ORDER), None, 0, 0, "Lean 2022",
               cats=[(n, LEAN_COL[n]) for n in LEAN_ORDER]),
        metric("Purple precincts (45–55% D)", purple_code, None, 0, 0, "Purple",
               cats=[("Not purple", "#eeeeee"), ("Purple in one year", "#c9a9de"), ("Purple in both years", "#6a1b9a")]),
        metric("Turnout change 2022→2026 (%)", P.turnout_change, "Cividis", -10, 35, "Ballots %Δ"),
        metric("Unenrolled ticket share 2026 (%)", P.third_pct_2026, "YlOrBr", 0, 8, "% Unenrolled"),
        metric("Swing hot/cold spots (LISA)", cat_codes(P.lisa, lisa_names), None, 0, 0, "LISA cluster",
               cats=list(zip(lisa_names, lisa_cols))),
        metric("Precinct archetypes (k-means)", cat_codes(P.archetype, arch), None, 0, 0, "Archetype",
               cats=list(zip(arch, arch_cols))),
        metric("Population density (log10 per sq mi)", P.log_density, "Viridis", 0, 4.5, "log10 density"),
    ]
    cd = np.column_stack([P.WP_NAME, P.county, P.total_2026, P.dem_share_2022 * 100, P.dem_share_2026 * 100,
                          P.dem_swing, P.turnout_change, P.lean_2026, P.archetype.fillna("n/a")])
    tpl = ("<b>%{customdata[0]}</b> (%{customdata[1]} Co.)<br>Ballots 2026: %{customdata[2]:,}<br>"
           "Dem share: %{customdata[3]:.1f}% → %{customdata[4]:.1f}%<br>Swing: %{customdata[5]:+.1f} pts<br>"
           "Turnout change: %{customdata[6]:+.1f}%<br>Lean 2026: %{customdata[7]}<br>Archetype: %{customdata[8]}"
           "<extra></extra>")
    Pm = P.copy()
    Pm["geometry"] = Pm.geometry.simplify(0.0004, preserve_topology=True)
    choropleth_map(Pm, "OBJECTID", M, cd, tpl, "Massachusetts precincts – 2022 vs 2026 Governor (choose a layer ▼)",
                   "01_precinct_map.html", zoom=7.6, outline=cg_out, labels=cg_lab)

    # ---- town explorer (dissolve original geometry, then simplify)
    tg = P.dissolve(by="town").reset_index()[["town", "geometry"]]
    tg["geometry"] = tg.geometry.simplify(0.0006, preserve_topology=True)
    tg = tg.merge(T, on="town", how="left")
    tpurple = np.where(tg.purple_both, 2, np.where((tg.lean_2022 == "Purple") | (tg.lean_2026 == "Purple"), 1, 0))
    TM = [
        metric("2026 Democratic share (two-party)", tg.dem_share_2026 * 100, DIV, 20, 80, "% Dem, 2026"),
        metric("2022 Democratic share (two-party)", tg.dem_share_2022 * 100, DIV, 20, 80, "% Dem, 2022"),
        metric("Swing 2022→2026 (+ = toward Dem)", tg.dem_swing, DIV, -6, 6, "Swing (pts)"),
        metric("2026 margin (Dem − Rep, pts of ballots)", tg.margin_2026, DIV, -50, 50, "Margin (pts)"),
        metric("Lean category 2026", cat_codes(tg.lean_2026, LEAN_ORDER), None, 0, 0, "Lean 2026",
               cats=[(n, LEAN_COL[n]) for n in LEAN_ORDER]),
        metric("Purple towns (45–55% D)", tpurple, None, 0, 0, "Purple",
               cats=[("Not purple", "#eeeeee"), ("Purple in one year", "#c9a9de"), ("Purple in both years", "#6a1b9a")]),
        metric("Turnout change 2022→2026 (%)", tg.turnout_change, "Cividis", -5, 30, "Ballots %Δ"),
        metric("Unenrolled ticket share 2026 (%)", tg.third_pct_2026, "YlOrBr", 0, 8, "% Unenrolled"),
        metric("Net Democratic vote margin 2026 (votes)", tg.margin_votes_2026.clip(-20000, 20000), DIV, -20000, 20000,
               "Net votes"),
    ]
    tcd = np.column_stack([tg.town.str.title(), tg.county, tg.total_2026, tg.dem_share_2022 * 100,
                           tg.dem_share_2026 * 100, tg.dem_swing, tg.turnout_change, tg.margin_votes_2026,
                           tg.n_precincts])
    ttpl = ("<b>%{customdata[0]}</b> (%{customdata[1]} Co.)<br>Ballots 2026: %{customdata[2]:,}<br>"
            "Dem share: %{customdata[3]:.1f}% → %{customdata[4]:.1f}%<br>Swing: %{customdata[5]:+.1f} pts<br>"
            "Turnout change: %{customdata[6]:+.1f}%<br>Net D margin: %{customdata[7]:+,} votes<br>"
            "Precincts: %{customdata[8]}<extra></extra>")
    choropleth_map(tg, "town", TM, tcd, ttpl, "Massachusetts towns – 2022 vs 2026 Governor (choose a layer ▼)",
                   "02_town_map.html", zoom=7.6, outline=cg_out, labels=cg_lab)

    # ---- county explorer
    cg = P.dissolve(by="county").reset_index()[["county", "geometry"]]
    cg["geometry"] = cg.geometry.simplify(0.001, preserve_topology=True)
    cg = cg.merge(C, on="county", how="left")
    CM = [
        metric("2026 Democratic share (two-party)", cg.dem_share_2026 * 100, DIV, 30, 70, "% Dem, 2026"),
        metric("2022 Democratic share (two-party)", cg.dem_share_2022 * 100, DIV, 30, 70, "% Dem, 2022"),
        metric("Swing 2022→2026 (+ = toward Dem)", cg.dem_swing, DIV, -2, 2, "Swing (pts)"),
        metric("2026 margin (Dem − Rep, pts of ballots)", cg.margin_2026, DIV, -60, 60, "Margin (pts)"),
        metric("Turnout change 2022→2026 (%)", cg.turnout_change, "Cividis", 0, 15, "Ballots %Δ"),
        metric("Unenrolled ticket share 2026 (%)", cg.third_pct_2026, "YlOrBr", 0, 6, "% Unenrolled"),
    ]
    ccd = np.column_stack([cg.county, cg.total_2026, cg.dem_share_2022 * 100, cg.dem_share_2026 * 100,
                           cg.dem_swing, cg.turnout_change, cg.margin_votes_2026, cg.n_precincts])
    ctpl = ("<b>%{customdata[0]} County</b><br>Ballots 2026: %{customdata[1]:,}<br>"
            "Dem share: %{customdata[2]:.1f}% → %{customdata[3]:.1f}%<br>Swing: %{customdata[4]:+.2f} pts<br>"
            "Turnout change: %{customdata[5]:+.1f}%<br>Net D margin: %{customdata[6]:+,} votes<br>"
            "Precincts: %{customdata[7]}<extra></extra>")
    choropleth_map(cg, "county", CM, ccd, ctpl, "Massachusetts counties – 2022 vs 2026 Governor (choose a layer ▼)",
                   "03_county_map.html", zoom=7.6, outline=cg_out, labels=cg_lab)


# ------------------------------------------------------------------------------------ winner maps
CANDIDATES = {
    2022: [("dem", "Maura Healey", "D", DEM), ("rep", "Geoff Diehl", "R", REP), ("third", "Kevin Reed", "Libertarian", THIRD)],
    2026: [("dem", "Healey / Driscoll", "D", DEM), ("rep", "Minogue / Oliver", "R", REP),
           ("third", "James / Kittredge", "Unenrolled", THIRD)],
}
WIN_CATS = [("Republican, 40+ pts", "#67000d"), ("Republican, 20–40", "#cb181d"), ("Republican, 10–20", "#fb6a4a"),
            ("Republican, <10", "#fcc5c0"), ("Democratic, <10", "#c6dbef"), ("Democratic, 10–20", "#6baed6"),
            ("Democratic, 20–40", "#2171b5"), ("Democratic, 40+ pts", "#08306b"), ("Other candidate won", "#e6a117")]


def winner_table(df, y):
    """Winner index (0=D, 1=R, 2=third), victory margin in pts of all votes cast, and WIN_CATS code."""
    v = df[[f"dem_{y}", f"rep_{y}", f"third_{y}"]].to_numpy(float)
    idx = v.argmax(axis=1)
    srt = np.sort(v, axis=1)
    margin = (srt[:, -1] - srt[:, -2]) / df[f"total_{y}"].to_numpy(float) * 100
    tier = np.digitize(margin, [10, 20, 40])                      # 0 <10, 1 10-20, 2 20-40, 3 40+
    code = np.where(idx == 0, 4 + tier, np.where(idx == 1, 3 - tier, 8))
    return idx, margin, code


def hover_text(df, names, subs):
    """One rich hover string per row: both years, every candidate's votes and % of all votes cast."""
    w = {y: winner_table(df, y) for y in (2022, 2026)}
    out = []
    for i, (nm, sub) in enumerate(zip(names, subs)):
        parts = [f"<b>{nm}</b><br><i>{sub}</i>"]
        for y in (2026, 2022):
            idx, margin, _ = w[y]
            cands = CANDIDATES[y]
            tot = float(df[f"total_{y}"].iloc[i])
            win = cands[idx[i]]
            parts.append(f"<br><b>{y} Governor</b> – winner: <b style='color:{win[3]}'>{win[1]} ({win[2]})</b> by {margin[i]:.1f} pts")
            for col, name, party, color in cands:
                n = int(df[f"{col}_{y}"].iloc[i])
                parts.append(f"<br><span style='color:{color}'>●</span> {name} ({party}): <b>{n / tot * 100:.1f}%</b> · {n:,}")
            oth, blk = int(df[f"other_{y}"].iloc[i]), int(df[f"blank_{y}"].iloc[i])
            parts.append(f"<br>○ All others: {oth / tot * 100:.1f}% · {oth:,} | Blank: {blk / tot * 100:.1f}% · {blk:,}")
            parts.append(f"<br>Total votes cast: {int(tot):,}")
        out.append("".join(parts))
    return np.array(out)


def winner_metrics(df):
    w22, w26 = winner_table(df, 2022), winner_table(df, 2026)
    flip_code = np.select(
        [(w22[0] == 0) & (w26[0] == 0), (w22[0] == 1) & (w26[0] == 1), (w22[0] == 1) & (w26[0] == 0),
         (w22[0] == 0) & (w26[0] == 1)], [0, 1, 2, 3], default=4)
    flip_cats = [("Democratic held", "#c6dbef"), ("Republican held", "#fcc5c0"), ("Flipped R → D", "#1f78b4"),
                 ("Flipped D → R", "#e31a1c"), ("Other", "#e6a117")]
    M = [metric("2026 winner (shade = margin of victory)", w26[2], None, 0, 0, "2026 winner", cats=WIN_CATS),
         metric("2022 winner (shade = margin of victory)", w22[2], None, 0, 0, "2022 winner", cats=WIN_CATS),
         metric("Winner change 2022 → 2026", flip_code, None, 0, 0, "Winner change", cats=flip_cats)]
    for y in (2026, 2022):
        tot = df[f"total_{y}"].replace(0, np.nan)
        (_, dn, dp, _), (_, rn, rp, _), (_, tn, tp, _) = CANDIDATES[y]
        M.append(metric(f"{dn} ({dp}) % of vote, {y}", df[f"dem_{y}"] / tot * 100, "Blues", 15, 90, f"% {dn.split(' /')[0]}"))
        M.append(metric(f"{rn} ({rp}) % of vote, {y}", df[f"rep_{y}"] / tot * 100, "Reds", 5, 70, f"% {rn.split(' /')[0]}"))
        M.append(metric(f"{tn} ({tp}) % of vote, {y}", df[f"third_{y}"] / tot * 100, "YlOrBr", 0, 8 if y == 2026 else 4,
                        f"% {tn.split(' /')[0]}"))
    return M


def build_winner_maps(P, T):
    cg_out, cg_lab = county_layers(P)
    # ---- towns
    tg = P.dissolve(by="town").reset_index()[["town", "geometry"]]
    tg["geometry"] = tg.geometry.simplify(0.0006, preserve_topology=True)
    tg = tg.merge(T, on="town", how="left")
    ht = hover_text(tg, tg.town.str.title(), [f"{c} County · {int(n)} precinct(s)" for c, n in zip(tg.county, tg.n_precincts)])
    choropleth_map(tg, "town", winner_metrics(tg), ht, "%{customdata}<extra></extra>",
                   "Town winners – Massachusetts Governor 2022 & 2026 (choose a layer ▼, hover for every candidate)",
                   "19_town_winner_map.html", zoom=7.6, outline=cg_out, labels=cg_lab)
    # ---- precincts
    Pm = P.copy()
    Pm["geometry"] = Pm.geometry.simplify(0.0004, preserve_topology=True)
    hp = hover_text(Pm, Pm.WP_NAME, [f"{c} County" for c in Pm.county])
    choropleth_map(Pm, "OBJECTID", winner_metrics(Pm), hp, "%{customdata}<extra></extra>",
                   "Precinct winners – Massachusetts Governor 2022 & 2026 (choose a layer ▼, hover for every candidate)",
                   "20_precinct_winner_map.html", zoom=7.6, outline=cg_out, labels=cg_lab)


# ------------------------------------------------------------------------------------ charts
def chart_scoreboard(P, S):
    s22, s26 = S["statewide"]["2022"], S["statewide"]["2026"]
    cats = ["Democratic", "Republican", "Third ticket*", "Other + blank"]
    def parts(s, P, y):
        return [s["dem"], s["rep"], s["third"], int(P[f"other_{y}"].sum() + P[f"blank_{y}"].sum())]
    v22, v26 = parts(s22, P, 2022), parts(s26, P, 2026)
    p22 = [v / s22["total"] * 100 for v in v22]
    p26 = [v / s26["total"] * 100 for v in v26]
    fig = make_subplots(rows=1, cols=2, column_widths=[0.55, 0.45],
                        subplot_titles=("Share of all ballots cast", "Change in votes, 2022 → 2026"))
    for y, vals, pcts, col in ((2022, v22, p22, "#9ecae1"), (2026, v26, p26, "#08519c")):
        fig.add_trace(go.Bar(x=cats, y=pcts, name=str(y), marker_color=col, text=[f"{p:.1f}%" for p in pcts],
                             textposition="outside", customdata=vals,
                             hovertemplate="%{x}<br>%{y:.2f}% (%{customdata:,} votes)<extra>" + str(y) + "</extra>"), 1, 1)
    deltas = [b - a for a, b in zip(v22, v26)]
    fig.add_trace(go.Waterfall(x=cats + ["Total change"], y=deltas + [sum(deltas)],
                               measure=["relative"] * 4 + ["total"], textposition="outside",
                               text=[f"{d:+,}" for d in deltas + [sum(deltas)]],
                               increasing=dict(marker_color="#4daf4a"), decreasing=dict(marker_color="#e41a1c"),
                               totals=dict(marker_color="#636363"), showlegend=False,
                               hovertemplate="%{x}: %{y:+,}<extra></extra>"), 1, 2)
    fig.update_yaxes(title_text="% of ballots", range=[0, 75], row=1, col=1)
    apply(fig, barmode="group", height=520,
                      title="Statewide scoreboard – Massachusetts Governor 2022 vs 2026",
                      legend=dict(orientation="h", y=1.12, x=0.0))
    fig.add_annotation(text="*Third ticket = Libertarian (Reed) in 2022, Unenrolled (James/Kittredge) in 2026.",
                       xref="paper", yref="paper", x=0, y=-0.18, showarrow=False, font=dict(size=11, color="#555"))
    save(fig, "04_statewide_scoreboard.html")


def chart_county(C):
    d = C.sort_values("dem_share_2026", ascending=True)
    fig = make_subplots(rows=2, cols=2, horizontal_spacing=0.14, vertical_spacing=0.18,
                        subplot_titles=("Democratic share of two-party vote (%)", "Swing 2022→2026 (pts, + = toward Dem)",
                                        "Margin, Dem − Rep (pts of ballots)", "Change in total ballots (%)"))
    for y, col in ((2022, "#9ecae1"), (2026, "#08519c")):
        fig.add_trace(go.Bar(y=d.county, x=d[f"dem_share_{y}"] * 100, orientation="h", name=str(y), marker_color=col,
                             hovertemplate="%{y}: %{x:.1f}%<extra>" + str(y) + "</extra>"), 1, 1)
        fig.add_trace(go.Bar(y=d.county, x=d[f"margin_{y}"], orientation="h", name=str(y), marker_color=col,
                             showlegend=False, hovertemplate="%{y}: %{x:+.1f} pts<extra>" + str(y) + "</extra>"), 2, 1)
    fig.add_trace(go.Bar(y=d.county, x=d.dem_swing, orientation="h", showlegend=False,
                         marker_color=[DEM if v > 0 else REP for v in d.dem_swing],
                         hovertemplate="%{y}: %{x:+.2f} pts<extra></extra>"), 1, 2)
    fig.add_trace(go.Bar(y=d.county, x=d.turnout_change, orientation="h", showlegend=False, marker_color="#2a9d8f",
                         customdata=d.total_2026, hovertemplate="%{y}: %{x:+.1f}% (2026 ballots %{customdata:,})<extra></extra>"), 2, 2)
    fig.update_xaxes(range=[40, 85], row=1, col=1)
    apply(fig, barmode="group", height=860, title="County dashboard", legend=dict(orientation="h", y=1.08))
    save(fig, "05_county_dashboard.html")


def chart_scatter(P, T):
    fig = go.Figure()
    t = T[T.total_2026 > 0]
    fig.add_trace(go.Scatter(
        x=t.dem_share_2022 * 100, y=t.dem_share_2026 * 100, mode="markers", name="Towns (351)",
        marker=dict(size=np.clip(np.sqrt(t.total_2026) / 7, 4, 34), color=t.dem_swing, colorscale=DIV, cmin=-6, cmax=6,
                    line=dict(width=0.5, color="white"), opacity=0.85,
                    colorbar=dict(title="Swing<br>(pts)", len=0.6, thickness=14)),
        customdata=np.column_stack([t.town.str.title(), t.county, t.total_2026, t.dem_swing]),
        hovertemplate="<b>%{customdata[0]}</b> (%{customdata[1]})<br>2022: %{x:.1f}% → 2026: %{y:.1f}%<br>"
                      "Swing %{customdata[3]:+.1f} pts<br>Ballots 2026: %{customdata[2]:,}<extra></extra>"))
    b = P[(P.total_2022 >= MIN_V) & (P.total_2026 >= MIN_V)]
    fig.add_trace(go.Scattergl(
        x=b.dem_share_2022 * 100, y=b.dem_share_2026 * 100, mode="markers", name="Precincts (≥200 ballots)", visible=False,
        marker=dict(size=5, color=b.dem_swing, colorscale=DIV, cmin=-8, cmax=8, opacity=0.7),
        customdata=np.column_stack([b.WP_NAME, b.county, b.total_2026, b.dem_swing]),
        hovertemplate="<b>%{customdata[0]}</b> (%{customdata[1]})<br>2022: %{x:.1f}% → 2026: %{y:.1f}%<br>"
                      "Swing %{customdata[3]:+.1f} pts<br>Ballots 2026: %{customdata[2]:,}<extra></extra>"))
    fig.add_trace(go.Scatter(x=[0, 100], y=[0, 100], mode="lines", line=dict(color="#444", dash="dash"),
                             name="No change", hoverinfo="skip"))
    fig.add_vrect(x0=45, x1=55, fillcolor=PUR, opacity=0.08, line_width=0)
    fig.add_hrect(y0=45, y1=55, fillcolor=PUR, opacity=0.08, line_width=0)
    fig.add_annotation(x=22, y=96, text="Above the line → moved toward Democrats", showarrow=False, font=dict(color=DEM))
    fig.add_annotation(x=80, y=8, text="Below the line → moved toward Republicans", showarrow=False, font=dict(color=REP))
    apply(fig, height=760, title="2022 vs 2026 Democratic share (two-party %) – shaded band = purple (45–55%)",
                      xaxis=dict(title="2022 Democratic share (%)", range=[0, 100]),
                      yaxis=dict(title="2026 Democratic share (%)", range=[0, 100], scaleanchor="x"),
                      updatemenus=[dict(type="buttons", direction="right", x=0.01, y=1.08, buttons=[
                          dict(label="Towns", method="update", args=[{"visible": [True, False, True]}]),
                          dict(label="Precincts", method="update", args=[{"visible": [False, True, True]}])])])
    save(fig, "06_town_precinct_scatter.html")


def chart_distribution(P):
    bins = np.arange(0, 1.0001, 0.025)
    ctr = (bins[:-1] + bins[1:]) / 2 * 100
    fig = make_subplots(rows=2, cols=1, vertical_spacing=0.14,
                        subplot_titles=("Where voters live: ballots by precinct partisanship", "How many precincts: count by partisanship"))
    for y, col in ((2022, "#9ecae1"), (2026, "#08519c")):
        h, _ = np.histogram(P[f"dem_share_{y}"].dropna(), bins=bins, weights=P.loc[P[f"dem_share_{y}"].notna(), f"total_{y}"])
        n, _ = np.histogram(P[f"dem_share_{y}"].dropna(), bins=bins)
        fig.add_trace(go.Bar(x=ctr, y=h, name=str(y), marker_color=col, opacity=0.65,
                             hovertemplate="%{x:.1f}% Dem: %{y:,.0f} ballots<extra>" + str(y) + "</extra>"), 1, 1)
        fig.add_trace(go.Bar(x=ctr, y=n, name=str(y), marker_color=col, opacity=0.65, showlegend=False,
                             hovertemplate="%{x:.1f}% Dem: %{y} precincts<extra>" + str(y) + "</extra>"), 2, 1)
    for r in (1, 2):
        fig.add_vrect(x0=45, x1=55, fillcolor=PUR, opacity=0.12, line_width=0, row=r, col=1)
    fig.add_annotation(x=50, y=1.0, yref="y domain", text="purple band", showarrow=False, font=dict(color=PUR))
    fig.update_xaxes(title_text="Democratic share of two-party vote (%)", row=2, col=1)
    fig.update_yaxes(title_text="Ballots 2026/2022", row=1, col=1)
    fig.update_yaxes(title_text="Precincts", row=2, col=1)
    apply(fig, barmode="overlay", height=800, title="Distribution of partisanship across precincts",
                      legend=dict(orientation="h", y=1.1))
    save(fig, "07_partisan_distribution.html")


def chart_rankings(P, T):
    bt = T[(T.total_2022 >= 1000) & (T.total_2026 >= 1000)].copy()
    bp = P[(P.total_2022 >= 300) & (P.total_2026 >= 300)].copy()
    bt["dist"], bp["dist"] = (bt.avg_dem_share - .5).abs(), (bp.avg_dem_share - .5).abs()
    N = 15
    specs = [
        ("Most Democratic towns", bt.nlargest(N, "avg_dem_share"), "town", "dem_share_2026", 100, DEM, "{:.1f}% D (2026)"),
        ("Most Republican towns", bt.nsmallest(N, "avg_dem_share"), "town", "dem_share_2026", 100, REP, "{:.1f}% D (2026)"),
        ("Most purple towns", bt.nsmallest(N, "dist"), "town", "dem_share_2026", 100, PUR, "{:.1f}% D (2026)"),
        ("Biggest swing toward Dem (towns)", bt.nlargest(N, "dem_swing"), "town", "dem_swing", 1, DEM, "{:+.1f} pts"),
        ("Biggest swing toward Rep (towns)", bt.nsmallest(N, "dem_swing"), "town", "dem_swing", 1, REP, "{:+.1f} pts"),
        ("Fastest turnout growth (towns)", bt.nlargest(N, "turnout_change"), "town", "turnout_change", 1, "#2a9d8f", "{:+.1f}%"),
        ("Most Democratic precincts", bp.nlargest(N, "avg_dem_share"), "WP_NAME", "dem_share_2026", 100, DEM, "{:.1f}% D (2026)"),
        ("Most Republican precincts", bp.nsmallest(N, "avg_dem_share"), "WP_NAME", "dem_share_2026", 100, REP, "{:.1f}% D (2026)"),
        ("Most purple precincts", bp.nsmallest(N, "dist"), "WP_NAME", "dem_share_2026", 100, PUR, "{:.1f}% D (2026)"),
        ("Biggest swing toward Dem (precincts)", bp.nlargest(N, "dem_swing"), "WP_NAME", "dem_swing", 1, DEM, "{:+.1f} pts"),
        ("Biggest swing toward Rep (precincts)", bp.nsmallest(N, "dem_swing"), "WP_NAME", "dem_swing", 1, REP, "{:+.1f} pts"),
    ]
    fig = go.Figure()
    for i, (name, d, lab, col, k, color, fmt) in enumerate(specs):
        d = d.iloc[::-1]
        labels = d[lab].str.title() if lab == "town" else d[lab]
        fig.add_trace(go.Bar(
            y=labels + "  ", x=d[col] * k, orientation="h", marker_color=color, visible=(i == 0), name=name,
            text=[fmt.format(v) for v in d[col] * k], textposition="outside", cliponaxis=False,
            customdata=np.column_stack([d.county, d.total_2026, d.dem_share_2022 * 100, d.dem_share_2026 * 100, d.dem_swing]),
            hovertemplate="<b>%{y}</b> (%{customdata[0]})<br>Dem share %{customdata[2]:.1f}% → %{customdata[3]:.1f}%<br>"
                          "Swing %{customdata[4]:+.1f} pts<br>Ballots 2026: %{customdata[1]:,}<extra></extra>"))
    buttons = [dict(label=s[0], method="update",
                    args=[{"visible": [j == i for j in range(len(specs))]}, {"title": s[0] + " (min. ballots: towns 1,000 / precincts 300)"}])
               for i, s in enumerate(specs)]
    apply(fig, height=720, title=specs[0][0] + " (min. ballots: towns 1,000 / precincts 300)",
                      margin=dict(l=260, r=120, t=100, b=50),
                      updatemenus=[dict(buttons=buttons, direction="down", x=0.0, y=1.14, xanchor="left", bgcolor="white")])
    save(fig, "08_rankings.html")


def chart_drivers(P):
    b = P[(P.total_2022 >= MIN_V) & (P.total_2026 >= MIN_V) & (P.pop_density > 0)].copy()
    opts = [("Prior (2022) Democratic share, %", b.dem_share_2022 * 100), ("Population density (log10 per sq mi)", b.log_density),
            ("Turnout change 2022→2026 (%)", b.turnout_change), ("Unenrolled-ticket gain (pts)", b.third_change)]
    fig = go.Figure()
    w = b.total_2026.values
    for i, (name, x) in enumerate(opts):
        x = x.values
        fig.add_trace(go.Scattergl(x=x, y=b.dem_swing, mode="markers", visible=(i == 0), name="Precincts",
                                   marker=dict(size=np.clip(np.sqrt(w) / 12, 3, 12), opacity=0.45, color=[LEAN_COL.get(v, GREY) for v in b.lean_2022]),
                                   customdata=np.column_stack([b.WP_NAME, b.total_2026, b.lean_2022]),
                                   hovertemplate="<b>%{customdata[0]}</b><br>x: %{x:.2f}<br>swing: %{y:+.1f} pts<br>"
                                                 "Ballots 2026: %{customdata[1]:,}<br>2022 lean: %{customdata[2]}<extra></extra>"))
        xs, ys, slope = wls_line(x, b.dem_swing.values, w)
        r = wcorr(x, b.dem_swing.values, w)
        fig.add_trace(go.Scatter(x=xs, y=ys, mode="lines", visible=(i == 0), line=dict(color="black", width=3),
                                 name=f"Weighted fit: slope {slope:+.3f}, r = {r:+.2f}"))
    buttons = []
    for i, (name, _) in enumerate(opts):
        vis = [False] * (2 * len(opts))
        vis[2 * i] = vis[2 * i + 1] = True
        buttons.append(dict(label=name.split(" (")[0], method="update",
                            args=[{"visible": vis}, {"xaxis.title.text": name}]))
    apply(fig, height=720, title="What predicts the 2022→2026 swing? (dot colour = 2022 lean; size = ballots)",
                      xaxis_title=opts[0][0], yaxis=dict(title="Swing (pts, + = toward Dem)", range=[-20, 20], zeroline=True),
                      updatemenus=[dict(buttons=buttons, direction="down", x=0, y=1.12, xanchor="left", bgcolor="white")],
                      legend=dict(orientation="h", y=-0.12))
    save(fig, "09_swing_drivers.html")


def chart_regression(S):
    coefs = S["regression"]["coefs"]
    names = {"prior_dem_share_per10pts": "Prior Dem share (per +10 pts)", "log_density": "Density (per 10× denser)",
             "turnout_change": "Turnout change (per +1%)", "third_change": "Unenrolled gain (per +1 pt)"}
    ks = [k for k in coefs if k != "const"]
    est = [coefs[k]["beta"] for k in ks]
    lo = [coefs[k]["beta"] - coefs[k]["ci"][0] for k in ks]
    hi = [coefs[k]["ci"][1] - coefs[k]["beta"] for k in ks]
    fig = go.Figure(go.Scatter(
        x=est, y=[names[k] for k in ks], mode="markers", error_x=dict(type="data", symmetric=False, array=hi, arrayminus=lo),
        marker=dict(size=12, color=[DEM if coefs[k]["p"] < 0.05 else GREY for k in ks]),
        customdata=[[coefs[k]["p"]] for k in ks], hovertemplate="%{y}<br>effect on swing: %{x:+.3f} pts<br>p = %{customdata[0]:.3g}<extra></extra>"))
    fig.add_vline(x=0, line_dash="dash", line_color="#555")
    apply(fig, height=420, margin=dict(l=250, r=40, t=90, b=60),
                      title=f"Regression of swing (weighted OLS, HC3 robust; n={S['regression']['n']}, R² = {S['regression']['r2']:.2f}) – blue = p<0.05",
                      xaxis_title="Estimated effect on swing (percentage points) with 95% CI")
    save(fig, "10_regression_coefficients.html")


def chart_third(P, S):
    b = P[(P.total_2022 >= MIN_V) & (P.total_2026 >= MIN_V)].dropna(subset=["third_change", "dem_pct_change", "rep_pct_change"])
    w = b.total_2026.values
    tp = S["third_party"]
    fig = make_subplots(rows=1, cols=2, shared_yaxes=True, horizontal_spacing=0.06,
                        subplot_titles=(f"Democratic % of ballots (slope {tp['dem_slope']:+.2f})",
                                        f"Republican % of ballots (slope {tp['rep_slope']:+.2f})"))
    for c, (ycol, color) in enumerate((("dem_pct_change", DEM), ("rep_pct_change", REP)), start=1):
        fig.add_trace(go.Scattergl(x=b.third_change, y=b[ycol], mode="markers", marker=dict(size=5, color=color, opacity=0.35),
                                   showlegend=False, customdata=np.column_stack([b.WP_NAME, b.county]),
                                   hovertemplate="<b>%{customdata[0]}</b> (%{customdata[1]})<br>Unenrolled gain %{x:+.1f} pts<br>"
                                                 "change %{y:+.1f} pts<extra></extra>"), 1, c)
        xs, ys, _ = wls_line(b.third_change.values, b[ycol].values, w)
        fig.add_trace(go.Scatter(x=xs, y=ys, mode="lines", line=dict(color="black", width=3), showlegend=False), 1, c)
        fig.update_xaxes(title_text="Unenrolled-ticket gain 2022→2026 (pts of ballots)", range=[-3, 10], row=1, col=c)
    fig.update_yaxes(title_text="Change in share of ballots (pts)", range=[-25, 25], row=1, col=1)
    apply(fig, height=560, title="Where did the Unenrolled ticket's gains come from? (precinct-level association)")
    save(fig, "11_third_party.html")


def chart_sankey(P):
    order = LEAN_ORDER
    S = pd.crosstab(P.lean_2022, P.lean_2026).reindex(index=order, columns=order, fill_value=0)
    B = P.groupby(["lean_2022", "lean_2026"]).total_2026.sum().unstack(fill_value=0).reindex(index=order, columns=order, fill_value=0)
    cols = [LEAN_COL[n] for n in order] * 2
    labels = [f"{n} (2022)" for n in order] + [f"{n} (2026)" for n in order]

    def trace(M, visible, unit):
        src, tgt, val, lc = [], [], [], []
        for i, a in enumerate(order):
            for j, b in enumerate(order):
                src.append(i); tgt.append(5 + j); val.append(int(M.loc[a, b]))
                lc.append("rgba(150,150,150,0.35)" if a == b else "rgba(138,95,176,0.55)")
        return go.Sankey(visible=visible, arrangement="fixed", node=dict(label=labels, color=cols, pad=18, thickness=18,
                         x=[0.001] * 5 + [0.999] * 5, y=[0.9, 0.7, 0.5, 0.3, 0.1] * 2),
                         link=dict(source=src, target=tgt, value=val, color=lc,
                                   hovertemplate="%{source.label} → %{target.label}<br>%{value:,} " + unit + "<extra></extra>"))
    fig = go.Figure([trace(S, True, "precincts"), trace(B, False, "ballots (2026)")])
    apply(fig, height=640, title="Do precincts change colour? Lean category 2022 → 2026 (grey = unchanged, purple = changed)",
                      updatemenus=[dict(type="buttons", direction="right", x=0.0, y=1.1, buttons=[
                          dict(label="Count precincts", method="update", args=[{"visible": [True, False]}]),
                          dict(label="Weight by ballots", method="update", args=[{"visible": [False, True]}])])])
    save(fig, "12_lean_transitions_sankey.html")


def chart_composition(P, C):
    fig = make_subplots(rows=1, cols=2, column_widths=[0.35, 0.65], subplot_titles=("Statewide ballots by precinct type", "2026 ballots by county and precinct type"))
    for n in LEAN_ORDER:
        vals = [P.loc[P[f"lean_{y}"] == n, f"total_{y}"].sum() / P[f"total_{y}"].sum() * 100 for y in (2022, 2026)]
        fig.add_trace(go.Bar(x=["2022", "2026"], y=vals, name=n, marker_color=LEAN_COL[n], text=[f"{v:.0f}%" for v in vals],
                             textposition="inside", hovertemplate=n + ": %{y:.1f}% of ballots<extra></extra>"), 1, 1)
    order = C.sort_values("dem_share_2026").county
    g = P.groupby(["county", "lean_2026"]).total_2026.sum().unstack(fill_value=0)
    g = g.div(g.sum(axis=1), axis=0).reindex(order) * 100
    for n in LEAN_ORDER:
        fig.add_trace(go.Bar(y=g.index, x=g.get(n, 0), orientation="h", name=n, marker_color=LEAN_COL[n], showlegend=False,
                             hovertemplate="%{y}: %{x:.1f}% in " + n + " precincts<extra></extra>"), 1, 2)
    apply(fig, barmode="stack", height=560, title="Composition of the electorate by precinct type")
    save(fig, "13_composition.html")


def chart_archetypes(P):
    d = P.dropna(subset=["archetype"])
    prof = d.groupby("archetype").apply(lambda g: pd.Series({
        "Precincts": len(g), "D share 2022": np.average(g.dem_share_2022.fillna(.5), weights=g.total_2026) * 100,
        "D share 2026": np.average(g.dem_share_2026.fillna(.5), weights=g.total_2026) * 100,
        "Swing": np.average(g.dem_swing.fillna(0), weights=g.total_2026),
        "Turnout change": np.average(g.turnout_change.fillna(0), weights=g.total_2026),
        "Ballots 2026": g.total_2026.sum()}), include_groups=False).sort_values("D share 2026")
    fig = make_subplots(rows=2, cols=2, vertical_spacing=0.28, horizontal_spacing=0.1, subplot_titles=(
        "Democratic share (vote-weighted %)", "Swing 2022→2026 (pts)", "Turnout change (%)", "Ballots cast 2026"))
    short = [a.replace(", ", "<br>") for a in prof.index]
    fig.add_trace(go.Bar(x=short, y=prof["D share 2022"], name="2022", marker_color="#9ecae1"), 1, 1)
    fig.add_trace(go.Bar(x=short, y=prof["D share 2026"], name="2026", marker_color="#08519c"), 1, 1)
    fig.add_trace(go.Bar(x=short, y=prof["Swing"], showlegend=False, marker_color=[DEM if v > 0 else REP for v in prof["Swing"]]), 1, 2)
    fig.add_trace(go.Bar(x=short, y=prof["Turnout change"], showlegend=False, marker_color="#2a9d8f"), 2, 1)
    fig.add_trace(go.Bar(x=short, y=prof["Ballots 2026"], showlegend=False, marker_color="#6c757d",
                         customdata=prof["Precincts"], hovertemplate="%{y:,.0f} ballots in %{customdata:.0f} precincts<extra></extra>"), 2, 2)
    apply(fig, height=820, barmode="group", title="Precinct archetypes (k-means on lean, swing, turnout change, density)")
    save(fig, "14_archetypes.html")


def chart_corr(P):
    cols = {"dem_share_2022": "D share 2022", "dem_share_2026": "D share 2026", "dem_swing": "Swing",
            "turnout_change": "Turnout Δ%", "third_pct_2026": "Unenrolled % 2026", "third_change": "Unenrolled gain",
            "log_density": "Density (log)"}
    b = P[(P.total_2022 >= MIN_V) & (P.pop_density > 0)].replace([np.inf, -np.inf], np.nan)
    w = b.total_2026.values
    names = list(cols.values())
    M = np.array([[wcorr(b[a].values.astype(float), b[c].values.astype(float), w) for c in cols] for a in cols])
    fig = go.Figure(go.Heatmap(z=M, x=names, y=names, zmin=-1, zmax=1, colorscale="RdBu", text=np.round(M, 2),
                               texttemplate="%{text}", hovertemplate="%{y} × %{x}: r = %{z:.2f}<extra></extra>"))
    apply(fig, height=640, title="Vote-weighted correlation matrix (precincts ≥200 ballots)", yaxis_autorange="reversed",
                      margin=dict(l=150, r=30, t=80, b=130))
    save(fig, "15_correlation_matrix.html")


def chart_cities(T):
    d = T.nlargest(30, "total_2026").sort_values("dem_share_2026")
    fig = go.Figure()
    for up, color, nm in ((True, DEM, "Moved toward Dem"), (False, REP, "Moved toward Rep")):
        s = d[(d.dem_swing > 0) == up]
        xs, ys = [], []
        for _, r in s.iterrows():
            xs += [r.dem_share_2022 * 100, r.dem_share_2026 * 100, None]; ys += [r.town.title()] * 2 + [None]
        fig.add_trace(go.Scatter(x=xs, y=ys, mode="lines", line=dict(color=color, width=3), name=nm, hoverinfo="skip"))
    fig.add_trace(go.Scatter(x=d.dem_share_2022 * 100, y=d.town.str.title(), mode="markers", name="2022",
                             marker=dict(size=10, color="white", line=dict(color="#333", width=2)),
                             hovertemplate="%{y} 2022: %{x:.1f}%<extra></extra>"))
    fig.add_trace(go.Scatter(x=d.dem_share_2026 * 100, y=d.town.str.title(), mode="markers", name="2026",
                             marker=dict(size=10, color="#222"), customdata=np.column_stack([d.dem_swing, d.total_2026]),
                             hovertemplate="%{y} 2026: %{x:.1f}%<br>swing %{customdata[0]:+.1f} pts<br>ballots %{customdata[1]:,}<extra></extra>"))
    fig.add_vrect(x0=45, x1=55, fillcolor=PUR, opacity=0.1, line_width=0)
    apply(fig, height=900, title="The 30 biggest towns/cities by ballots: Democratic share, 2022 → 2026",
                      xaxis=dict(title="Democratic share of two-party vote (%)", range=[25, 95]), margin=dict(l=130, r=30, t=80, b=60),
                      legend=dict(orientation="h", y=1.05))
    save(fig, "16_big_cities.html")


def chart_flips(P):
    f = P[P.flipped].copy()
    f["direction"] = np.where(f.winner_2026 == "Democratic", "Republican → Democratic", "Democratic → Republican")
    g = f.groupby(["county", "direction"]).size().unstack(fill_value=0)
    top = f.sort_values("total_2026", ascending=False).head(20)
    fig = make_subplots(rows=1, cols=2, column_widths=[0.4, 0.6], specs=[[{"type": "xy"}, {"type": "table"}]],
                        subplot_titles=("Flipped precincts by county", "Largest flipped precincts (by 2026 ballots)"))
    for dname, color in (("Republican → Democratic", DEM), ("Democratic → Republican", REP)):
        if dname in g:
            fig.add_trace(go.Bar(y=g.index, x=g[dname], orientation="h", name=dname, marker_color=color), 1, 1)
    fig.add_trace(go.Table(header=dict(values=["Precinct", "County", "Ballots", "D% 2022", "D% 2026", "Flip"], fill_color="#eee", align="left"),
                           cells=dict(values=[top.WP_NAME, top.county, top.total_2026.map("{:,}".format),
                                              (top.dem_share_2022 * 100).round(1), (top.dem_share_2026 * 100).round(1), top.direction],
                                      align="left", height=26)), 1, 2)
    apply(fig, barmode="stack", height=640, title=f"Precincts that changed winner between 2022 and 2026 ({len(f)} total)",
                      legend=dict(orientation="h", y=-0.12))
    save(fig, "17_flipped_precincts.html")


def chart_moran(P, S):
    fig = go.Figure()
    cols = {"Not significant": "#c7c7c7", "High-High (D swing hot spot)": DEM, "Low-Low (R swing hot spot)": REP,
            "Low-High": "#a6cee3", "High-Low": "#fbb4ae"}
    for n, c in cols.items():
        d = P[P.lisa == n]
        fig.add_trace(go.Scattergl(x=d.swing_filled, y=d.swing_lag, mode="markers", name=f"{n} ({len(d)})",
                                   marker=dict(size=5, color=c, opacity=0.75), customdata=np.column_stack([d.WP_NAME, d.county]),
                                   hovertemplate="<b>%{customdata[0]}</b> (%{customdata[1]})<br>swing %{x:+.1f}, neighbours' avg %{y:+.1f}<extra></extra>"))
    fig.add_hline(y=0, line_color="#888"); fig.add_vline(x=0, line_color="#888")
    mi = S["spatial"]
    apply(fig, height=680, title=f"Moran scatter of swing – Moran's I = {mi['moran_I_swing']:.2f} (p={mi['moran_p_swing']:.3f}, 8 nearest neighbours)",
                      xaxis=dict(title="Precinct swing (pts)", range=[-20, 20]), yaxis=dict(title="Average swing of 8 nearest precincts", range=[-12, 12]))
    save(fig, "18_moran_scatter.html")


# ------------------------------------------------------------------------------------ dashboard
PAGES = [
    ("Maps", [("01_precinct_map.html", "Precinct map (12 layers)"), ("02_town_map.html", "Town map"), ("03_county_map.html", "County map"),
               ("19_town_winner_map.html", "Town winners"), ("20_precinct_winner_map.html", "Precinct winners")]),
    ("Results", [("04_statewide_scoreboard.html", "Statewide scoreboard"), ("05_county_dashboard.html", "Counties"),
                 ("16_big_cities.html", "Biggest towns"), ("08_rankings.html", "Rankings")]),
    ("Partisanship", [("07_partisan_distribution.html", "Distribution"), ("13_composition.html", "Composition"),
                      ("12_lean_transitions_sankey.html", "Lean transitions"), ("17_flipped_precincts.html", "Flipped precincts")]),
    ("Shifts & stats", [("06_town_precinct_scatter.html", "2022 vs 2026 scatter"), ("09_swing_drivers.html", "Swing drivers"),
                        ("10_regression_coefficients.html", "Regression"), ("11_third_party.html", "Third party"),
                        ("15_correlation_matrix.html", "Correlations"), ("18_moran_scatter.html", "Spatial clusters"),
                        ("14_archetypes.html", "Archetypes")]),
]


def md_inline(t):
    return re.sub(r"\*\*(.+?)\*\*", r"<b>\1</b>", t)


def build_dashboard():
    find = (ROOT / "outputs/findings.md").read_text().split("\n\n")[1:]
    items = "".join(f"<p>{md_inline(p)}</p>" for p in find if p.strip())
    nav = ""
    first = PAGES[0][1][0][0]
    for grp, pgs in PAGES:
        nav += f"<span class='grp'>{grp}</span>" + "".join(
            f"<button onclick=\"show('{f}',this)\">{lbl}</button>" for f, lbl in pgs)
    html = f"""<!doctype html><html><head><meta charset="utf-8"><title>MA Governor 2022 vs 2026 – Analysis Dashboard</title>
<meta name="viewport" content="width=device-width, initial-scale=1">
<style>
body{{margin:0;font-family:Inter,Arial,sans-serif;color:#222;background:#fafafa}}
header{{padding:14px 22px;background:#1f2a44;color:#fff}} header h1{{margin:0;font-size:20px}} header small{{opacity:.75}}
nav{{padding:8px 16px;background:#fff;border-bottom:1px solid #ddd;position:sticky;top:0;z-index:5}}
.grp{{font-size:11px;text-transform:uppercase;color:#777;margin:0 6px 0 14px;letter-spacing:.06em}}
button{{border:1px solid #ccd;background:#f4f5fa;border-radius:14px;padding:5px 11px;margin:3px 2px;cursor:pointer;font-size:13px}}
button.on{{background:#1f2a44;color:#fff;border-color:#1f2a44}}
iframe{{width:100%;height:calc(100vh - 150px);min-height:620px;border:0;background:#fff}}
details{{margin:12px 22px}} summary{{cursor:pointer;font-weight:600}} details p{{max-width:1000px;line-height:1.5}}
</style></head><body>
<header><h1>Massachusetts Governor – 2022 vs 2026: precinct-level analysis</h1>
<small>Interactive dashboard · every page below is a standalone HTML file in this folder</small></header>
<nav>{nav}</nav>
<details open><summary>Key findings (auto-generated from the data)</summary>{items}</details>
<iframe id="f" src="{first}"></iframe>
<script>
function show(f,b){{document.getElementById('f').src=f;document.querySelectorAll('nav button').forEach(x=>x.classList.remove('on'));b.classList.add('on');}}
document.querySelector('nav button').classList.add('on');
</script></body></html>"""
    (OUT / "index.html").write_text(html, encoding="utf-8")
    print("wrote index.html")


def main():
    P, T, C, S = load()
    build_maps(P, T, C)
    build_winner_maps(P, T)
    chart_scoreboard(P, S)
    chart_county(C)
    chart_scatter(P, T)
    chart_distribution(P)
    chart_rankings(P, T)
    chart_drivers(P)
    chart_regression(S)
    chart_third(P, S)
    chart_sankey(P)
    chart_composition(P, C)
    chart_archetypes(P)
    chart_corr(P)
    chart_cities(T)
    chart_flips(P)
    chart_moran(P, S)
    build_dashboard()


if __name__ == "__main__":
    main()

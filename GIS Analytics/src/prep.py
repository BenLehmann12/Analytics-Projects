"""Step 1 - clean the raw files, join results to precinct geometry, assign counties.

Outputs (data/processed):
  precincts.geojson   one polygon per map precinct with 2022 + 2026 results and derived metrics
  precincts.csv       same, without geometry
  towns.csv / counties.csv   aggregated results
"""
import re
from pathlib import Path

import geopandas as gpd
import numpy as np
import pandas as pd

ROOT = Path(__file__).resolve().parents[1]
RAW, PROC = ROOT / "data/raw", ROOT / "data/processed"
PROC.mkdir(parents=True, exist_ok=True)

ABBREV = {"E.": "EAST", "N.": "NORTH", "S.": "SOUTH", "W.": "WEST"}


def full_town(name: str) -> str:
    name = name.upper().strip()
    first, _, rest = name.partition(" ")
    if first in ABBREV:
        name = f"{ABBREV[first]} {rest}"
    return name


def load_results(path, year, cols):
    """Read one precinct-level results file.

    The first data row holds party labels, the last row is a TOTALS row, and
    single-precinct towns are blank (2022) or '-' (2026) in Ward/Pct.
    """
    df = pd.read_csv(path, dtype=str, keep_default_na=False)
    df = df.iloc[1:]  # drop party-label row
    df = df[df["City/Town"].str.upper() != "TOTALS"].copy()
    num = [c for c in df.columns if c not in ("City/Town", "Ward", "Pct")]
    for c in num:
        df[c] = pd.to_numeric(df[c].str.replace(",", ""), errors="coerce").fillna(0).astype(int)
    return pd.DataFrame({
        "town": df["City/Town"].map(full_town),
        "ward": df["Ward"].replace("-", "").str.strip(),
        "pct": df["Pct"].replace("", "1").str.strip(),
        f"dem_{year}": df[cols["dem"]],
        f"rep_{year}": df[cols["rep"]],
        f"third_{year}": df[cols["third"]],
        f"other_{year}": df["All Others"],
        f"blank_{year}": df["Blanks"],
        f"total_{year}": df["Total Votes Cast"],
    })


def match_to_geo(res, geo_keys):
    """Map each results row onto a geometry key (town, ward, pct).

    Results have split precincts (e.g. 6A, 21B, Chicopee 'AN') that the geometry
    file merges. Try: exact -> strip trailing letters/digits -> longest geometry
    precinct that is a prefix of the results precinct.
    """
    by_town = {}
    for t, w, p in geo_keys:
        by_town.setdefault((t, w), set()).add(p)
    by_town_all = {}
    for t, w, p in geo_keys:
        by_town_all.setdefault(t, set()).add((w, p))
    mapped = []
    for t, w, p in zip(res.town, res.ward, res.pct):
        cand = by_town.get((t, w), set())
        if p in cand:
            mapped.append(p)
            continue
        hit = None
        for stripped in (re.sub(r"[A-Za-z]+$", "", p), re.sub(r"\d+$", "", p)):
            if stripped and stripped in cand:
                hit = stripped
                break
        if hit is None:
            pref = [c for c in cand if p.startswith(c)]
            hit = max(pref, key=len) if pref else None
        if hit is None and len(by_town_all.get(t, set())) == 1:  # town has one map unit
            (hit,) = by_town_all[t]
            hit = hit[1]
        mapped.append(hit)
    res = res.copy()
    res["geo_pct"] = mapped
    return res


def build():
    r22 = load_results(RAW / "results_2022.csv", 2022,
                       dict(dem="Maura Healey", rep="Geoff Diehl", third="Kevin Reed"))
    r26 = load_results(RAW / "results_2026.csv", 2026,
                       dict(dem="Healey and Driscoll", rep="Minogue and Oliver",
                            third="James and Kittredge"))

    geo = gpd.read_file(RAW / "precincts.geojson")
    geo["ward"] = geo["WARD"].fillna("").astype(str)
    geo["pct"] = geo["PRECINCT"].astype(str)
    geo["town"] = geo["TOWN"].str.upper()
    geo_keys = list(zip(geo.town, geo.ward, geo.pct))

    merged = {}
    for yr, r in ((2022, r22), (2026, r26)):
        r = match_to_geo(r, geo_keys)
        miss = r[r.geo_pct.isna()]
        print(f"{yr}: {len(r)} result rows, {len(miss)} unmatched "
              f"({int(miss[f'total_{yr}'].sum()):,} votes)")
        if len(miss):
            print(miss[["town", "ward", "pct"]].head(15).to_string())
        r = r.dropna(subset=["geo_pct"])
        num = [c for c in r.columns if c.endswith(str(yr))]
        m = r.groupby(["town", "ward", "geo_pct"], as_index=False)[num].sum()
        merged[yr] = m.rename(columns={"geo_pct": "pct"})

    df = merged[2022].merge(merged[2026], on=["town", "ward", "pct"], how="outer", indicator=True)
    print("join status:\n", df["_merge"].value_counts().to_string())
    df = df.drop(columns="_merge")

    gdf = geo[["OBJECTID", "WP_NAME", "town", "ward", "pct", "POP_2020", "AREA_MILES", "geometry"]]
    gdf = gdf.merge(df, on=["town", "ward", "pct"], how="left")
    print("geometry rows without results:", int(gdf["total_2022"].isna().sum()),
          "| result precincts without geometry:", len(df) - int(gdf["total_2022"].notna().sum()))
    return gdf


# The bundled county polygons are simplified, so a handful of border/coastal towns land in the
# wrong county. These are corrected explicitly (Norfolk & Plymouth lists are the full official
# memberships; Middlefield is Hampshire County).
NORFOLK = {"AVON", "BELLINGHAM", "BRAINTREE", "BROOKLINE", "CANTON", "COHASSET", "DEDHAM", "DOVER",
           "FOXBOROUGH", "FRANKLIN", "HOLBROOK", "MEDFIELD", "MEDWAY", "MILLIS", "MILTON", "NEEDHAM",
           "NORFOLK", "NORWOOD", "PLAINVILLE", "QUINCY", "RANDOLPH", "SHARON", "STOUGHTON", "WALPOLE",
           "WELLESLEY", "WESTWOOD", "WEYMOUTH", "WRENTHAM"}
PLYMOUTH = {"ABINGTON", "BRIDGEWATER", "BROCKTON", "CARVER", "DUXBURY", "EAST BRIDGEWATER", "HALIFAX",
            "HANOVER", "HANSON", "HINGHAM", "HULL", "KINGSTON", "LAKEVILLE", "MARION", "MARSHFIELD",
            "MATTAPOISETT", "MIDDLEBOROUGH", "NORWELL", "PEMBROKE", "PLYMOUTH", "PLYMPTON", "ROCHESTER",
            "ROCKLAND", "SCITUATE", "WAREHAM", "WEST BRIDGEWATER", "WHITMAN"}
EXPECTED_TOWNS = {"Barnstable": 15, "Berkshire": 32, "Bristol": 20, "Dukes": 7, "Essex": 34,
                  "Franklin": 26, "Hampden": 23, "Hampshire": 20, "Middlesex": 54, "Nantucket": 1,
                  "Norfolk": 28, "Plymouth": 27, "Suffolk": 4, "Worcester": 60}


def assign_county(gdf):
    """County = county polygon with the largest overlap with the town, then known corrections."""
    cty = gpd.read_file(RAW / "counties_us.geojson")
    cty = cty[cty["STATE"] == "25"][["NAME", "geometry"]].rename(columns={"NAME": "county"}).to_crs(26986)
    towns = gdf.dissolve(by="town").reset_index()[["town", "geometry"]].to_crs(26986)
    ov = gpd.overlay(towns, cty, how="intersection", keep_geom_type=True)
    ov["area"] = ov.area
    best = ov.sort_values("area", ascending=False).drop_duplicates("town")[["town", "county"]]
    # towns with no overlap at all (islands outside the simplified polygons) -> nearest county
    lost = set(towns.town) - set(best.town)
    if lost:
        near = gpd.sjoin_nearest(towns[towns.town.isin(lost)], cty, how="left").drop_duplicates("town")
        best = pd.concat([best, near[["town", "county"]]])
    best.loc[best.town.isin(NORFOLK), "county"] = "Norfolk"
    best.loc[best.town.isin(PLYMOUTH), "county"] = "Plymouth"
    best.loc[best.town == "MIDDLEFIELD", "county"] = "Hampshire"
    counts = best.groupby("county").size().to_dict()
    bad = {k: (counts.get(k), v) for k, v in EXPECTED_TOWNS.items() if counts.get(k) != v}
    print("County town counts OK" if not bad else f"WARNING county town counts differ (got, expected): {bad}")
    return gdf.merge(best, on="town", how="left")


def add_metrics(df):
    for y in (2022, 2026):
        two = (df[f"dem_{y}"] + df[f"rep_{y}"]).replace(0, np.nan)
        tot = df[f"total_{y}"].replace(0, np.nan)
        df[f"two_party_{y}"] = df[f"dem_{y}"] + df[f"rep_{y}"]
        df[f"dem_share_{y}"] = df[f"dem_{y}"] / two          # Dem % of D+R vote
        df[f"rep_share_{y}"] = df[f"rep_{y}"] / two
        df[f"margin_{y}"] = (df[f"dem_{y}"] - df[f"rep_{y}"]) / tot * 100  # D-R, pts of all ballots
        df[f"margin_votes_{y}"] = df[f"dem_{y}"] - df[f"rep_{y}"]
        df[f"third_pct_{y}"] = df[f"third_{y}"] / tot * 100
    df["turnout_change"] = (df["total_2026"] / df["total_2022"].replace(0, np.nan) - 1) * 100
    # swing: positive = moved toward Democrats (two-party share, percentage points)
    df["dem_swing"] = (df["dem_share_2026"] - df["dem_share_2022"]) * 100
    df["margin_swing"] = df["margin_2026"] - df["margin_2022"]
    df["dem_vote_change"] = df["dem_2026"] - df["dem_2022"]
    df["rep_vote_change"] = df["rep_2026"] - df["rep_2022"]
    df["avg_dem_share"] = (df["dem_share_2022"] + df["dem_share_2026"]) / 2
    df["winner_2022"] = np.where(df["dem_2022"] >= df["rep_2022"], "Democratic", "Republican")
    df["winner_2026"] = np.where(df["dem_2026"] >= df["rep_2026"], "Democratic", "Republican")
    df["flipped"] = df["winner_2022"] != df["winner_2026"]
    if "POP_2020" in df and "AREA_MILES" in df:
        df["pop_density"] = df["POP_2020"] / df["AREA_MILES"].replace(0, np.nan)
    return df


def aggregate(df, by):
    cols = [c for c in df.columns if re.match(r"(dem|rep|third|other|blank|total)_20\d\d$", c)]
    cols += ["POP_2020", "AREA_MILES"]
    g = df.groupby(by, as_index=False)[cols].sum()
    g["n_precincts"] = df.groupby(by).size().values
    return add_metrics(g)


def main():
    gdf = assign_county(build())
    gdf = gdf.dropna(subset=["total_2022", "total_2026"])
    gdf = gdf[(gdf.total_2022 > 0) & (gdf.total_2026 > 0)].reset_index(drop=True)
    gdf = add_metrics(gdf)
    gdf.to_file(PROC / "precincts.geojson", driver="GeoJSON")
    gdf.drop(columns="geometry").to_csv(PROC / "precincts.csv", index=False)
    aggregate(gdf, ["town", "county"]).to_csv(PROC / "towns.csv", index=False)
    aggregate(gdf, ["county"]).to_csv(PROC / "counties.csv", index=False)
    print("\nStatewide totals in joined data:")
    for y in (2022, 2026):
        print(y, {k: int(gdf[f"{k}_{y}"].sum()) for k in ("dem", "rep", "third", "total")})
    print("\nTowns per county:\n", aggregate(gdf, ["town", "county"]).groupby("county").size().to_string())


if __name__ == "__main__":
    main()

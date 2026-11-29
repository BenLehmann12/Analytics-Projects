# Massachusetts Governor 2022 vs 2026 – precinct-level analysis

An end-to-end Python project: clean the raw precinct results, join them to precinct polygons, answer a set of
research questions with statistics, and publish ~20 interactive Plotly pages (maps + charts) behind one dashboard.

```
python -m pip install -r requirements.txt
python run_all.py                 # ~15 seconds
open outputs/html/index.html      # the dashboard (all pages are standalone HTML files)
jupyter lab notebooks/analysis.ipynb   # or open the notebook in VS Code
```
The county, town and precinct maps show county borders and names. Maps are SVG (no WebGL, tiles or internet needed), so they draw in any browser; scroll to zoom, drag to pan.

## Troubleshooting
* **"localhost refused to connect"** – a page was loaded through a web address that no server is answering. The HTML files
  are meant to be opened as plain files: double-click `outputs/html/03_county_map.html` (or `index.html`), or right-click →
  Open With → your browser. The address bar should start with `file:///`. In the notebook, use `show_map("03_county_map.html")`
  or `open_in_browser("03_county_map.html")`.
* **Map area is empty but the dropdown, legend and hover still work** – this happens when a page runs sandboxed (e.g. an HTML
  file opened from Jupyter's file browser, which adds a `Content-Security-Policy: sandbox` header) or when WebGL is
  unavailable: tile-style (MapLibre/WebGL) maps then draw nothing. The maps are therefore built as **SVG** maps
  (`ENGINE = "geo"` in `src/visuals.py`), which need no WebGL, web workers, tiles or internet. If you want street
  basemaps and your browser supports WebGL, set `ENGINE = "map"` and re-run (adds a Basemap dropdown).
* **Charts missing in a copied HTML file** – keep `plotly.min.js` in the same folder as the HTML pages.

## Research questions
| # | Question | Where answered |
|---|----------|----------------|
| Q1 | Who won and by how much, statewide and by county? | `04_statewide_scoreboard`, `05_county_dashboard`, `03_county_map`, `19_town_winner_map`, `20_precinct_winner_map` (winner + every candidate's % on hover) |
| Q2 | Where are the most Democratic / most Republican places? | `08_rankings`, maps, `outputs/tables/top_*.csv` |
| Q3 | Where are the purple places, and are they consistently purple? | `01/02_*_map` (purple layers), `07_partisan_distribution`, `13_composition`, `12_lean_transitions_sankey` |
| Q4 | Where did the electorate shift, and which precincts flipped? | swing layers, `06_town_precinct_scatter`, `16_big_cities`, `17_flipped_precincts` |
| Q5 | Did turnout and the Unenrolled ticket explain the shifts? | `11_third_party`, `09_swing_drivers`, `15_correlation_matrix` |
| Q6 | Does the swing depend on prior partisanship or density? | `09_swing_drivers`, `10_regression_coefficients` |
| Q7 | Are shifts spatially clustered? | `18_moran_scatter`, LISA layer in the precinct map |
| Q8 | What kinds of precincts exist? | `14_archetypes`, archetype layer in the precinct map |

## Layout
```
notebooks/analysis.ipynb        step-by-step walkthrough of Q1-Q8 (executed; also exported as analysis.html)
notebooks/build_visuals.ipynb   rebuilds every map/chart/dashboard page into outputs/html (Run All)
data/raw/          the three input files (+ MA county polygons used to assign counties)
data/processed/    cleaned precincts (GeoJSON/CSV), towns, counties, analysis flags
src/prep.py        clean, join to geometry, assign counties, compute metrics
src/validate.py    reconcile joined totals to the official TOTALS rows
src/analysis.py    Q1-Q8 tables and statistics -> outputs/tables, outputs/findings.md
src/visuals.py     all interactive pages -> outputs/html
```

## Definitions (edit at the top of `src/analysis.py`)
* **Democratic share** = D / (D + R). **Margin** = (D − R) / all ballots, in points. Third-party votes are excluded
  from the share but included in the margin and turnout metrics.
* **Swing** = 2026 D share − 2022 D share, in points (positive = toward Democrats).
* **Lean categories**: Strong R <35%, Lean R 35–45, **Purple 45–55**, Lean D 55–65, Strong D ≥65.
* **Turnout** = total ballots cast for Governor (including blanks), 2026 vs 2022.
* **Third ticket** = Libertarian (Reed) in 2022; Unenrolled (James/Kittredge) in 2026 – not the same kind of
  candidate, so compare their shares with care.

## Data issues handled
* Ward/Pct are blank (2022) or `-` (2026) for single-precinct towns; the first data row is a party-label row.
* Town names abbreviated in the CSVs (`E. BRIDGEWATER`) vs full names in the GeoJSON.
* The GeoJSON has 2,256 map precincts; the CSVs have ~2,390 because split precincts (`6A`, `21B`, Chicopee `AN`)
  are merged on the map. Results are summed onto the map precinct so both years share identical geometry.
* County is not in any input. It is assigned by largest polygon overlap with Census county shapes, then corrected
  for border towns and **asserted against the official town count of each of the 14 counties**.
* After joining, totals reconcile to the official TOTALS rows within 0.02% (one Newburyport precinct, "Pct P",
  has no polygon).

## Statistics used
Vote-weighted means and correlations; paired t-test and Wilcoxon on precinct shares; bootstrap CI for statewide
swing; Kruskal–Wallis across counties; weighted OLS with HC3 robust errors (swing ~ prior share + density + turnout
change + third-party gain); weighted regressions of D/R change on third-party gain; global Moran's I and local
Moran (LISA) on 8-nearest-neighbour weights; k-means (k=5) archetypes on lean, swing, turnout change and density.

## Caveats
* Precinct results are an ecological view: relationships between places do not prove how individual voters behaved.
* 2020-census population (`POP_2020`) is the only demographic input; there is no party registration or income data.
* Small precincts are noisy, so rankings and scatter plots apply minimum-ballot floors (see `src/analysis.py`).

## Ideas to extend
Add voter registration by party or ACS demographics (education, income, race) and rerun the regression; compare
with the 2018/2020/2024 races; model the swing with a spatial-lag regression; add a town search / precinct drill-down.

https://github.com/BenLehmann12/Analytics-Projects/blob/main/GIS%20Analytics/Massachusetts%20Election/MAdemo1.mp4

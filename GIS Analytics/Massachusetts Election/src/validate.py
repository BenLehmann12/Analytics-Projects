"""Reconcile the joined precinct data against the official TOTALS rows in the raw CSVs."""
from pathlib import Path

import pandas as pd

ROOT = Path(__file__).resolve().parents[1]


def main():
    P = pd.read_csv(ROOT / "data/processed/precincts.csv")
    spec = {2022: ("Maura Healey", "Geoff Diehl", "Kevin Reed"),
            2026: ("Healey and Driscoll", "Minogue and Oliver", "James and Kittredge")}
    print(f"{'year':<5}{'field':<7}{'official':>12}{'joined':>12}{'missing':>9}{'%':>8}")
    worst = 0
    for y, cols in spec.items():
        raw = pd.read_csv(ROOT / f"data/raw/results_{y}.csv", dtype=str, keep_default_na=False)
        row = raw[raw["City/Town"].str.upper() == "TOTALS"].iloc[0]
        n = lambda c: int(row[c].replace(",", ""))
        off = dict(dem=n(cols[0]), rep=n(cols[1]), third=n(cols[2]), total=n("Total Votes Cast"))
        for k in ("dem", "rep", "third", "total"):
            j = int(P[f"{k}_{y}"].sum())
            pct = (off[k] - j) / off[k] * 100
            worst = max(worst, abs(pct))
            print(f"{y:<5}{k:<7}{off[k]:>12,}{j:>12,}{off[k] - j:>9,}{pct:>7.3f}%")
    print(f"\nLargest gap: {worst:.3f}% (Newburyport 'Ward 1 Pct P' has no map polygon and is left out).")
    assert worst < 0.1, "joined data deviates from official totals by more than 0.1%"
    print("Reconciliation OK")


if __name__ == "__main__":
    main()

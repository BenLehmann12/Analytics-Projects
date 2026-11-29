"""Run the whole project:  python run_all.py   ->  open outputs/html/index.html"""
import time

from src import analysis, prep, validate, visuals

for name, fn in [("1/4 prepare data", prep.main), ("2/4 validate", validate.main),
                 ("3/4 analysis & statistics", analysis.main), ("4/4 interactive visuals", visuals.main)]:
    t = time.time()
    print(f"\n=== {name} ===")
    fn()
    print(f"[{time.time() - t:.0f}s]")
print("\nDone. Open outputs/html/index.html")

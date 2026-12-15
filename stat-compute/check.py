"""Verify the public synthetic R fixture using Python's standard library."""
import csv
import math
import statistics
import sys
from pathlib import Path
out = Path("stat-compute/out")
with (out / "fixture.csv").open(newline="") as f:
    row = next(csv.DictReader(f))
values = {k: float(v) for k, v in row.items()}
assert math.isclose(values["mean"], statistics.mean([2,4,6,8]), abs_tol=1e-10)
assert math.isclose(values["variance"], statistics.variance([2,4,6,8]), abs_tol=1e-10)
assert math.isclose(values["optimum"], .375, abs_tol=1e-7)
# Independent exact binomial tail check, k=5,n=10, equal-tail CI
lo, hi = values["exact_ci_lo"], values["exact_ci_hi"]
assert abs(sum(math.comb(10,k)*lo**k*(1-lo)**(10-k) for k in range(5,11))-.025)<1e-9
assert abs(sum(math.comb(10,k)*hi**k*(1-hi)**(10-k) for k in range(6))-.025)<1e-9
(out / "python-validation.txt").write_text(f"PASS\nPython {sys.version}\n")
print("Cross-language fixture passed")

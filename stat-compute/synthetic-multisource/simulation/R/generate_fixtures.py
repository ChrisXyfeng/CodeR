"""Generate deterministic cross-language fixtures; no confirmatory simulations."""
import csv
from pathlib import Path
import sys
import numpy as np
sys.path.insert(0, str(Path("simulation/pilot/python_reference").resolve()))
from pilot import fit, N
out=Path(sys.argv[1]);out.mkdir(parents=True,exist_ok=True)
rng=np.random.default_rng(115)
ds=[(.03,.03),(.20,.20),(.03,.20),(.20,.03),(.30,.30)]
with (out/"fixture_counts.csv").open("w",newline="") as f, (out/"fixture_expected.csv").open("w",newline="") as g:
    w=csv.writer(f);e=csv.writer(g)
    w.writerow(["case","row","k","size","D1","D2"]+["c"+str(i) for i in range(1,7)])
    e.writerow(["case","row","method","lo","hi","L","q","W"])
    case=0
    for k in [1,2,3]:
        for size,n0 in enumerate(N,1):
            n=np.array(n0)
            for D in ds:
                case+=1
                counts=np.vstack([np.zeros(6,int),n,rng.integers(0,n+1,size=(30,6))])
                # Avoid floating equality at .05 in historical Python reference;
                # exact threshold is separately checked by R regression test.
                y=counts/n
                counts=counts[~np.any(np.isclose(abs(y[:,[1,3]]-y[:,[0]]),.05,atol=1e-12,rtol=0),axis=1)]
                ans=fit(counts,n,k,D,.15)
                for i,c in enumerate(counts,1):
                    w.writerow([case,i,k,size,*D,*c])
                for m,arrays in ans.items():
                    for i,vals in enumerate(zip(*arrays),1):
                        e.writerow([case,i,m,*["" if np.isnan(v) else repr(float(v)) for v in vals]])
print("Generated",case,"fixture designs")

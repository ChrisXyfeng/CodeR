"""Fixed arithmetic examples only; no qualified estimator."""
import math,json
def check():
    lo=.5*.1+.3*.3
    hi=lo+.2
    t=.5*.25+.3*.5+.2*.625
    out={"control_bound":[lo,hi],"rd_bound":[t-hi,t-lo],
         "restricted_rd":(.5*.25+.3*.5-lo)/.8,
         "misclassified_rd":(.9*.2+.02*.8)-(.7*.2+.1*.8),
         "crude_rd":(.2*.2+.8*.8)-(.8*.1+.2*.5),
         "standardized_rd":.5*(.2-.1)+.5*(.8-.5),
         "kish":100/52,"fixed_smd":[(10-12)/4,(10-10.4)/4],
         "joint_support":len({(0,0),(1,1)}&{(0,1),(1,0)})/2}
    expected={"control_bound":[.14,.34],"rd_bound":[.06,.26],"restricted_rd":.16875,
              "misclassified_rd":-.024,"crude_rd":.5,"standardized_rd":.2,
              "kish":25/13,"fixed_smd":[-.5,-.1],"joint_support":0}
    for k,e in expected.items():
        a=out[k]
        if isinstance(e,list): assert all(math.isclose(x,y,abs_tol=1e-12) for x,y in zip(a,e)),k
        else: assert math.isclose(a,e,abs_tol=1e-12),k
    return out
if __name__=="__main__":print(json.dumps(check(),indent=2))

"""Generic fixed synthetic data-quality arithmetic; not a clinical estimator."""
import math,json
def check():
    bounds=lambda n,obs,events:(events/n,(events+n-obs)/n)
    a,b=bounds(100,60,30),bounds(100,90,36)
    cif=.2/.5*(1-math.exp(-.5*2))
    net=1-math.exp(-.2*2)
    early=.8*.1+.2*.4
    late=.2*.1+.8*.4
    # Explicit three-state field count: valid 70, invalid 10, missing 20.
    # Expected instances exclude structurally inapplicable rows by definition.
    # Phenotype stratified verification: sampling fractions .5 and .1.
    tp,fp,fn,tn=40/.5,10/.5,5/.1,45/.1
    out=dict(rd_bounds=[a[0]-b[1],a[1]-b[0]],complete_case_rd=30/60-36/90,
      cif=cif,net=net,crude_drift=late-early,standardized_drift=.5*(.5-.4),
      nonmissing=80/100,valid_complete=70/100,valid_observed=70/80,
      weighted_se=tp/(tp+fn),weighted_sp=tn/(tn+fp),weighted_ppv=tp/(tp+fp),
      weighted_npv=tn/(tn+fn),naive_se=40/45)
    expected=dict(rd_bounds=[-.16,.34],complete_case_rd=.1,cif=.4*(1-math.exp(-1)),
      net=1-math.exp(-.4),crude_drift=.18,standardized_drift=.05,
      nonmissing=.8,valid_complete=.7,valid_observed=.875,
      weighted_se=80/130,weighted_sp=450/470,weighted_ppv=.8,weighted_npv=.9,naive_se=40/45)
    for k,e in expected.items():
        v=out[k]
        if isinstance(e,list): assert len(e)==len(v) and all(math.isclose(x,y,abs_tol=1e-12) for x,y in zip(v,e)),k
        else: assert math.isclose(v,e,abs_tol=1e-12),k
    return out
if __name__=="__main__": print(json.dumps(check(),indent=2))

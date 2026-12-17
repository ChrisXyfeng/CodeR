"""Review priority for generic declarative planning outcomes, not a scope decision."""
from planning_rules import evaluate, require, identifier

VERSION = "1.0"


def review_queue(facts, rules, focus=()):
    """Compute priorities without modifying facts, matches, or unknowns.

    focus is an explicit author request to inspect named targets, not an
    assertion that a rule applies. A partially satisfied rule is a signal
    for timely clarification. Deferred unknowns remain open.
    """
    result=evaluate(facts,rules)
    require(isinstance(focus,(tuple,list)) and all(identifier(x) for x in focus)
            and len(focus)==len(set(focus)), "invalid focus")
    targets={x["target"]:x for x in result["targets"]}
    require(set(focus)<=set(targets),"unknown focus target")
    rows=[]
    for target,t in targets.items():
        unresolved=[x for x in result["trace"] if x["target"]==target and x["outcome"]=="unknown"]
        signal=any(term["outcome"]=="yes" for x in unresolved for term in x["all"]+x["any"])
        explicit=target in focus
        if t["status"]=="CANDIDATE":
            priority="CANDIDATE_REVIEW"
        elif t["status"]=="REVIEW":
            priority="FOCUSED_UNKNOWN" if explicit or signal else "DEFERRED_UNKNOWN"
        else:
            priority="FOCUSED_NOT_TRIGGERED" if explicit else "NOT_TRIGGERED"
        rows.append(dict(target=target,match_status=t["status"],priority=priority,
                         explicitly_focused=explicit,partial_match=signal,
                         unresolved_rules=t["unresolved_rules"],unresolved_facts=t["unresolved_facts"]))
    return dict(version=VERSION,rows=rows,unknowns_remain_open=True,
                scientific_exclusion=False,execution_authorized=False,release=False)

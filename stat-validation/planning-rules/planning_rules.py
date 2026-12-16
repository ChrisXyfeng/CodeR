"""Generic declarative planning rules. No domain registry, private inputs or execution."""
import re

VERSION = "1.0"
VALUES = {"yes", "no", "unknown"}
ID = re.compile(r"[A-Za-z][A-Za-z0-9_-]{0,63}")


def require(ok, message):
    if not ok:
        raise ValueError(message)


def identifier(x):
    return isinstance(x, str) and ID.fullmatch(x) is not None


def evaluate(facts, rules):
    """Return rule outcomes and exact unresolved facts, not execution authority.

    Each rule has id, target, all, any. Terms are {fact, equals} where
    equals is yes/no; omitted facts are unknown. Empty all/any is neutral;
    both empty is an explicit unconditional rule. All rules are evaluated.
    """
    require(isinstance(facts, dict) and all(identifier(k) and isinstance(v,str) and v in VALUES
                                           for k,v in facts.items()), "invalid facts")
    require(isinstance(rules,list) and len(rules)<=1000, "invalid rules")
    seen=set()
    rows=[]
    for rule in rules:
        require(isinstance(rule,dict) and set(rule)=={"id","target","all","any"}, "invalid rule")
        rid,target=rule["id"],rule["target"]
        require(identifier(rid) and identifier(target) and rid not in seen, "duplicate/invalid rule id")
        seen.add(rid)
        def group(name):
            terms=rule[name]
            require(isinstance(terms,list) and len(terms)<=100, "invalid terms")
            results=[]
            keys=set()
            for t in terms:
                require(isinstance(t,dict) and set(t)=={"fact","equals"}, "invalid term")
                k,wanted=t["fact"],t["equals"]
                require(identifier(k) and isinstance(wanted,str) and wanted in {"yes","no"}, "invalid predicate")
                require((k,wanted) not in keys, "duplicate predicate")
                keys.add((k,wanted))
                observed=facts.get(k,"unknown")
                results.append(dict(fact=k,expected=wanted,observed=observed,
                                    outcome="unknown" if observed=="unknown" else "yes" if observed==wanted else "no"))
            return results
        a,b=group("all"),group("any")
        # Reject impossible conjunction even if a different term is false.
        require(len({x["fact"] for x in a})==len(a), "contradictory conjunction")
        av={x["outcome"] for x in a};bv={x["outcome"] for x in b}
        aa="no" if "no" in av else "unknown" if "unknown" in av else "yes"
        bb="yes" if not b or "yes" in bv else "unknown" if "unknown" in bv else "no"
        outcome="no" if "no" in (aa,bb) else "unknown" if "unknown" in (aa,bb) else "yes"
        unknown=sorted({x["fact"] for g,v in ((a,aa),(b,bb)) if v=="unknown"
                        for x in g if x["outcome"]=="unknown"}) if outcome=="unknown" else []
        rows.append(dict(rule=rid,target=target,outcome=outcome,unresolved_facts=unknown,all=a,any=b))
    targets=[]
    for target in sorted({x["target"] for x in rows}):
        rr=[x for x in rows if x["target"]==target]
        status="CANDIDATE" if any(x["outcome"]=="yes" for x in rr) else "REVIEW" if any(x["outcome"]=="unknown" for x in rr) else "NOT_TRIGGERED"
        targets.append(dict(target=target,status=status,matched_rules=sorted(x["rule"] for x in rr if x["outcome"]=="yes"),
                            unresolved_rules=sorted(x["rule"] for x in rr if x["outcome"]=="unknown"),
                            unresolved_facts=sorted({f for x in rr for f in x["unresolved_facts"]})))
    return dict(version=VERSION,targets=targets,trace=rows,execution_authorized=False,release=False)

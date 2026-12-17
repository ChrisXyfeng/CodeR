"""Generic scoped evidence-use facts, independent of study or workflow registries."""
from planning_rules import require, identifier, VALUES

VERSION="1.0"


def derive_roles(roles, uses, inventory_complete):
    """Aggregate declared source-use assertions within ONE caller-defined scope.

    Each source appears once with an explicit mapping role -> yes/no/unknown.
    A yes is positive evidence of a declared use; it never implies another role.
    Missing assertions remain unknown, even if the source inventory is complete.
    Complete empty inventory means no source uses; incomplete means unknown
    unless an affirmative assertion exists. No permissions or scientific approval.
    """
    require(isinstance(roles,(list,tuple)) and 0<len(roles)<=64
            and all(identifier(x) for x in roles) and len(roles)==len(set(roles)), "invalid roles")
    require(isinstance(inventory_complete,str) and inventory_complete in VALUES,"invalid completeness")
    require(isinstance(uses,list) and len(uses)<=256,"invalid source-use list")
    ids=set()
    for row in uses:
        require(isinstance(row,dict) and set(row)=={"source","roles"},"invalid use")
        source=row["source"]; flags=row["roles"]
        require(identifier(source) and source not in ids,"duplicate/invalid source")
        ids.add(source)
        require(isinstance(flags,dict) and set(flags)<=set(roles)
                and all(isinstance(v,str) and v in VALUES for v in flags.values()),"invalid role assertion")
    trace=[]
    for role in sorted(roles):
        by_source={x["source"]:x["roles"].get(role,"unknown") for x in uses}
        values=set(by_source.values())
        status="yes" if "yes" in values else "unknown" if inventory_complete!="yes" or "unknown" in values else "no"
        trace.append(dict(role=role,status=status,source_assertions=dict(sorted(by_source.items())),
                          inventory_complete=inventory_complete))
    return dict(version=VERSION,facts={x["role"]:x["status"] for x in trace},trace=trace,
                scientific_review=False,execution_authorized=False,release=False)

"""Generic lossless review grouping. No decisions, no private domain rules."""
import hashlib
import json
import re
from planning_rules import require, identifier

VERSION="1.0"
KINDS={"fact","conflict","method","knowledge","authority","review","unclassified"}
PRIORITIES=("BLOCKING","FOCUSED","REVIEW","DEFERRED")
RANK={x:i for i,x in enumerate(PRIORITIES)}


def canonical(x):
    return json.dumps(x,sort_keys=True,separators=(",",":"),ensure_ascii=True,allow_nan=False).encode()


def digest(x):
    return hashlib.sha256(canonical(x)).hexdigest()


def group_issues(scope, issues):
    """Group explicitly typed issues within one scope.

    Identity is (kind,key) within scope. Every distinct issue ID is retained.
    The most urgent member determines queue priority. Grouping cannot resolve,
    waive, authorize or redefine the underlying issues.
    """
    require(isinstance(scope,dict) and bool(scope) and len(scope)<=16
            and all(identifier(k) and isinstance(v,str) and re.fullmatch(r'[A-Za-z0-9_-]{1,64}',v) for k,v in scope.items()),"invalid scope")
    require(isinstance(issues,list) and len(issues)<=10000,"invalid issue list")
    buckets={};seen=set()
    for row in issues:
        require(isinstance(row,dict) and set(row)=={"id","kind","key","priority","original","affected"},"invalid issue")
        i,k,key,p,original,affected=(row[x] for x in ("id","kind","key","priority","original","affected"))
        require(isinstance(i,str) and 0<len(i)<=512 and i not in seen,"duplicate/invalid issue id")
        require(isinstance(k,str) and k in KINDS and identifier(key),"invalid grouping key")
        require(isinstance(p,str) and p in RANK,"invalid priority")
        require(isinstance(original,str) and 0<len(original)<=2048,"invalid original issue")
        require(isinstance(affected,list) and len(affected)<=128 and all(identifier(x) for x in affected)
                and len(affected)==len(set(affected)),"invalid affected entities")
        seen.add(i)
        buckets.setdefault((k,key),[]).append(dict(row,affected=sorted(affected)))
    out=[]
    for (kind,key),members in buckets.items():
        members=sorted(members,key=lambda x:x["id"])
        priority=min((x["priority"] for x in members),key=RANK.get)
        out.append(dict(group_id=digest(dict(scope=scope,kind=kind,key=key)),kind=kind,key=key,
                        priority=priority,status="OPEN",member_count=len(members),members=members,
                        affected=sorted({a for x in members for a in x["affected"]})))
    out.sort(key=lambda x:(RANK[x["priority"]],x["kind"],x["key"]))
    require(len(seen)==sum(x["member_count"] for x in out),"loss of issues")
    return dict(version=VERSION,scope=dict(scope),issue_count=len(seen),group_count=len(out),groups=out,
                all_issues_open=True,execution_authorized=False,release=False)

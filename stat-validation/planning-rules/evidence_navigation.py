"""Literal evidence navigation, not semantic extraction or fact adjudication."""
import re
import unicodedata
from planning_rules import require
from document_projection import sha,bind_span

VERSION="1.0"


def normalized(x):
    return unicodedata.normalize("NFKC",x).casefold()


def matches(term,text):
    t=normalized(term);s=normalized(text)
    # ASCII word boundaries prevent matching "trial" in "industrial".
    a=r"(?<![a-z0-9_])" if re.match(r"[a-z0-9_]",t[0]) else ""
    b=r"(?![a-z0-9_])" if re.match(r"[a-z0-9_]",t[-1]) else ""
    return re.search(a+re.escape(t)+b,s) is not None


def navigate(index,requests,limit=8):
    """Rank by distinct literal cues, retain entire unit and exact location.
    No inferred polarity, no cross-source precedence; no hit != absence.
    """
    require(isinstance(index,dict) and len(index)<=256,"index")
    require(isinstance(requests,list) and len(requests)<=500 and type(limit) is int and 1<=limit<=30,"requests")
    seen=set();out=[]
    # Validate all index identities and count resource usage, even when no hit.
    total=0
    for sid,d in index.items():
        require(isinstance(sid,str) and re.fullmatch(r"[A-Za-z0-9_-]{1,64}",sid) is not None,"source id")
        require(isinstance(d,dict) and sha(d["projection"])==d["projection_sha256"],"projection drift")
        total+=len(d["units"]);require(total<=100000,"unit inventory")
    for req in requests:
        require(isinstance(req,dict) and set(req)=={"key","terms"},"request fields")
        key,terms=req["key"],req["terms"]
        require(isinstance(key,str) and 0<len(key)<=200 and key not in seen,"request identity")
        seen.add(key)
        require(isinstance(terms,list) and 0<len(terms)<=24 and all(isinstance(t,str) and 2<=len(t.strip())<=120 for t in terms),"terms")
        require(len({normalized(t) for t in terms})==len(terms),"duplicate cues")
        hits=[];ineligible=0
        for sid,d in sorted(index.items()):
            for u in d["units"]:
                found=sorted(t for t in terms if matches(t,u["text"]))
                if not found:continue
                if not u["evidence_candidate"]:
                    ineligible+=1;continue
                b=bind_span(d,u["start"],u["end"],u["sha256"])
                require(sha(u["text"].encode("utf-8"))==u["sha256"],"unit text drift")
                hits.append(dict(source=sid,**b,matched_terms=found,score=len(found),
                                 candidate_value="unknown",decision="pending"))
        hits.sort(key=lambda h:(-h["score"],h["source"],h["start"]))
        out.append(dict(key=key,status="CANDIDATE_LOCATORS" if hits else "NO_LITERAL_HIT",
                        total_hits=len(hits),ineligible_hits=ineligible,truncated=len(hits)>limit,hits=hits[:limit],
                        candidate_value="unknown",scientific_review="OPEN"))
    return dict(version=VERSION,rows=sorted(out,key=lambda x:x["key"]),retrieval="LITERAL_NAVIGATION_ONLY",
                completeness_verified=False,scientific_entailment_verified=False,
                execution_authorized=False,release=False)

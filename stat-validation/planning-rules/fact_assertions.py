"""Generic byte-bound assertion adjudication. No document interpretation or authority."""
import hashlib
import re
from planning_rules import require

VERSION="1.0"
VALUES={"yes","no","unknown"}
ID=re.compile(r"[A-Za-z0-9_-]{1,64}")
KEY=re.compile(r"[A-Za-z][A-Za-z0-9_:-]{0,199}")
HEX=re.compile(r"[0-9a-f]{64}")


def ident(x):return isinstance(x,str) and ID.fullmatch(x) is not None
def key(x):return isinstance(x,str) and KEY.fullmatch(x) is not None
def text(x):return isinstance(x,str) and 0<len(x.strip())<=1000
def hexval(x):return isinstance(x,str) and HEX.fullmatch(x) is not None
def sha(b):return hashlib.sha256(b).hexdigest()


def adjudicate(sources,assertions):
    """Inputs are declared source versions and author decisions, not extracted facts.

    Hashes and UTF-8 byte spans prove consistency of supplied bytes only.
    Only current-source, accepted, non-assumption yes/no assertions can
    contribute a candidate fact. Any opposing current non-rejected fact
    prevents promotion. No voting, timestamps, or automatic precedence.
    """
    require(isinstance(sources,dict) and len(sources)<=256,"source inventory")
    for sid,s in sources.items():
        require(ident(sid) and isinstance(s,dict) and set(s)=={"sha256","status","content"},"source")
        require(s["status"] in ("current","superseded","unknown") and hexval(s["sha256"])
                and isinstance(s["content"],bytes) and len(s["content"])<=16*1024*1024,"source fields")
        require(sha(s["content"])==s["sha256"],"source drift")
        try:s["content"].decode("utf-8")
        except UnicodeError:raise ValueError("source not UTF-8") from None
    require(isinstance(assertions,list) and len(assertions)<=2000,"assertion inventory")
    seen=set();buckets={}
    for a in assertions:
        require(isinstance(a,dict) and set(a)=={"id","key","value","kind","source","start","end","excerpt_sha256","decision","reviewer","reason"},"assertion fields")
        i,k,v=a["id"],a["key"],a["value"]
        require(ident(i) and i not in seen and key(k) and isinstance(v,str) and v in VALUES,"assertion identity/value")
        seen.add(i)
        require(a["kind"] in ("fact","assumption") and a["decision"] in ("accepted","pending","rejected"),"assertion state")
        if a["decision"]=="pending":require(a["reviewer"] is None and a["reason"] is None,"pending review fields")
        else:require(ident(a["reviewer"]) and text(a["reason"]),"author decision provenance")
        require(ident(a["source"]) and a["source"] in sources and hexval(a["excerpt_sha256"]),"assertion source")
        s=sources[a["source"]];b=s["content"];lo,hi=a["start"],a["end"]
        require(type(lo) is int and type(hi) is int and 0<=lo<hi<=len(b) and hi-lo<=65536,"byte span")
        excerpt=b[lo:hi]
        try:decoded=excerpt.decode("utf-8")
        except UnicodeError:raise ValueError("span not UTF-8") from None
        require(bool(decoded.strip()) and sha(excerpt)==a["excerpt_sha256"],"excerpt mismatch")
        member=dict(a,source_sha256=s["sha256"],source_status=s["status"])
        buckets.setdefault(k,[]).append(member)
    rows=[]
    for k,members in sorted(buckets.items()):
        m=sorted(members,key=lambda a:a["id"])
        live=[a for a in m if a["source_status"]=="current" and a["kind"]=="fact"
              and a["decision"]!="rejected" and a["value"] in ("yes","no")]
        possible={a["value"] for a in live}
        accepted=[a for a in live if a["decision"]=="accepted"]
        # Unknown-version assertions with an opposing value also prevent promotion.
        uncertain={a["value"] for a in m if a["source_status"]=="unknown" and a["kind"]=="fact"
                   and a["decision"]!="rejected" and a["value"] in ("yes","no")}
        if len(possible|uncertain)>1:
            status="CONFLICT_OPEN";value="unknown";support=[]
        elif accepted:
            status="AUTHOR_ACCEPTED_CANDIDATE";value=accepted[0]["value"];support=[a["id"] for a in accepted]
        else:
            status="REVIEW_OPEN";value="unknown";support=[]
        rows.append(dict(key=k,value=value,status=status,support=support,members=m))
    return dict(version=VERSION,rows=rows,assertion_count=len(seen),
                source_count=len(sources),source_byte_integrity_checked=True,
                scientific_entailment_verified=False,independent_review=False,
                execution_authorized=False,release=False)

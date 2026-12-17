import unittest
from fact_assertions import adjudicate,sha

def source(b,status="current"):return dict(content=b,sha256=sha(b),status=status)
S={"A":source("中文 yes".encode()),"B":source(b"no")}
def item(i,source_id="A",value="yes",decision="accepted",kind="fact",k="purpose"):
    b=S[source_id]["content"]
    return dict(id=i,key=k,value=value,kind=kind,source=source_id,start=0,end=len(b),excerpt_sha256=sha(b),
                decision=decision,reviewer=None if decision=="pending" else "AUTHOR",reason=None if decision=="pending" else "Synthetic review")


class Facts(unittest.TestCase):
    def get(self,a,s=S):return adjudicate(s,a)["rows"][0]
    def test_accepted(self):
        r=self.get([item("1")]);self.assertEqual(r["value"],"yes");self.assertEqual(r["support"],["1"])
    def test_conflict_accepted(self):
        self.assertEqual(self.get([item("1"),item("2","B","no")])["status"],"CONFLICT_OPEN")
    def test_pending_opposition(self):
        self.assertEqual(self.get([item("1"),item("2","B","no","pending")])["value"],"unknown")
    def test_unknown_source_version_opposition(self):
        s=dict(S,B=source(b"no","unknown"))
        self.assertEqual(self.get([item("1"),item("2","B","no","pending")],s)["value"],"unknown")
    def test_explicit_rejection_preserved(self):
        r=self.get([item("1"),item("2","B","no","rejected")])
        self.assertEqual(r["value"],"yes");self.assertEqual(len(r["members"]),2)
    def test_assumption_not_fact(self):
        self.assertEqual(self.get([item("1",kind="assumption")])["value"],"unknown")
    def test_pending_not_fact(self):
        self.assertEqual(self.get([item("1",decision="pending")])["value"],"unknown")
    def test_superseded_not_fact(self):
        self.assertEqual(self.get([item("1")],dict(S,A=source(S["A"]["content"],"superseded")))["value"],"unknown")
    def test_source_drift(self):
        with self.assertRaises(ValueError):self.get([item("1")],dict(S,A=dict(S["A"],content=b"changed")))
    def test_excerpt_drift(self):
        with self.assertRaises(ValueError):self.get([dict(item("1"),excerpt_sha256="a"*64)])
    def test_utf8_boundary(self):
        with self.assertRaises(ValueError):self.get([dict(item("1"),start=1,excerpt_sha256=sha(S["A"]["content"][1:]))])
    def test_scope_keys_independent(self):
        a=adjudicate(S,[item("1",k="role:D1:reference"),item("2","B","no",k="role:D2:reference")])
        self.assertEqual([r["value"] for r in a["rows"]],["yes","no"])
    def test_invalid(self):
        for rows in ([item("1"),item("1")],[dict(item("1"),reviewer=None)],[dict(item("1"),start=True)],[dict(item("1"),source="X")]):
            with self.assertRaises(ValueError):adjudicate(S,rows)
    def test_deterministic_and_denied(self):
        a=[item("1"),item("2","B","no","pending")]
        r=adjudicate(S,a)
        self.assertEqual(r,adjudicate(S,list(reversed(a))))
        self.assertFalse(r["scientific_entailment_verified"])
        self.assertFalse(r["execution_authorized"])
        self.assertFalse(r["release"])
        self.assertNotIn("content",r["rows"][0]["members"][0])


if __name__=="__main__":unittest.main(verbosity=2)

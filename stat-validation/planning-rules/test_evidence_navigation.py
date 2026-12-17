import unittest
from document_projection import extract
from evidence_navigation import navigate

def doc(t):return extract(t.encode("utf-8"),"md")
def req(key="purpose",terms=None):return dict(key=key,terms=terms or ["trial","benchmark"])
def get(s,terms=None):return navigate({"D":doc(s)},[req(terms=terms)])["rows"][0]


class Navigation(unittest.TestCase):
    def test_positive_and_negated_are_pending(self):
        o=get("trial benchmark\nNo trial was conducted")
        self.assertEqual(o["total_hits"],2)
        self.assertTrue(all(x["candidate_value"]=="unknown" and x["decision"]=="pending" for x in o["hits"]))
    def test_no_hit_not_no(self):
        o=get("unrelated")
        self.assertEqual(o["status"],"NO_LITERAL_HIT");self.assertEqual(o["candidate_value"],"unknown")
    def test_boundaries(self):
        self.assertEqual(get("industrial\nTRIAL",["trial"])["total_hits"],1)
    def test_chinese_and_unicode(self):
        self.assertEqual(get("研究目标：真实世界研究；ＲＣＴ",["真实世界","RCT"])["hits"][0]["score"],2)
    def test_rank_and_truncation(self):
        i={"B":doc("trial"),"A":doc("trial benchmark\ntrial")}
        o=navigate(i,[req()],1)["rows"][0]
        self.assertEqual(o["total_hits"],3);self.assertTrue(o["truncated"])
        self.assertEqual(o["hits"][0]["source"],"A")
        self.assertEqual(o["hits"][0]["score"],2)
    def test_exact_locator(self):
        o=get("no match\ntrial")
        h=o["hits"][0];self.assertEqual(h["locator"],{"line":2})
        self.assertIn("original_sha256",h);self.assertIn("projection_sha256",h)
    def test_ineligible(self):
        d=doc("trial");d["units"][0]["evidence_candidate"]=False
        o=navigate({"D":d},[req()])["rows"][0]
        self.assertEqual(o["ineligible_hits"],1);self.assertEqual(o["total_hits"],0)
    def test_tampering(self):
        d=doc("trial");d["units"][0]["text"]="trial fake"
        with self.assertRaises(ValueError):navigate({"D":d},[req()])
    def test_projection_drift(self):
        d=doc("trial");d["projection"]=b"other"
        with self.assertRaises(ValueError):navigate({"D":d},[req()])
    def test_invalid(self):
        for a in ([req(),req()],[req(terms=["trial","TRIAL"])],[req(terms=["x"])]):
            with self.assertRaises(ValueError):navigate({"D":doc("trial")},a)
    def test_determinism_and_deny(self):
        a={"A":doc("trial"),"B":doc("benchmark")}
        o=navigate(a,[req("K1"),req("K2")])
        self.assertEqual(o,navigate(dict(reversed(list(a.items()))),[req("K2"),req("K1")]))
        self.assertFalse(o["scientific_entailment_verified"]);self.assertFalse(o["execution_authorized"]);self.assertFalse(o["release"])


if __name__=="__main__":unittest.main(verbosity=2)

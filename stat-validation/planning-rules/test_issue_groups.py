import unittest
from issue_groups import group_issues

SCOPE={"project":"SYN","claim":"C1","estimand":"E1"}
def issue(i,kind="fact",key="source_role",p="REVIEW",affected=()):
    return dict(id=i,kind=kind,key=key,priority=p,original="original "+i,affected=list(affected))


class Groups(unittest.TestCase):
    def test_lossless_shared_fact(self):
        rows=[issue("edge1",affected=["Q1","Q2"]),issue("edge2",p="FOCUSED",affected=["Q3"]),
              issue("context",affected=["W1"])]
        o=group_issues(SCOPE,rows)
        self.assertEqual(o["issue_count"],3)
        self.assertEqual(o["group_count"],1)
        self.assertEqual(o["groups"][0]["priority"],"FOCUSED")
        self.assertEqual(o["groups"][0]["affected"],["Q1","Q2","Q3","W1"])
        self.assertEqual({m["id"]:m["original"] for m in o["groups"][0]["members"]},
                         {m["id"]:m["original"] for m in rows})

    def test_no_cross_kind_merge(self):
        x=group_issues(SCOPE,[issue("1"),issue("2","conflict")])
        self.assertEqual(x["group_count"],2)

    def test_scope_identity(self):
        a=group_issues(SCOPE,[issue("1")])["groups"][0]["group_id"]
        b=group_issues(dict(SCOPE,claim="C2"),[issue("1")])["groups"][0]["group_id"]
        self.assertNotEqual(a,b)

    def test_stable_group_id_across_membership_change(self):
        a=group_issues(SCOPE,[issue("1")])["groups"][0]["group_id"]
        b=group_issues(SCOPE,[issue("1"),issue("2")])["groups"][0]["group_id"]
        self.assertEqual(a,b)

    def test_priority_not_resolution(self):
        o=group_issues(SCOPE,[issue("1",p="DEFERRED"),issue("2",p="BLOCKING")])
        self.assertEqual(o["groups"][0]["priority"],"BLOCKING")
        self.assertTrue(o["all_issues_open"])
        self.assertFalse(o["execution_authorized"])
        self.assertFalse(o["release"])

    def test_determinism(self):
        a=[issue("1",affected=["B","A"]),issue("2",key="other",p="FOCUSED"),issue("3")]
        self.assertEqual(group_issues(SCOPE,a),group_issues(SCOPE,list(reversed(a))))

    def test_opaque_scope_ids(self):
        self.assertEqual(group_issues({'project':'123','claim':'_C'},[issue('1')])['issue_count'],1)

    def test_empty(self):
        self.assertEqual(group_issues(SCOPE,[])["groups"],[])

    def test_reject_duplicate_and_malformed(self):
        for a in ([issue("1"),issue("1")],[issue("1",p="DONE")],
                  [issue("1",kind="made_up")],[issue("1",affected=["A","A"])],
                  [dict(issue("1"),key="bad key")],[dict(issue("1"),original="")]):
            with self.subTest(a=a):
                with self.assertRaises(ValueError):group_issues(SCOPE,a)

    def test_large_lossless_partition(self):
        rows=[issue("edge"+str(i),key="fact"+str(i%7),p="REVIEW") for i in range(102)]
        o=group_issues(SCOPE,rows)
        self.assertEqual(o["issue_count"],102)
        self.assertEqual(o["group_count"],7)
        self.assertEqual({m["id"] for g in o["groups"] for m in g["members"]},{r["id"] for r in rows})


if __name__=="__main__":unittest.main(verbosity=2)

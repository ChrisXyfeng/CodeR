import itertools
import unittest
from planning_rules import evaluate


def term(fact,equals="yes"):
    return dict(fact=fact,equals=equals)


def rule(id,target,all=(),any=()):
    return dict(id=id,target=target,all=list(all),any=list(any))


class PlanningRules(unittest.TestCase):
    def status(self,facts,rules):
        return evaluate(facts,rules)["targets"][0]["status"]

    def test_complete_truth_tables(self):
        for a,b in itertools.product(("yes","no","unknown"),repeat=2):
            f=dict(a=a,b=b)
            conjunction="NOT_TRIGGERED" if "no" in (a,b) else "REVIEW" if "unknown" in (a,b) else "CANDIDATE"
            disjunction="CANDIDATE" if "yes" in (a,b) else "REVIEW" if "unknown" in (a,b) else "NOT_TRIGGERED"
            self.assertEqual(self.status(f,[rule("r","t",all=[term("a"),term("b")])]),conjunction)
            self.assertEqual(self.status(f,[rule("r","t",any=[term("a"),term("b")])]),disjunction)

    def test_unknown_not_no(self):
        r=[rule("r","t",all=[term("a","no")])]
        self.assertEqual(self.status({},r),"REVIEW")
        self.assertEqual(self.status({"a":"no"},r),"CANDIDATE")

    def test_dimension_independence(self):
        r=[rule("r1","description",all=[term("descriptive")]),rule("r2","collection",all=[term("prospective")])]
        for temporal in ("yes","no","unknown"):
            f={"descriptive":"yes","prospective":temporal}
            out={x["target"]:x["status"] for x in evaluate(f,r)["targets"]}
            self.assertEqual(out["description"],"CANDIDATE")
            self.assertEqual(out["collection"],{"yes":"CANDIDATE","no":"NOT_TRIGGERED","unknown":"REVIEW"}[temporal])

    def test_multiple_rules_and_trace(self):
        r=[rule("r1","t",all=[term("a")]),rule("r2","t",any=[term("b"),term("c")])]
        o=evaluate({"a":"yes","b":"no"},r)
        self.assertEqual(o["targets"][0]["status"],"CANDIDATE")
        self.assertEqual(o["targets"][0]["unresolved_facts"],["c"])
        self.assertEqual(o["targets"][0]["matched_rules"],["r1"])

    def test_short_circuit_is_not_unknown(self):
        r=[rule("r","t",all=[term("a")],any=[term("b"),term("c")])]
        o=evaluate({"a":"no"},r)
        self.assertEqual(o["targets"][0]["status"],"NOT_TRIGGERED")
        self.assertEqual(o["targets"][0]["unresolved_facts"],[])

    def test_deterministic_target_order(self):
        r=[rule("r1","z"),rule("r2","a")]
        self.assertEqual([x["target"] for x in evaluate({},r)["targets"]],["a","z"])

    def test_explicit_unconditional(self):
        self.assertEqual(self.status({},[rule("r","t")]),"CANDIDATE")

    def test_malformed_and_duplicate(self):
        cases=[({"a":True},[rule("r","t")]),({},[rule("r","t"),rule("r","u")]),
               ({},[rule("r","t",all=[term("a"),term("a","no")])]),
               ({},[rule("r","t",any=[term("a"),term("a")])]),
               ({},[rule("r","t",all=[term("a","unknown")])]),({},[{"id":"r"}])]
        for f,r in cases:
            with self.subTest(f=f,r=r):
                with self.assertRaises(ValueError):evaluate(f,r)

    def test_no_authority(self):
        o=evaluate({},[rule("r","t")])
        self.assertIs(o["execution_authorized"],False)
        self.assertIs(o["release"],False)


if __name__=="__main__":
    unittest.main(verbosity=2)

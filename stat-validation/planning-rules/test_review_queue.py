"""Public synthetic archetypes; illustrative rules, not a clinical workflow registry."""
import itertools
import unittest
from planning_rules import evaluate
from review_queue import review_queue


def rule(i,t,a=(),b=()):
    def terms(xs):return [dict(fact=x,equals="yes") for x in xs]
    return dict(id=i,target=t,all=terms(a),any=terms(b))


RULES=[
    rule("r1","feasibility",["feasibility_requested"]),
    rule("r2","descriptive",["descriptive"]),
    rule("r3","collection",["prospective_collection"]),
    rule("r4","external",["external_comparator","comparative"]),
    rule("r5","causal",["causal_intent","emulation"]),
    rule("r6","borrow",["historical_borrowing"]),
    rule("r7","borrow_sample",["historical_borrowing","borrowing_reduction"]),
    rule("r8","device",["device_goal"]),
    rule("r9","special_population",[],["pediatric","rare"]),
    rule("r10","access_review",[],["restricted","distributed"]),
    rule("r11","federated",["federation_requested","distributed"]),
    rule("r12","fitness",["fitness_requested"]),
    rule("r13","document",["document_requested"])
]
# Expected outcomes deliberately specified independently of the implementation.
CASES=[
 ("feasibility",{"feasibility_requested":"yes"},["feasibility"],["causal","external"]),
 ("retrospective description",{"descriptive":"yes","prospective_collection":"no"},["descriptive"],["collection","causal"]),
 ("prospective description",{"descriptive":"yes","prospective_collection":"yes"},["descriptive","collection"],["causal"]),
 ("emulation",{"causal_intent":"yes","emulation":"yes","external_comparator":"no"},["causal"],["external"]),
 ("prospective external comparator",{"external_comparator":"yes","comparative":"yes","prospective_collection":"yes"},["external","collection"],["causal","borrow"]),
 ("external comparator unknown",{"external_comparator":"yes"},[],["external"]),
 ("historical borrowing",{"historical_borrowing":"yes","borrowing_reduction":"yes"},["borrow","borrow_sample"],["external"]),
 ("ordinary sample size",{"historical_borrowing":"no","borrowing_reduction":"no"},[],["borrow","borrow_sample"]),
 ("device",{"device_goal":"yes"},["device"],["external"]),
 ("pediatric",{"pediatric":"yes"},["special_population"],["borrow"]),
 ("rare disease",{"rare":"yes"},["special_population"],["causal"]),
 ("distributed without federation",{"distributed":"yes","federation_requested":"no"},["access_review"],["federated"]),
 ("federation request unresolved",{"federation_requested":"yes"},[],["federated"]),
 ("fitness",{"fitness_requested":"yes"},["fitness"],["document"]),
 ("document only",{"document_requested":"yes"},["document"],["fitness"]),
 ("empty metadata",{},[],["feasibility","causal","fitness"])
]


class QueueTests(unittest.TestCase):
    def test_archetype_matrix(self):
        for name,facts,expected,not_selected in CASES:
            with self.subTest(name=name):
                q=review_queue(facts,RULES)
                rows={x["target"]:x for x in q["rows"]}
                self.assertEqual(sorted(expected),sorted(k for k,x in rows.items() if x["priority"]=="CANDIDATE_REVIEW"))
                for k in not_selected:self.assertNotEqual(rows[k]["priority"],"CANDIDATE_REVIEW")
                self.assertTrue(q["unknowns_remain_open"])
                self.assertFalse(q["scientific_exclusion"])
                self.assertFalse(q["execution_authorized"])

    def test_no_match_change(self):
        for a,b in itertools.product(("yes","no","unknown"),repeat=2):
            f=dict(external_comparator=a,comparative=b)
            original={x["target"]:x for x in evaluate(f,RULES)["targets"]}
            queue=review_queue(f,RULES,["external"])
            for row in queue["rows"]:
                t=original[row["target"]]
                self.assertEqual(row["match_status"],t["status"])
                self.assertEqual(row["unresolved_facts"],t["unresolved_facts"])
                self.assertEqual(row["unresolved_rules"],t["unresolved_rules"])

    def test_priority(self):
        a={x["target"]:x for x in review_queue({"external_comparator":"yes"},RULES,["fitness"])["rows"]}
        self.assertEqual(a["external"]["priority"],"FOCUSED_UNKNOWN")
        self.assertEqual(a["fitness"]["priority"],"FOCUSED_UNKNOWN")
        self.assertEqual(a["device"]["priority"],"DEFERRED_UNKNOWN")

    def test_explicit_focus_is_not_match(self):
        a=review_queue({"device_goal":"no"},RULES,["device"])
        d=next(x for x in a["rows"] if x["target"]=="device")
        self.assertEqual(d["priority"],"FOCUSED_NOT_TRIGGERED")
        self.assertEqual(d["match_status"],"NOT_TRIGGERED")

    def test_unresolved_alternative_preserved(self):
        r=[rule("r1","t",["a"]),rule("r2","t",["b"])]
        x=review_queue({"a":"yes"},r)["rows"][0]
        self.assertEqual(x["priority"],"CANDIDATE_REVIEW")
        self.assertEqual(x["unresolved_facts"],["b"])

    def test_invalid_focus(self):
        for f in (["unknown"],["external","external"],"external",[True]):
            with self.assertRaises(ValueError):review_queue({},RULES,f)

    def test_deterministic_order(self):
        a=review_queue({},RULES)
        b=review_queue({},list(reversed(RULES)))
        self.assertEqual(a,b)


if __name__=="__main__":unittest.main(verbosity=2)

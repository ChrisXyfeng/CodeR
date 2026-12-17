"""Standalone generic role aggregation tests; not a private clinical registry."""
import itertools
import unittest
from evidence_roles import derive_roles

ROLES=["comparison_arm","reference_result","information_input","target_population"]


def src(id,**roles):return dict(source=id,roles=roles)


class Roles(unittest.TestCase):
    def get(self,uses,complete="yes"):
        return derive_roles(ROLES,uses,complete)

    def test_role_independence_exhaustive(self):
        for v in itertools.product(("yes","no","unknown"),repeat=len(ROLES)):
            a=dict(zip(ROLES,v))
            self.assertEqual(self.get([src("A",**a)])["facts"],a)

    def test_reference_is_not_comparator(self):
        a=self.get([src("A",reference_result="yes",comparison_arm="no",information_input="no",target_population="no")])["facts"]
        self.assertEqual(a,dict(reference_result="yes",comparison_arm="no",information_input="no",target_population="no"))

    def test_same_source_multiple_explicit_roles(self):
        a=self.get([src("A",reference_result="yes",comparison_arm="yes")])["facts"]
        self.assertEqual(a["reference_result"],"yes")
        self.assertEqual(a["comparison_arm"],"yes")
        self.assertEqual(a["information_input"],"unknown")

    def test_missing_role_not_no(self):
        self.assertEqual(self.get([src("A",reference_result="yes")])["facts"]["comparison_arm"],"unknown")

    def test_inventory_incomplete(self):
        for flag in ("no","unknown"):
            a=self.get([src("A",comparison_arm="no",information_input="yes")],flag)["facts"]
            self.assertEqual(a["comparison_arm"],"unknown")
            self.assertEqual(a["information_input"],"yes")

    def test_cross_source_truth_table(self):
        for a,b,complete in itertools.product(("yes","no","unknown"),repeat=3):
            expected="yes" if "yes" in (a,b) else "no" if (a,b,complete)==("no","no","yes") else "unknown"
            self.assertEqual(self.get([src("A",comparison_arm=a),src("B",comparison_arm=b)],complete)["facts"]["comparison_arm"],expected)

    def test_empty_inventory(self):
        self.assertEqual(set(self.get([])["facts"].values()),{"no"})
        self.assertEqual(set(self.get([],"unknown")["facts"].values()),{"unknown"})

    def test_different_scopes_separate_calls(self):
        self.assertEqual(self.get([src("A",comparison_arm="yes")])["facts"]["comparison_arm"],"yes")
        self.assertEqual(self.get([src("A",comparison_arm="no",reference_result="yes")])["facts"]["comparison_arm"],"no")

    def test_bad_input(self):
        for uses,complete in [([src("A"),src("A")],"yes"),([src("A",invented="yes")],"yes"),
                              ([src("A",comparison_arm=True)],"yes"),([],"maybe"),([{"source":"A"}],"yes")]:
            with self.assertRaises(ValueError):self.get(uses,complete)

    def test_trace_and_deny(self):
        a=self.get([src("B",comparison_arm="no"),src("A",comparison_arm="yes")])
        t=next(x for x in a["trace"] if x["role"]=="comparison_arm")
        self.assertEqual(t["source_assertions"],{"A":"yes","B":"no"})
        self.assertFalse(a["execution_authorized"])
        self.assertFalse(a["release"])
        self.assertFalse(a["scientific_review"])


if __name__=="__main__":unittest.main(verbosity=2)

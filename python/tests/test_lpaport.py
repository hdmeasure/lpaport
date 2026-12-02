"""Run: python -m unittest discover -s tests   (from the python/ folder)"""
import copy
import json
import math
import os
import sys
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(__file__), "..", "src"))
import lpaport  # noqa: E402

FIXTURES = os.environ.get(
    "LPAPORT_FIXTURES",
    os.path.join(os.path.dirname(__file__), "..", "..", "conformance"))
BUILT_IN = os.path.join(os.path.dirname(__file__), "..", "..", "conformance")


def fixture_dirs():
    for name in sorted(os.listdir(FIXTURES)):
        d = os.path.join(FIXTURES, name)
        if os.path.exists(os.path.join(d, "model.json")):
            yield name, d


class Conformance(unittest.TestCase):
    def test_all_fixtures(self):
        n = 0
        for name, d in fixture_dirs():
            with self.subTest(fixture=name):
                m = lpaport.load(os.path.join(d, "model.json"))
                r = lpaport.conform(m, os.path.join(d, "cases.json"))
                print(f"PASS? {r['passed'] == r['total']}  {name:14s} "
                      f"{r['passed']}/{r['total']}  max diff {r['max_diff']:.2e}")
                self.assertEqual(r["passed"], r["total"], r["failures"][:3])
                n += 1
        self.assertGreater(n, 0)


class Behaviour(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        with open(os.path.join(BUILT_IN, "eei_d6", "model.json"), encoding="utf-8") as fh:
            cls.raw = json.load(fh)
        cls.m = lpaport.load(cls.raw)
        cls.x = {"dim1": 1, "dim2": 2, "dim3": 1.5, "dim4": 0.5, "dim5": 2.2, "dim6": 1}

    def test_input_forms_agree(self):
        a = self.m.score(self.x)
        b = self.m.score([self.x[k] for k in self.m.dims])
        c = self.m.score(dict(reversed(list(self.x.items()))))
        self.assertEqual(a["posterior"], b["posterior"])
        self.assertEqual(a["posterior"], c["posterior"])
        self.assertEqual(self.m.score({**self.x, "dim3": "1.5"})["confidence"], a["confidence"])

    def test_incomplete(self):
        for bad in (None, "", "abc", float("nan")):
            self.assertEqual(self.m.score({**self.x, "dim3": bad})["status"], "incomplete")
        with self.assertRaises(lpaport.LpaPortError):
            self.m.score({"dim1": 1})

    def test_far_point_is_finite_and_flagged(self):
        r = self.m.score([1e3] * self.m.d)
        self.assertTrue(math.isfinite(r["confidence"]))
        self.assertTrue(r["out_of_range"] and r["atypical"])

    def test_edited_file_fails_selfcheck(self):
        bad = copy.deepcopy(self.raw)
        bad["model"]["classes"][0]["log_det"] += 0.5
        with self.assertRaisesRegex(lpaport.LpaPortError, "self-check"):
            lpaport.load(bad)

    def test_unknown_schema(self):
        v2 = copy.deepcopy(self.raw)
        v2["lpaport"] = "2.0"
        with self.assertRaisesRegex(lpaport.LpaPortError, "not supported"):
            lpaport.load(v2)

    def test_blank_and_non_numbers_are_not_zero(self):
        for bad in ("  ", True, [], "Infinity", "0x1", "1_0"):
            self.assertEqual(self.m.score({**self.x, "dim3": bad})["status"], "incomplete", bad)


class Preprocessing(unittest.TestCase):
    def load(self, name):
        return lpaport.load(os.path.join(BUILT_IN, name, "model.json"))

    def test_two_tier(self):
        m = self.load("two_tier_raw")
        ans = {n: 1 for n in m.raw_inputs}
        full = m.score(ans)
        self.assertEqual(full["status"], "ok")
        self.assertEqual(full["scores"]["PROBLEM"], 4)
        self.assertEqual(m.score_dims(full["scores"])["posterior"], full["posterior"])
        self.assertEqual(m.score([1] * len(ans))["posterior"], full["posterior"])
        self.assertLess(m.score({**ans, "I1_answer": None})["scores"]["PROBLEM"], 4)
        self.assertEqual(m.score({**ans, "I1_answer": 2})["status"], "invalid")
        self.assertEqual(m.score({**ans, "I1_answer": "A"})["note"], "invalid: I1_answer")
        with self.assertRaisesRegex(lpaport.LpaPortError, "none of the raw"):
            m.score({"wrong": 1})

    def test_missing_without_substitute(self):
        m = self.load("recode_standardize")
        self.assertEqual(m.score({"a": 2, "b": 3, "c": 1, "age": " "})["note"], "missing: age")
        self.assertEqual(m.score({"a": 9, "b": 3, "c": 1, "age": 20})["status"], "invalid")


if __name__ == "__main__":
    unittest.main()

"""Scorer for portable latent profile models exported from R with lpaport.

Pure Python, no dependencies.

    import lpaport
    model = lpaport.load("model.json")
    r = model.score({"dim1": 2.3, "dim2": 1.8, "dim3": 3.1})
    r["profile"], r["label"], r["confidence"], r["borderline"], r["posterior"]

If the model carries a preprocessing recipe, score() takes the raw responses
(e.g. item tiers) and r["scores"] holds the dimension scores; score_dims()
accepts dimension scores directly.
"""

from __future__ import annotations

import json
import math
import os
import re
from typing import Any, Iterable, Mapping, Sequence

__all__ = ["load", "conform", "Model", "LpaPortError", "__version__"]
__version__ = "0.1.0"

SCHEMA_MAJOR = "1"
SELFCHECK_TOLERANCE = 1e-8
_LOG_2PI = math.log(2.0 * math.pi)
_NUMBER = re.compile(r"[+-]?([0-9]+(\.[0-9]*)?|\.[0-9]+)([eE][+-]?[0-9]+)?")


class LpaPortError(ValueError):
    """Raised for invalid model files, failed self-checks, or invalid input."""


def _fail(msg: str) -> None:
    raise LpaPortError("lpaport: " + msg)


def _numbers(a: Any, n: int, what: str) -> list[float]:
    if not isinstance(a, list) or len(a) != n:
        _fail(f"{what} must be a list of {n} numbers")
    out = []
    for v in a:
        if isinstance(v, bool) or not isinstance(v, (int, float)) or not math.isfinite(v):
            _fail(f"{what} contains a non-finite or non-numeric value")
        out.append(float(v))
    return out


def _read_json(source: Any) -> dict:
    if isinstance(source, Mapping):
        return dict(source)
    if isinstance(source, (str, os.PathLike)):
        text = str(source)
        if text.lstrip().startswith("{"):
            return json.loads(text)
        with open(source, encoding="utf-8") as fh:
            return json.load(fh)
    _fail("model must be a file path, a JSON string, or a dict")
    return {}


def _parse_value(v: Any):
    """Same rules as the R and JavaScript scorers: ('value'|'missing'|'invalid', v)."""
    if v is None:
        return "missing", None
    if isinstance(v, bool):
        return "invalid", None
    if isinstance(v, str):
        t = v.strip(" \t\r\n")
        if not t:
            return "missing", None
        if not _NUMBER.fullmatch(t):
            return "invalid", None
    try:
        f = float(v.strip(" \t\r\n") if isinstance(v, str) else v)
    except (TypeError, ValueError, OverflowError):
        return "invalid", None
    if math.isnan(f):
        return "missing", None
    if math.isinf(f):
        return "invalid", None
    return "value", f


class _Recipe:
    def __init__(self, p: Mapping, dims: Sequence[str]):
        inputs, steps = p.get("inputs"), p.get("steps")
        if not isinstance(inputs, list) or not inputs or not isinstance(steps, list):
            _fail("invalid preprocessing recipe")
        defined: set = set()
        for i in inputs:
            if not isinstance(i.get("name"), str) or i["name"] in defined:
                _fail("invalid or duplicated recipe input")
            defined.add(i["name"])
        self.inputs = inputs
        self.steps = []
        for st in steps:
            op, out = st.get("op"), st.get("output")
            if op in ("combine", "weighted_mean"):
                src = st.get("inputs")
            elif op in ("recode", "standardize"):
                src = [st.get("input")]
            else:
                _fail(f"unknown preprocessing step '{op}'")
            if not isinstance(src, list) or not src:
                _fail(f"step '{out}' has no inputs")
            for n in src:
                if n not in defined:
                    _fail(f"step '{out}' reads undefined variable '{n}'")
            if not isinstance(out, str) or out in defined:
                _fail("invalid or redefined step output")
            step = {"op": op, "output": out, "src": src}
            if op == "combine":
                step["table"] = [_numbers(r, len(src) + 1, "lookup table row") for r in st["table"]]
            elif op == "recode":
                to = _numbers(st.get("to"), len(st.get("from") or []), "recode 'to'")
                step["table"] = [[float(f), t] for f, t in zip(st["from"], to)]
            elif op == "weighted_mean":
                step["weights"] = _numbers(st.get("weights"), len(src), "weights")
                step["total"] = sum(step["weights"])
                if step["total"] == 0:
                    _fail("weights sum to zero")
            else:
                if not st.get("scale", 0) > 0:
                    _fail("invalid standardize step")
                step["center"], step["scale"] = float(st["center"]), float(st["scale"])
            defined.add(out)
            self.steps.append(step)
        for n in dims:
            if n not in defined:
                _fail(f"recipe does not produce dimension '{n}'")
        self.dims = list(dims)
        self.selfcheck = p.get("selfcheck") or []

    def apply(self, raw: Any):
        """Return (status, note, dimension scores or None)."""
        names = [i["name"] for i in self.inputs]
        if not isinstance(raw, Mapping):
            if isinstance(raw, (str, bytes)) or not isinstance(raw, Iterable):
                _fail("raw input must be a mapping keyed by variable name, or a sequence")
            raw = list(raw)
            if len(raw) != len(names):
                _fail(f"expected {len(names)} raw values, got {len(raw)}")
            raw = dict(zip(names, raw))
        if not any(n in raw for n in names):
            _fail("input contains none of the raw variables of this model")
        env: dict = {}
        bad: list = []
        gap: list = []
        for inp in self.inputs:
            name = inp["name"]
            state, v = _parse_value(raw.get(name))
            if state == "value":
                if (("values" in inp and v not in inp["values"])
                        or ("min" in inp and v < inp["min"])
                        or ("max" in inp and v > inp["max"])):
                    bad.append(name)
                    v = None
            elif state == "invalid":
                bad.append(name)
            elif "missing" in inp:
                v = float(inp["missing"])
            else:
                gap.append(name)
            env[name] = v
        for st in self.steps:
            x = [env[n] for n in st["src"]]
            y = None
            if all(v is not None for v in x):
                if st["op"] == "weighted_mean":
                    y = sum(w * v for w, v in zip(st["weights"], x)) / st["total"]
                elif st["op"] == "standardize":
                    y = (x[0] - st["center"]) / st["scale"]
                else:
                    row = next((r for r in st["table"] if r[:-1] == x), None)
                    if row is None:
                        bad.append("no rule for " + st["output"])
                    else:
                        y = row[-1]
            env[st["output"]] = y
        if bad:
            return "invalid", "invalid: " + ", ".join(bad), None
        if gap:
            return "incomplete", "missing: " + ", ".join(gap), None
        return "ok", None, [env[n] for n in self.dims]


class _Class:
    __slots__ = ("mean", "inv", "log_const")

    def __init__(self, mean, inv, log_const):
        self.mean = mean
        self.inv = inv
        self.log_const = log_const


class Model:
    """A loaded model. Create with :func:`load`."""

    def __init__(self, raw: dict):
        if not isinstance(raw.get("lpaport"), str):
            _fail("missing 'lpaport' version field")
        if raw["lpaport"].split(".")[0] != SCHEMA_MAJOR:
            _fail(f"schema version {raw['lpaport']} is not supported")
        dims = raw.get("dims")
        if not isinstance(dims, list) or not dims:
            _fail("no dimensions")
        self.dims: list[str] = [str(x) for x in dims]
        d = self.d = len(self.dims)
        m = raw.get("model") or {}
        if m.get("type") != "gaussian_mixture":
            _fail("model type must be 'gaussian_mixture'")
        form = m.get("covariance_form")
        if form not in ("diagonal", "full"):
            _fail(f"unknown covariance_form '{form}'")
        self.form = form
        classes = m.get("classes")
        if not isinstance(classes, list) or not classes:
            _fail("no classes")
        self._classes: list[_Class] = []
        for j, k in enumerate(classes):
            if k.get("profile") != j + 1:
                _fail("classes must be listed in profile order")
            mean = _numbers(k.get("mean"), d, f"class {j + 1} mean")
            if form == "diagonal":
                inv: Any = _numbers(k.get("inv_sd"), d, f"class {j + 1} inv_sd")
            else:
                rows = k.get("inv_chol")
                if not isinstance(rows, list) or len(rows) != d:
                    _fail(f"class {j + 1} has an invalid inv_chol")
                inv = [_numbers(r, d, f"class {j + 1} inv_chol row") for r in rows]
            prop = k.get("proportion")
            if not isinstance(prop, (int, float)) or not prop > 0:
                _fail(f"class {j + 1} has a non-positive proportion")
            log_const = math.log(prop) - 0.5 * (d * _LOG_2PI + float(k["log_det"]))
            self._classes.append(_Class(mean, inv, log_const))
        self.G = len(self._classes)
        noise = m.get("noise")
        self._noise_const = (
            None if noise is None else math.log(noise["proportion"]) + noise["log_density"]
        )
        profiles = raw.get("profiles") or []
        self.labels = [str(p.get("label")) for p in profiles]
        self.descriptions = [p.get("description") for p in profiles]
        self.threshold = float((raw.get("decision") or {}).get("borderline_threshold", float("nan")))
        if not 0.0 < self.threshold < 1.0:
            _fail("invalid borderline_threshold")
        self.region = raw.get("region")
        self.meta = raw.get("meta") or {}
        self._selfcheck = raw.get("selfcheck") or []
        pre = raw.get("preprocess")
        self._recipe = None if pre is None else _Recipe(pre, self.dims)
        self.raw_inputs = None if self._recipe is None else [i["name"] for i in self._recipe.inputs]

    # -- arithmetic ---------------------------------------------------------

    def _core(self, x: Sequence[float]):
        d = self.d
        logdens, quad = [], []
        for c in self._classes:
            q = 0.0
            if self.form == "diagonal":
                for i in range(d):
                    s = (x[i] - c.mean[i]) * c.inv[i]
                    q += s * s
            else:
                for r in range(d):
                    row = c.inv[r]
                    s = 0.0
                    for i in range(r + 1):  # lower triangular
                        s += row[i] * (x[i] - c.mean[i])
                    q += s * s
            quad.append(q)
            logdens.append(c.log_const - 0.5 * q)
        all_ld = logdens + ([self._noise_const] if self._noise_const is not None else [])
        mx = max(all_ld)
        w = [math.exp(v - mx) for v in all_ld]
        tot = sum(w)
        p = [v / tot for v in w]
        noise = p[self.G] if self._noise_const is not None else None
        return p[: self.G], noise, quad

    def _vector(self, data: Any):
        if isinstance(data, Mapping):
            missing = [k for k in self.dims if k not in data]
            if missing:
                _fail(f"input lacks dimension(s): {', '.join(missing)}")
            raw = [data[k] for k in self.dims]
        elif isinstance(data, (int, float)) and not isinstance(data, bool) and self.d == 1:
            raw = [data]
        elif isinstance(data, Iterable) and not isinstance(data, (str, bytes)):
            raw = list(data)
            if len(raw) != self.d:
                _fail(f"expected {self.d} values, got {len(raw)}")
        else:
            _fail("input must be a sequence or a mapping keyed by dimension name")
        x = []
        for v in raw:
            state, f = _parse_value(v)
            if state != "value":
                return None
            x.append(f)
        return x

    # -- public -------------------------------------------------------------

    @staticmethod
    def _unscored(status: str, note=None) -> dict:
        return {"status": status, "profile": None, "label": None, "description": None,
                "confidence": None, "borderline": None, "second_profile": None,
                "out_of_range": None, "atypical": None, "posterior": None, "noise": None,
                "scores": None, "note": note}

    def score(self, data: Any) -> dict:
        """Classify one respondent from raw responses (models with a recipe)
        or from dimension scores. Returns a dict (see module docstring)."""
        if self._recipe is None:
            return self.score_dims(data)
        status, note, x = self._recipe.apply(data)
        if status != "ok":
            return self._unscored(status, note)
        return self._classify(x)

    def score_dims(self, data: Any) -> dict:
        """Classify one respondent from dimension scores."""
        x = self._vector(data)
        if x is None:
            return self._unscored("incomplete")
        return self._classify(x)

    def _classify(self, x: Sequence[float]) -> dict:
        post, noise, quad = self._core(x)
        best = 0
        for k in range(1, self.G):
            if post[k] > post[best]:
                best = k
        profile, confidence = best + 1, post[best]
        if noise is not None and noise > post[best]:
            profile, confidence = 0, noise
        borderline = confidence < self.threshold
        second = None
        if borderline and self.G > 1:
            if profile == 0:
                second = best + 1
            else:
                r2 = None
                for k in range(self.G):
                    if k != best and (r2 is None or post[k] > post[r2]):
                        r2 = k
                second = r2 + 1
        out_of_range = atypical = None
        if self.region is not None:
            lo, hi = self.region["min"], self.region["max"]
            out_of_range = any(x[i] < lo[i] or x[i] > hi[i] for i in range(self.d))
            atypical = quad[best] > self.region["mahalanobis2_max"]
        return {
            "status": "ok",
            "profile": profile,
            "label": "noise" if profile == 0 else self.labels[profile - 1],
            "description": None if profile == 0 else self.descriptions[profile - 1],
            "confidence": confidence,
            "borderline": borderline,
            "second_profile": second,
            "out_of_range": out_of_range,
            "atypical": atypical,
            "posterior": post,
            "noise": noise,
            "scores": dict(zip(self.dims, x)),
            "note": None,
        }

    def score_many(self, rows: Iterable[Any]) -> list[dict]:
        return [self.score(r) for r in rows]

    def selfcheck(self) -> dict:
        """Recompute the embedded self-check cases."""
        if not self._selfcheck:
            return {"pass": False, "max_diff": math.inf}
        max_diff = 0.0
        for s in self._selfcheck:
            post, noise, _ = self._core([float(v) for v in s["input"]])
            for k in range(self.G):
                max_diff = max(max_diff, abs(post[k] - s["posterior"][k]))
            if noise is not None:
                max_diff = max(max_diff, abs(noise - s["noise"]))
        if self._recipe is not None:
            for s in self._recipe.selfcheck:
                status, _, x = self._recipe.apply(s["raw"])
                if status != s["status"]:
                    max_diff = math.inf
                elif status == "ok":
                    for a, b in zip(x, s["dims"]):
                        max_diff = max(max_diff, abs(a - b))
        return {"pass": math.isfinite(max_diff) and max_diff <= SELFCHECK_TOLERANCE,
                "max_diff": max_diff}


def load(source: Any, verify: bool = True) -> Model:
    """Load a model from a file path, a JSON string, or a dict."""
    model = Model(_read_json(source))
    if verify:
        chk = model.selfcheck()
        if not chk["pass"]:
            _fail(f"model self-check failed (max difference {chk['max_diff']}); "
                  "the file is corrupted or was edited by hand")
    return model


def conform(model: Model, cases: Any) -> dict:
    """Run conformance test cases (from R's lpa_test_cases()) against this scorer."""
    cases = _read_json(cases)
    tol = float(cases["tolerance"])
    failures: list = []
    seen = {"n": 0, "max": 0.0}

    def compare(r, e):
        diff = max(abs(a - b) for a, b in zip(r["posterior"], e["posterior"]))
        if e.get("noise") is not None:
            diff = max(diff, abs(r["noise"] - e["noise"]))
        same = (r["profile"] == e["profile"] and r["borderline"] == e["borderline"]
                and r["second_profile"] == e.get("second_profile")
                and ("out_of_range" not in e or r["out_of_range"] == e["out_of_range"])
                and ("atypical" not in e or r["atypical"] == e["atypical"]))
        return diff, same

    def record(case_id, diff, same):
        seen["n"] += 1
        seen["max"] = max(seen["max"], diff)
        if not (diff <= tol and same):
            failures.append({"id": case_id, "max_diff": diff, "decisions_match": same})

    for cs in cases["cases"]:
        record(cs["id"], *compare(model.score_dims(cs["input"]), cs["expected"]))
    for cs in cases.get("raw_cases") or []:
        r, e = model.score(cs["raw"]), cs["expected"]
        if r["status"] != e["status"]:
            record(cs["id"], math.inf, False)
        elif e["status"] != "ok":
            record(cs["id"], 0.0, r["profile"] is None)
        else:
            diff, same = compare(r, e)
            for name, v in zip(model.dims, e["dims"]):
                diff = max(diff, abs(r["scores"][name] - v))
            record(cs["id"], diff, same)
    n = seen["n"]
    return {"total": n, "passed": n - len(failures), "max_diff": seen["max"],
            "tolerance": tol, "failures": failures}

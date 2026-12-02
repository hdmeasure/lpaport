"""Command line: python -m lpaport conform MODEL.json CASES.json
                 python -m lpaport score MODEL.json INPUT.json   (object or list of objects)"""
import json
import sys

from . import LpaPortError, conform, load


def main(argv=None) -> int:
    argv = sys.argv[1:] if argv is None else argv
    if len(argv) != 3 or argv[0] not in ("conform", "score"):
        print(__doc__, file=sys.stderr)
        return 2
    try:
        model = load(argv[1])
        if argv[0] == "conform":
            r = conform(model, argv[2])
            print(f"{r['passed']}/{r['total']} cases passed "
                  f"(tolerance {r['tolerance']:g}, largest difference {r['max_diff']:.3g})")
            for f in r["failures"][:10]:
                print("  FAIL", f)
            return 0 if r["passed"] == r["total"] else 1
        with open(argv[2], encoding="utf-8") as fh:
            data = json.load(fh)
        out = model.score_many(data) if isinstance(data, list) else model.score(data)
        print(json.dumps(out, indent=2))
        return 0
    except LpaPortError as e:
        print(e, file=sys.stderr)
        return 1


if __name__ == "__main__":
    sys.exit(main())

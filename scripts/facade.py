"""Print the :import-from and :reexport clauses of a facade package.

usage: python3 scripts/facade.py PACKAGE:FILE ...

Each FILE's define-package form is read for its :export list; the facade
imports every exported symbol and re-exports every package.  The facade
tests (tests/*/package.lisp) check the result stays in step.
"""
import re
import sys


def exports(path):
    text = open(path).read()
    start = text.index("(:export")
    depth = 0
    for i in range(start, len(text)):
        if text[i] == "(":
            depth += 1
        elif text[i] == ")":
            depth -= 1
            if depth == 0:
                break
    clause = re.sub(r";[^\n]*", "", text[start:i])
    return sorted(set(re.findall(r"#:([^\s()]+)", clause)))


def main(args):
    pairs = [arg.split(":", 1) for arg in args]
    out = []
    for package, path in pairs:
        symbols = exports(path)
        out.append("  (:import-from #:%s\n%s)" % (
            package, "\n".join("                #:%s" % s for s in symbols)))
    out.append("  (:reexport\n%s)" % "\n".join("   #:%s" % p for p, _ in pairs))
    print("\n".join(out) + ")")


if __name__ == "__main__":
    main(sys.argv[1:])

#!/usr/bin/env python3
"""Seed-42/H=2 smoke for the standalone A0 jar (pip install edn_format)."""

import argparse
from collections.abc import Mapping, Sequence, Set
from fractions import Fraction
from pathlib import Path
import re
import subprocess
import sys

from edn_format import Keyword, loads_all


RATIO = re.compile(r"-?[0-9]+/[1-9][0-9]*")
# Measured via `clojure -Srepro -M:v2` with the bundled seed-42/H=2 request.
CLOJURE_DELTA = Fraction(4317457557984867, 10907155347537920)


def exact_ratios(value):
    if isinstance(value, str):
        return Fraction(value) if RATIO.fullmatch(value) else value
    if isinstance(value, Mapping):
        return {exact_ratios(k): exact_ratios(v) for k, v in value.items()}
    if isinstance(value, Sequence):
        return tuple(exact_ratios(child) for child in value)
    if isinstance(value, Set):
        return frozenset(exact_ratios(child) for child in value)
    return value


def read_response(text):
    forms = loads_all(text)
    if len(forms) != 1 or not isinstance(forms[0], Mapping):
        raise ValueError("expected one EDN map on stdout")
    return exact_ratios(forms[0])


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("jar", nargs="?", type=Path, default=Path("target/ants-v2.jar"))
    parser.add_argument("--clojure-edn", type=Path, help="also compare a captured CLI response")
    parser.add_argument("--timeout", type=float, default=60.0)
    args = parser.parse_args()
    proc = subprocess.run(
        ["java", "-Djava.awt.headless=true", "-jar", str(args.jar)],
        input="{:seed 42 :horizon 2}\n",
        capture_output=True,
        encoding="utf-8",
        timeout=args.timeout,
        shell=False,
        check=False,
    )
    if proc.stderr:
        print(proc.stderr, file=sys.stderr, end="")
    proc.check_returncode()
    result = read_response(proc.stdout)
    assert result[Keyword("schema/id")] == Keyword("ants.v2/a0-wire-v1")
    assert result[Keyword("status")] == Keyword("ok"), result.get(Keyword("reason"))
    verdict = result[Keyword("verdict")]
    assert verdict[Keyword("run")] == Keyword("valid")
    assert verdict[Keyword("counts")][Keyword("QCountsValid")] == Keyword("valid")
    assert result[Keyword("delivered?")] is True
    delta = result[Keyword("record")][Keyword("delta")]
    assert isinstance(delta, Fraction) and delta == CLOJURE_DELTA
    if args.clojure_edn:
        cli = read_response(args.clojure_edn.read_text(encoding="utf-8"))
        assert delta == cli[Keyword("record")][Keyword("delta")]
    print(f"seed=42 H=2 delivered=true run=valid QCountsValid=valid delta={delta} (exact Fraction)")


if __name__ == "__main__":
    main()

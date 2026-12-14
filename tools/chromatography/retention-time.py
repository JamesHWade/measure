"""Use 80-digit decimal arithmetic and bisection to check ideal LC transport."""

import json
import math
import sys
from decimal import Decimal, getcontext
from pathlib import Path

getcontext().prec = 80


def reference(case):
    # Incorporate dwell as an explicit hold in the inlet schedule. Integrate
    # the exponential at the segment endpoints, without inverting a segment.
    t0, dwell, delay, a, s = (
        Decimal(case[k]) for k in ("t0", "dwell", "delay", "ln_k0", "slope")
    )
    time = [Decimal(t) + dwell for t in case["time"]]
    phi = [Decimal(f) for f in case["b"]]
    if dwell:
        time.insert(0, Decimal(0))
        phi.insert(0, phi[0])

    def distance(z):
        total = Decimal(0)
        for left, right, start, end in zip(time, time[1:], phi, phi[1:]):
            if z <= left:
                break
            width = min(z, right) - left
            rate = s * (end - start) / (right - left)
            initial = s * start - a
            if rate:
                total += ((initial + rate * width).exp() - initial.exp()) / rate
            else:
                total += width * initial.exp()
        return total

    lo, hi = Decimal(0), Decimal(case["time"][-1]) - t0 - delay
    if distance(hi) < t0:
        return None
    for _ in range(100):
        mid = (lo + hi) / 2
        if distance(mid) < t0:
            lo = mid
        else:
            hi = mid
    return float(hi + t0 + delay)


def main(path):
    rows = json.loads(Path(path).read_text(encoding="utf-8"))
    cases = {row["name"]: row for row in rows}
    if len(rows) != 15 or len(cases) != len(rows):
        raise ValueError("Expected fifteen distinct test cases")
    errors = []
    for name, row in cases.items():
        expected = reference(row)
        status = "not_eluted" if expected is None else "eluted"
        actual = row["predicted"]
        if row["status"] != status or (actual is None) != (expected is None):
            raise ValueError(f"{name}: expected {status}, got {row}")
        if expected is not None:
            if not math.isclose(expected, actual, rel_tol=2e-12, abs_tol=2e-12):
                raise ValueError(f"{name}: expected {expected}, got {actual}")
            errors.append(abs(actual - expected))

    if not 0 < len(errors) < len(rows):
        raise ValueError("Both elution states must occur")
    base = cases["detector_delay_base"]["predicted"]
    if not math.isclose(cases["detector_delay_plus"]["predicted"] - base, 0.5):
        raise ValueError("Detector delay did not shift the peak by 0.5 minutes")
    ramp = cases["ramp_reversal"]
    if math.isclose(ramp["predicted"], reference(dict(ramp, dwell=0))):
        raise ValueError("The missing-dwell negative control failed")
    print(f"Verified {len(rows)} predictions, maximum difference {max(errors):.3g} min")


if __name__ == "__main__":
    main(sys.argv[1])

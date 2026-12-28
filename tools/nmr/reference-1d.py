"""Reproduce the measured 1D 1H NMR pilot in 60-digit arithmetic from raw file bytes."""

import itertools
import re
from decimal import Decimal, getcontext
from hashlib import sha256
from pathlib import Path

getcontext().prec = 60

SOURCE = Path(__file__).resolve().parents[2] / "inst/extdata/PCRF.jdx"
DIGEST = "ec4bab2b5f8fdd1949918162af4bf46ecf9a4377735f1aafed7fe79e1fe70bea"
TOLERANCE = Decimal("1e-12")

SQZ_POS = {c: i for i, c in enumerate("@ABCDEFGHI")}
SQZ_NEG = {c: -(i + 1) for i, c in enumerate("abcdefghi")}
DIF_POS = {c: i for i, c in enumerate("%JKLMNOPQR")}
DIF_NEG = {c: -(i + 1) for i, c in enumerate("jklmnopqr")}
DUP_MAP = {c: i + 1 for i, c in enumerate("STUVWXYZs")}

ANCHOR_RE = re.compile(r"^([+-]?(?:\d+(?:\.\d*)?|\.\d+)(?:[eE][+-]\d+)?)(.*)$")
TOK_RE = re.compile(
    r"[@A-Ia-i%J-Rj-rS-Zs][0-9]*|\?|[+-]?(?:\d+(?:\.\d*)?|\.\d+)(?:[eE][+-]\d+)?"
)


def read_pcrf_real_spectrum():
    """Decode the real 1H NMR NTUPLES/ASDF page of PCRF.jdx directly from file bytes."""
    raw = SOURCE.read_bytes()
    assert sha256(raw).hexdigest() == DIGEST
    lines = [
        re.sub(r"\$\$.*$", "", ln).strip() for ln in raw.decode("ascii").splitlines()
    ]
    lines = [ln for ln in lines if ln]

    headers = {}
    for ln in lines:
        if ln.startswith("##") and "=" in ln:
            k, v = ln[2:].split("=", 1)
            key = re.sub(r"[ _-]", "", k.strip()).upper()
            if key not in headers:
                headers[key] = v.strip()

    assert headers["DATATYPE"].upper() == "NMR SPECTRUM"
    assert headers[".OBSERVENUCLEUS"] == "^1H"
    assert headers[".SOLVENTNAME"].upper() == "CHLOROFORM-D"
    freq_mhz = Decimal(headers[".OBSERVEFREQUENCY"])

    symbols = [s.strip().upper() for s in headers["SYMBOL"].split(",")]
    dims = [int(s.strip()) for s in headers["VARDIM"].split(",")]
    firsts = [Decimal(s.strip()) for s in headers["FIRST"].split(",")]
    lasts = [Decimal(s.strip()) for s in headers["LAST"].split(",")]
    factors = [Decimal(s.strip()) for s in headers["FACTOR"].split(",")]

    ix, ir = symbols.index("X"), symbols.index("R")
    n = dims[ix]
    assert n == dims[ir] == 7014
    first_x, last_x = firsts[ix], lasts[ix]
    xf, yf = factors[ix], factors[ir]
    step = (last_x - first_x) / Decimal(n - 1)
    xs = [first_x + Decimal(i) * step for i in range(n)]

    start = lines.index("##DATA TABLE=(X++(R..R)), XYDATA") + 1
    data_lines = []
    for ln in lines[start:]:
        if ln.startswith("##"):
            break
        data_lines.append(ln)

    raw_y = []
    prev_last = None
    prev_used_dif = False
    for line_no, ln in enumerate(data_lines, 1):
        m = ANCHOR_RE.match(ln)
        assert m, f"Missing anchor on line {line_no}"
        anchor = Decimal(m.group(1)) * xf
        rest = m.group(2).strip()
        tokens = TOK_RE.findall(rest)
        assert TOK_RE.sub("", rest).strip() == "", f"Unparsed token on line {line_no}"

        vals = []
        last_dif = None
        used_dif = False
        for tok in tokens:
            ch, digits = tok[0], tok[1:]
            if ch in SQZ_POS:
                vals.append(int(f"{SQZ_POS[ch]}{digits}"))
                last_dif = None
            elif ch in SQZ_NEG:
                vals.append(-int(f"{-SQZ_NEG[ch]}{digits}"))
                last_dif = None
            elif ch in DIF_POS:
                d = int(f"{DIF_POS[ch]}{digits}")
                vals.append(vals[-1] + d)
                last_dif = d
                used_dif = True
            elif ch in DIF_NEG:
                d = -int(f"{-DIF_NEG[ch]}{digits}")
                vals.append(vals[-1] + d)
                last_dif = d
                used_dif = True
            elif ch in DUP_MAP:
                cnt = int(f"{DUP_MAP[ch]}{digits}")
                for _ in range(cnt - 1):
                    vals.append(vals[-1] + (last_dif if last_dif is not None else 0))
            else:
                vals.append(int(tok))
                last_dif = None

        if prev_used_dif:
            assert vals[0] == prev_last, f"Checkpoint mismatch on line {line_no}"
            anchor_idx = len(raw_y) - 1
            vals = vals[1:]
        else:
            anchor_idx = len(raw_y)
        assert abs(anchor - xs[anchor_idx]) < abs(step) / 2
        raw_y.extend(vals)
        if vals:
            prev_last = raw_y[-1]
        prev_used_dif = used_dif

    assert len(raw_y) == n
    ys = [Decimal(v) * yf for v in raw_y]
    return freq_mhz, list(zip(xs, ys))


def reference_to_tms(
    points, low=Decimal("-0.15"), high=Decimal("0.15"), target=Decimal(0)
):
    window = [(x, y) for x, y in points if low <= x <= high]
    if not window:
        raise ValueError("No observations in reference window")
    tms_raw, tms_height = max(window, key=lambda pt: pt[1])
    shift = target - tms_raw
    shifted = [(x + shift, y) for x, y in points]
    return tms_raw, tms_height, shift, shifted


def region_integral(points, low, high, excluded=()):
    selected = sorted((x, y) for x, y in points if low <= x <= high)
    if len(selected) < 2:
        raise ValueError("Fewer than two observed coordinates in the window")
    for ex_low, ex_high in excluded:
        if any(ex_low <= x <= ex_high for x, _ in selected):
            raise ValueError("Excluded interval overlaps requested integration window")
    (x0, y0), (x1, y1) = selected[0], selected[-1]
    raw = sum(
        (xj - xi) * (yi + yj) / 2 for (xi, yi), (xj, yj) in itertools.pairwise(selected)
    )
    net = raw - (x1 - x0) * (y0 + y1) / 2
    return selected, raw, net


def local_maxima(points, min_height):
    peaks = []
    for i in range(1, len(points) - 1):
        x, y = points[i]
        if y >= min_height and y > points[i - 1][1] and y >= points[i + 1][1]:
            peaks.append((x, y))
    return peaks


if __name__ == "__main__":
    freq_mhz, raw_points = read_pcrf_real_spectrum()
    tms_raw, tms_height, shift, points = reference_to_tms(raw_points)
    excluded = [(Decimal("1.52"), Decimal("1.68"))]

    print(f"Observed frequency: {freq_mhz} MHz ({len(points)} points)")
    print(f"TMS raw apex:       {tms_raw:.12f} ppm (height {tms_height:.12f})")
    print(f"Applied shift:      {shift:+.12f} ppm ({shift * freq_mhz:+.6f} Hz)")

    regions = {
        "alpha_ch2": (Decimal("2.22"), Decimal("2.40")),
        "bis_allylic": (Decimal("2.68"), Decimal("2.86")),
        "glycerol_ch2": (Decimal("4.06"), Decimal("4.38")),
    }
    areas = {}
    for name, (lo, hi) in regions.items():
        sel, raw_area, net_area = region_integral(points, lo, hi, excluded=excluded)
        # Verify order independence on reversed acquisition order.
        sel_rev, raw_rev, net_rev = region_integral(
            list(reversed(points)), lo, hi, excluded=excluded
        )
        assert (sel, raw_area, net_area) == (sel_rev, raw_rev, net_rev)
        areas[name] = net_area
        apex_x, apex_y = max(sel, key=lambda pt: pt[1])
        pks = local_maxima(sel, Decimal("0.015"))
        spacings_hz = [
            (pks[k + 1][0] - pks[k][0]) * freq_mhz for k in range(len(pks) - 1)
        ]
        print(f"\nRegion {name} [{lo}, {hi}] ({len(sel)} pts):")
        print(f"  Endpoints: {sel[0][0]:.9f} to {sel[-1][0]:.9f} ppm")
        print(f"  Apex:      {apex_x:.12f} ppm (intensity {apex_y:.12f})")
        print(f"  Raw area:  {raw_area:.15f}")
        print(f"  Net area:  {net_area:.15f}")
        print(f"  Peaks:     {[f'{px:.6f}' for px, _ in pks]}")
        if spacings_hz:
            print(f"  Spacings:  {[f'{j:.4f} Hz' for j in spacings_hz]}")

    ratio = areas["alpha_ch2"] / areas["glycerol_ch2"]
    print(
        f"\nRelative integral ratio (alpha-CH2 / glycerol-CH2): {ratio:.12f} (6H/4H = 1.5)"
    )

    # Verify excluded overlap fails closed.
    try:
        region_integral(points, Decimal("1.45"), Decimal("1.75"), excluded=excluded)
    except ValueError:
        print("Excluded-interval overlap rejected as expected.")
    else:
        raise AssertionError("Excluded interval overlap unexpectedly succeeded")

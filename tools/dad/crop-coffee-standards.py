"""Cut inst/extdata/dad-coffee-standards out of the published file.

    python -I tools/dad/crop-coffee-standards.py LCDAD_Coffee_KOKPCOCP.mat OUT_DIR

The source is https://doi.org/10.5281/zenodo.5412345 (CC BY 4.0). Counts are
copied without any change; only scans and wavelengths are left out.
"""

import gzip
import hashlib
import io
import sys

import numpy as np
import scipy.io

MD5 = "4b813d7953fcdaefbd192b6cd98d166e"

source, out = sys.argv[1:3]
with open(source, "rb") as handle:
    if hashlib.md5(handle.read()).hexdigest() != MD5:
        sys.exit("This is not the published file.")

data = scipy.io.loadmat(source, squeeze_me=True, struct_as_record=False)["Data"]
time = np.asarray(data.Time, dtype=float)
wavelength = np.asarray(data.Wavelength, dtype=int)
counts = np.asarray(data.Data_calibration)
scans = np.flatnonzero((time >= 17.5) & (time <= 22))
channels = np.flatnonzero(
    (wavelength >= 210) & (wavelength <= 330) & ((wavelength - 210) % 4 == 0)
)
if not np.array_equal(counts, np.round(counts)):
    sys.exit("The counts are not whole numbers.")

text = io.StringIO()
text.write("run,scan,time," + ",".join(f"nm{w}" for w in wavelength[channels]) + "\n")
for run in range(counts.shape[2]):
    block = counts[np.ix_(scans, channels, [run])][:, :, 0].astype(int)
    for scan, row in zip(scans, block):
        values = ",".join(map(str, row))
        text.write(f"{run + 1},{scan + 1},{float(time[scan])!r},{values}\n")
with open(f"{out}/counts.csv.gz", "wb") as handle:
    handle.write(gzip.compress(text.getvalue().encode(), 9, mtime=0))

#!/usr/bin/env python3
"""Write the FITS data sets used by the GAIA and DS9 display benchmark.

Each set is a FITS file with a celestial TAN WCS (and a radio-velocity
third axis for cubes) and a JSON file beside it that gives its shape,
data range, 1st and 99th percentiles and SHA-256 checksum.
The data are a smooth gradient, Gaussian sources and noise, drawn from a
fixed seed, so every run writes the same bytes.
"""

from __future__ import annotations

import argparse
import hashlib
import json
import math
import os
import sys
from collections.abc import Iterator, Sequence
from dataclasses import dataclass
from pathlib import Path

import numpy as np

SEED = 20270101
BLOCK = 2880

# Rows written at a time, and the largest number of values whose
# percentiles are found exactly; above it they come from a regular sample.
ROWS_PER_BLOCK = 256
EXACT_PERCENTILE_LIMIT = 1 << 27


@dataclass(frozen=True)
class DataSet:
    """One benchmark data set: its name, FITS axis lengths and BITPIX."""

    name: str
    shape: tuple[int, ...]
    bitpix: int

    @property
    def nsources(self) -> int:
        """Number of Gaussian sources in the set."""
        return 30 if self.name.startswith("quick") or self.npixels < 100_000 else 2000

    @property
    def npixels(self) -> int:
        """Number of data values."""
        return math.prod(self.shape)

    @property
    def dtype(self) -> str:
        """Big-endian numpy type of the data."""
        return {-32: ">f4", 16: ">i2"}[self.bitpix]


SETS: dict[str, DataSet] = {
    ds.name: ds
    for ds in (
        DataSet("f32-4k", (4096, 4096), -32),
        DataSet("f32-8k", (8192, 8192), -32),
        DataSet("i16-4k", (4096, 4096), 16),
        DataSet("cube-f32", (1024, 1024, 256), -32),
        DataSet("quick-f32", (256, 256), -32),
        DataSet("quick-cube", (128, 128, 16), -32),
    )
}


def card(keyword: str, value: object, comment: str = "") -> str:
    """Return one 80-character FITS header card."""
    if isinstance(value, bool):
        text = f"{'T' if value else 'F':>20}"
    elif isinstance(value, int):
        text = f"{value:>20d}"
    elif isinstance(value, float):
        text = f"{value:>20.12G}"
    else:
        text = "'" + str(value).replace("'", "''") + "'"
    line = f"{keyword:<8}= {text}"
    if comment:
        line += f" / {comment}"
    if len(line) > 80:
        raise ValueError(f"header card too long: {line}")
    return f"{line:<80}"


def header(ds: DataSet) -> bytes:
    """Return the padded FITS header of a data set."""
    cards = [
        card("SIMPLE", True, "conforms to FITS"),
        card("BITPIX", ds.bitpix),
        card("NAXIS", len(ds.shape)),
    ]
    cards += [card(f"NAXIS{i}", n) for i, n in enumerate(ds.shape, start=1)]
    nx, ny = ds.shape[0], ds.shape[1]
    cards += [
        card("OBJECT", ds.name),
        card("BUNIT", "Jy/beam"),
        card("RADESYS", "ICRS"),
        card("EQUINOX", 2000.0),
        card("CTYPE1", "RA---TAN"),
        card("CTYPE2", "DEC--TAN"),
        card("CUNIT1", "deg"),
        card("CUNIT2", "deg"),
        card("CRPIX1", (nx + 1) / 2.0),
        card("CRPIX2", (ny + 1) / 2.0),
        card("CRVAL1", 150.0),
        card("CRVAL2", 2.0),
        card("CDELT1", -1.0 / 3600.0),
        card("CDELT2", 1.0 / 3600.0),
    ]
    if len(ds.shape) == 3:
        cards += [
            card("CTYPE3", "VRAD"),
            card("CUNIT3", "km/s"),
            card("CRPIX3", 1.0),
            card("CRVAL3", -100.0),
            card("CDELT3", 1.0),
            card("SPECSYS", "LSRK"),
        ]
    cards.append(f"{'END':<80}")
    text = "".join(cards).encode("ascii")
    return text + b" " * (-len(text) % BLOCK)


@dataclass(frozen=True)
class Sources:
    """Positions, sizes and spectra of the Gaussian sources."""

    x: np.ndarray
    y: np.ndarray
    amp: np.ndarray
    sigma: np.ndarray
    vel: np.ndarray
    width: np.ndarray


def make_sources(ds: DataSet) -> Sources:
    """Draw the sources of a data set from the fixed seed."""
    rng = np.random.default_rng(SEED)
    n = ds.nsources
    nx, ny = ds.shape[0], ds.shape[1]
    nz = ds.shape[2] if len(ds.shape) == 3 else 1
    return Sources(
        x=rng.uniform(0, nx, n),
        y=rng.uniform(0, ny, n),
        amp=rng.exponential(500.0, n),
        sigma=rng.uniform(1.5, 4.0, n),
        vel=rng.uniform(0, nz, n),
        width=rng.uniform(1.0, max(1.5, nz / 10.0), n),
    )


def plane_block(
    ds: DataSet, src: Sources, plane: int, row0: int, nrows: int
) -> np.ndarray:
    """Return rows ``row0`` to ``row0 + nrows`` of one plane as float64."""
    nx, ny = ds.shape[0], ds.shape[1]
    yy = np.arange(row0, row0 + nrows, dtype=np.float64)[:, None]
    xx = np.arange(nx, dtype=np.float64)[None, :]
    values = 100.0 + 20.0 * xx / nx + 10.0 * yy / ny + np.zeros((nrows, nx))
    if len(ds.shape) == 3:
        spectral = np.exp(-0.5 * ((plane - src.vel) / src.width) ** 2)
    else:
        spectral = np.ones_like(src.amp)
    reach = 5.0 * src.sigma
    near = (src.y + reach >= row0) & (src.y - reach < row0 + nrows) & (spectral > 1e-4)
    for i in np.flatnonzero(near):
        x0 = max(0, int(src.x[i] - reach[i]))
        x1 = min(nx, int(src.x[i] + reach[i]) + 1)
        r0 = max(0, int(src.y[i] - reach[i]) - row0)
        r1 = min(nrows, int(src.y[i] + reach[i]) + 1 - row0)
        if x1 <= x0 or r1 <= r0:
            continue
        gx = np.exp(-0.5 * ((xx[0, x0:x1] - src.x[i]) / src.sigma[i]) ** 2)
        gy = np.exp(-0.5 * ((yy[r0:r1, 0] - src.y[i]) / src.sigma[i]) ** 2)
        values[r0:r1, x0:x1] += src.amp[i] * spectral[i] * np.outer(gy, gx)
    noise = np.random.default_rng([SEED, plane, row0])
    values += noise.normal(0.0, 5.0, values.shape)
    return values


def blocks(ds: DataSet) -> Iterator[np.ndarray]:
    """Yield the data of a set in file order, a block of rows at a time."""
    src = make_sources(ds)
    ny = ds.shape[1]
    nz = ds.shape[2] if len(ds.shape) == 3 else 1
    for plane in range(nz):
        for row0 in range(0, ny, ROWS_PER_BLOCK):
            nrows = min(ROWS_PER_BLOCK, ny - row0)
            values = plane_block(ds, src, plane, row0, nrows)
            if ds.bitpix == 16:
                values = np.clip(np.rint(values), -32768, 32767)
            yield values.astype(ds.dtype)


def expected_size(ds: DataSet) -> int:
    """Size in bytes of the FITS file of a data set."""
    ndata = ds.npixels * abs(ds.bitpix) // 8
    return len(header(ds)) + ndata + (-ndata % BLOCK)


def sha256_of(path: Path) -> str:
    """SHA-256 checksum of a file."""
    digest = hashlib.sha256()
    with path.open("rb") as handle:
        while chunk := handle.read(1 << 24):
            digest.update(chunk)
    return digest.hexdigest()


def is_complete(fits: Path, ds: DataSet) -> bool:
    """Whether a FITS file and its JSON exist and agree with each other."""
    stats_path = fits.with_suffix(".json")
    if not fits.exists() or not stats_path.exists():
        return False
    if fits.stat().st_size != expected_size(ds):
        return False
    try:
        stats = json.loads(stats_path.read_text())
    except ValueError:
        return False
    return bool(stats.get("sha256") == sha256_of(fits))


def percentiles(fits: Path, ds: DataSet, offset: int) -> tuple[float, float]:
    """1st and 99th percentiles, from every value or a regular sample."""
    data = np.memmap(fits, dtype=ds.dtype, mode="r", offset=offset, shape=(ds.npixels,))
    step = max(1, -(-ds.npixels // EXACT_PERCENTILE_LIMIT))
    sample = np.asarray(data[::step], dtype=np.float64)
    p01, p99 = np.percentile(sample, [1.0, 99.0])
    return float(p01), float(p99)


def write_set(out: Path, ds: DataSet) -> Path:
    """Write one data set into ``out`` unless a complete copy is there."""
    out.mkdir(parents=True, exist_ok=True)
    fits = out / f"{ds.name}.fits"
    if is_complete(fits, ds):
        return fits
    head = header(ds)
    digest = hashlib.sha256(head)
    vmin, vmax = math.inf, -math.inf
    ndata = 0
    tmp = fits.with_name(f".{fits.name}.{os.getpid()}.tmp")
    try:
        with tmp.open("wb") as handle:
            handle.write(head)
            for values in blocks(ds):
                raw = values.tobytes()
                handle.write(raw)
                digest.update(raw)
                ndata += len(raw)
                vmin = min(vmin, float(values.min()))
                vmax = max(vmax, float(values.max()))
            pad = b"\0" * (-ndata % BLOCK)
            handle.write(pad)
            digest.update(pad)
        os.replace(tmp, fits)
    finally:
        tmp.unlink(missing_ok=True)
    p01, p99 = percentiles(fits, ds, len(head))
    stats = {
        "name": ds.name,
        "shape": list(ds.shape),
        "bitpix": ds.bitpix,
        "min": vmin,
        "max": vmax,
        "p01": p01,
        "p99": p99,
        "sha256": digest.hexdigest(),
    }
    stats_tmp = fits.with_name(f".{ds.name}.json.{os.getpid()}.tmp")
    stats_tmp.write_text(json.dumps(stats, indent=1) + "\n")
    os.replace(stats_tmp, fits.with_suffix(".json"))
    return fits


def main(argv: Sequence[str] | None = None) -> int:
    """Write the requested data sets."""
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--out", type=Path, required=True, help="output directory")
    parser.add_argument(
        "--sets",
        default=",".join(SETS),
        help="comma-separated names of the sets to write (default: all)",
    )
    args = parser.parse_args(argv)
    names = [name for name in args.sets.split(",") if name]
    unknown = [name for name in names if name not in SETS]
    if unknown:
        parser.error(f"unknown sets: {', '.join(unknown)}; known: {', '.join(SETS)}")
    for name in names:
        path = write_set(args.out, SETS[name])
        print(path)
    return 0


if __name__ == "__main__":
    sys.exit(main())

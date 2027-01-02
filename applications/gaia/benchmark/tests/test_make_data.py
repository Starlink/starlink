"""Tests of the benchmark data sets."""

import hashlib
import json
from pathlib import Path

import numpy as np

import make_data


def header_cards(path: Path) -> list[str]:
    """Return the header cards of a FITS file, up to and including END."""
    data = path.read_bytes()
    cards = []
    for start in range(0, len(data), 80):
        card = data[start : start + 80].decode("ascii")
        cards.append(card)
        if card.startswith("END "):
            return cards
    raise AssertionError("no END card")


def header_dict(path: Path) -> dict[str, str]:
    """Return the keyword values of a FITS header as stripped strings."""
    values = {}
    for card in header_cards(path):
        if card[8:10] == "= ":
            values[card[:8].strip()] = card[10:].split("/")[0].strip()
    return values


def data_of(path: Path, dtype: str) -> np.ndarray:
    """Return the data array of a FITS file."""
    nheader = len(header_cards(path)) * 80
    nheader = -(-nheader // 2880) * 2880
    head = header_dict(path)
    shape = [int(head[f"NAXIS{i}"]) for i in range(1, int(head["NAXIS"]) + 1)]
    count = int(np.prod(shape))
    return np.frombuffer(path.read_bytes(), dtype=dtype, count=count, offset=nheader)


def test_header_is_valid_fits(tmp_path: Path) -> None:
    path = make_data.write_set(tmp_path, make_data.SETS["quick-f32"])
    assert path.stat().st_size % 2880 == 0
    cards = header_cards(path)
    assert all(len(card) == 80 and card.isascii() for card in cards)
    head = header_dict(path)
    assert head["SIMPLE"] == "T"
    assert head["BITPIX"] == "-32"
    assert head["NAXIS"] == "2"
    assert head["NAXIS1"] == "256"
    assert head["NAXIS2"] == "256"
    assert head["CTYPE1"] == "'RA---TAN'"
    assert cards[-1].rstrip() == "END"


def test_cube_is_spectral(tmp_path: Path) -> None:
    path = make_data.write_set(tmp_path, make_data.SETS["quick-cube"])
    head = header_dict(path)
    assert head["NAXIS"] == "3"
    assert head["NAXIS3"] == "16"
    assert head["CTYPE3"] == "'VRAD'"


def test_data_are_big_endian_and_match_stats(tmp_path: Path) -> None:
    path = make_data.write_set(tmp_path, make_data.SETS["quick-f32"])
    stats = json.loads(path.with_suffix(".json").read_text())
    values = data_of(path, ">f4").astype(np.float64)
    for key, expected in [
        ("min", values.min()),
        ("max", values.max()),
        ("p01", np.percentile(values, 1)),
        ("p99", np.percentile(values, 99)),
    ]:
        assert abs(stats[key] - expected) <= 1e-6 * max(1.0, abs(expected)), key


def test_deterministic(tmp_path: Path) -> None:
    first = make_data.write_set(tmp_path / "a", make_data.SETS["quick-f32"])
    second = make_data.write_set(tmp_path / "b", make_data.SETS["quick-f32"])
    assert (
        hashlib.sha256(first.read_bytes()).hexdigest()
        == hashlib.sha256(second.read_bytes()).hexdigest()
    )


def test_existing_file_is_kept(tmp_path: Path) -> None:
    make_data.main(["--out", str(tmp_path), "--sets", "quick-f32"])
    path = tmp_path / "quick-f32.fits"
    before = path.stat().st_mtime_ns
    make_data.main(["--out", str(tmp_path), "--sets", "quick-f32"])
    assert path.stat().st_mtime_ns == before


def test_partial_file_is_rewritten(tmp_path: Path) -> None:
    make_data.main(["--out", str(tmp_path), "--sets", "quick-f32"])
    path = tmp_path / "quick-f32.fits"
    size = path.stat().st_size
    with path.open("r+b") as handle:
        handle.truncate(size // 2)
    make_data.main(["--out", str(tmp_path), "--sets", "quick-f32"])
    stats = json.loads(path.with_suffix(".json").read_text())
    assert hashlib.sha256(path.read_bytes()).hexdigest() == stats["sha256"]


def test_int16_set(tmp_path: Path) -> None:
    ds = make_data.DataSet(name="small-i16", shape=(64, 64), bitpix=16)
    path = make_data.write_set(tmp_path, ds)
    assert header_dict(path)["BITPIX"] == "16"
    values = data_of(path, ">i2")
    assert values.size == 64 * 64
    assert values.max() > values.min()

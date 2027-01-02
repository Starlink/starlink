# Machines

Each results file is named `YYYY-MM-DD-MACHINE-APP-LABEL.jsonl`; `MACHINE` is a heading below.

## slac-build

The build host for the Starlink tree, a shared node: its results check that the benchmark runs, and are not a fair comparison.

- CPU: AMD EPYC 7713P, 64 cores, 128 threads (118 available to the run).
- Memory: 503 GB.
- GPU: none; Mesa software rendering.
- Operating system: Rocky Linux 9.6.
- Display: Xvfb (Rocky Linux 9 container), 1600 × 1400 × 24, scale 1, MIT-SHM available; no window manager.
- Load average during the run: 33 to 40, from other users.
- GAIA 4.4.9 (Starlink build), Tk 8.6.13, X11.
- SAOImage DS9 8.8.1 (centos-stream-9 binary), Tk 9.0.3, X11.

## Maintainer's Linux machine

To be filled in: CPU, memory, GPU, distribution, desktop, screen size and scale, versions of GAIA, DS9 and Tk.

## Maintainer's Mac

To be filled in: model, CPU, memory, macOS version, screen size and backing scale, versions of GAIA (XQuartz), DS9 (Aqua) and Tk.

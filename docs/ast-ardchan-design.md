# Proposal: an ArdChan class for reading and writing ARD region descriptions

## Motivation

ARD (ASCII Region Definition, SUN/183) is the Starlink text format for regions of N-dimensional data.
It is read today only by the Fortran ARD library, which turns a description directly into a pixel mask (`ARD_WORK`) or a plot (`ARD_PLOT`); it does not produce AST Regions.

An `ArdChan`, analogous to `StcsChan` and `MocChan`, would read an ARD description into an AST Region and write a Region back out as ARD.
That gives:

- **One region model.**
  ARD, STC-S and MOC descriptions all become AST Regions, so they can be converted between formats, combined, mapped into other coordinate systems with `astMapRegion`, and tested with `astPointInRegion`/`astOverlap`.
- **ARD from Python.**
  pyast users get ARD support without the Fortran library.
- **Display-independent drawing.**
  Applications draw a Region with `astRegionOutline` (or `astBorder` on a Plot whose current Frame is the Region) through whatever Grf module they use, exactly as they draw coordinate grids.
  GAIA already does this for STC-S, and would use the same path for ARD regions, which today are Tcl-level Tk canvas items with their own Tcl ARD parser and writer.
- **Masks from AST.**
  `astMask<X>` on a Region read through an ArdChan should give the same mask as `ARD_WORK` on the same description, which also opens the way to reimplementing the mask side of the ARD library on top of AST later.

## ARD's pixel rules match AST's

SUN/183 ("Values within the Pixel Mask") defines inclusion as:

- regions with non-zero volume (POLYGON, CIRCLE, BOX, ...): the pixel is included if its *centre* lies on or within the boundary;
- regions with zero volume (POINT, LINE, ROW, COLUMN): the pixel is included if the region passes *through* it, where the pixel with index I along an axis covers pixel coordinates (I−1) < P ≤ I.

The `astMask<X>` documentation describes the same two cases: pixel centres inside the Region (with the `Closed` attribute deciding centres exactly on the boundary), except for zero-volume Regions, for which a pixel is included if any part of the Region passes through it.
At present PointList is the only zero-volume Region, and it implements this by overriding the `Mask<X>` methods.
So ARD's volume regions map onto AST Regions with `Closed=1`, and its zero-volume regions need zero-volume AST Regions (see below).

## Mapping ARD to AST

### Keywords

| ARD keyword | Arguments | AST Region | Notes |
|---|---|---|---|
| `BOX` | centre (N), side lengths (N) | `Box` (form 0: centre and a corner) | N-dimensional |
| `RECT` | two opposite corners (2N) | `Box` (form 1: two corners) | N-dimensional |
| `CIRCLE` | centre (N), radius | `Circle` (form 1: centre and radius) | N-dimensional sphere for N > 2; check that ARD's radius and AST's agree on a SkyFrame (arc distance) |
| `ELLIPSE` | centre, half-axes, angle (degrees from axis 1 towards axis 2) | `Ellipse` (form 1) | 2D only; check the angle convention against `astEllipse` |
| `ROTBOX` | centre, side lengths, angle | `Polygon` with four vertices | 2D only; ARD defines the edges as geodesics, as Polygon does |
| `POLYGON` | vertices | `Polygon` | 2D only; geodesic edges in both |
| `POINT` / `PIXEL` | any number of positions | `PointList` | zero volume |
| `LINE` | two positions (2N) | **new zero-volume line Region** | see below |
| `ROW` | any number of Y values | **zero-volume, unbounded lines parallel to axis 1** | 2D only; see below |
| `COLUMN` | any number of X values | **zero-volume, unbounded lines parallel to axis 2** | 2D only; see below |
| `WHOLE` | none | negated `NullRegion` | |
| `FRAME` | border width | `Box` inset from the mask bounds | needs the mask bounds; see open questions |
| `INPUT` | none | the caller's input mask | not a Region; see open questions |

A keyword with several arguments sets (`POINT`, `ROW`, `COLUMN`) produces one Region covering all of them.

### Operators

| ARD | AST |
|---|---|
| `.NOT.` (or `-`) | `astNegate` |
| `.AND.` | `CmpRegion` with `AST__AND` |
| `.OR.` | `CmpRegion` with `AST__OR` |
| `.XOR.` | `CmpRegion` with `AST__XOR` |
| `.EQV.` | negated `AST__XOR` CmpRegion |
| `( ... )` | nesting of the above |

Precedence, highest first: `.NOT.`, `.AND.`, `.OR.`, then `.XOR.` and `.EQV.` (equal).
Juxtaposed keywords without an operator are combined with `.OR.` (the ARD default).

### Statements

| ARD statement | AST |
|---|---|
| `DIMENSION(N)` | number of axes of the user Frame (default 2) |
| `COFRAME(domain, attr=value, ...)` | `SkyFrame` for `SKY` (2D), `TimeFrame` for `TIME`, `SpecFrame` for `SPECTRUM`, `DSBSpecFrame` for `DSBSPECTRUM` (1D); otherwise a plain `Frame` with that Domain; the remaining arguments are attribute settings |
| `WCS(...)` | an embedded native AST FrameSet dump, read with a `Channel`; its current Frame is the user Frame |
| `COEFFS`, `OFFSET`, `SCALE`, `TWIST`, `STRETCH` (deprecated) | a linear `MatrixMap`/`ShiftMap`/`WinMap` combination from user to application coordinates, applied with `astMapRegion` |

With no `COFRAME` or `WCS` statement, positions are in a default N-dimensional Frame.
The ARD library makes that the current Frame of the application FrameSet (`ARD_WCS`) or pixel coordinates; the channel cannot know the application FrameSet, so it would use a plain Frame (for example with Domain `PIXEL`) and leave the caller to map the Region onto its data.

## The zero-volume line Region

ARD's `LINE`, `ROW` and `COLUMN` select every pixel the line passes through.
A Polygon of very small height cannot reproduce this: as a volume Region it is masked by pixel centres, so a thin polygon selects almost no pixels along a diagonal line, and widening it to about a pixel selects a different set from ARD.

A new Region class is therefore proposed, provisionally `LineList` by analogy with `PointList`:

- a set of line segments in an N-dimensional Frame, each defined by two end points, with segments following geodesics of the Frame (as Polygon edges do), so that lines on a SkyFrame are great-circle arcs;
- zero volume: `Mask<X>` overridden to include every pixel a segment passes through, using a grid-traversal algorithm in grid coordinates;
- `RegionOutline`/`Border` draw the segments themselves;
- negation and `Closed` handled as for PointList (closed when not negated, open when negated);
- support for unbounded lines, to represent `ROW` and `COLUMN` without knowing the mask bounds (for example, an end point with `AST__BAD` on the varying axis meaning "unbounded", as Interval uses `AST__BAD` for unbounded limits).

An alternative for `ROW`/`COLUMN` is to treat an `Interval` (or `Box`) with zero width on one axis as a zero-volume Region in `astMask<X>`, so that degenerate Intervals select the pixels they pass through.
That would avoid unbounded segments in the new class, but changes the masking behaviour of an existing class.

## Pixel-edge convention

ARD assigns a coordinate exactly on a pixel boundary to the *lower* pixel: pixel I covers (I−1) < P ≤ I (the ARD library uses a ceiling function).
`PointList`'s `Mask<X>` finds a point's pixel by rounding its grid coordinate (`round()`), which assigns a point exactly on a boundary to the *upper* pixel.

This matters in practice: ARD descriptions in pixel coordinates are often written with integer values, which lie exactly on pixel edges.
For example, `POINT(10,10)` selects pixel (10,10) in ARD, but on my reading of the code `astMask<X>` would select pixel (11,11) for the equivalent PointList.
The new line class and PointList need to follow the ARD convention, either as their behaviour or under an attribute, for masks to agree.
(Not yet confirmed by running the code.)

## Writing ARD

| AST Region | ARD written |
|---|---|
| `Circle`, `Ellipse` (2D) | `CIRCLE`, `ELLIPSE` |
| `Box` | `RECT` (or `BOX`) |
| `Polygon` | `POLYGON` |
| `PointList` | `POINT` |
| `LineList` | `LINE`, `ROW`, `COLUMN` |
| `CmpRegion` | operators, with parentheses as needed |
| negated Region | `.NOT.` |
| negated `NullRegion` | `WHOLE` |
| Frame | `COFRAME` when it can be described by a Domain and attribute settings, otherwise a `WCS` statement containing a FrameSet dump |

Regions that ARD cannot express (Prism, Moc, Stc*, Interval with unbounded limits, Regions with non-linear relations to their Frame that cannot be represented) should make `astWrite` report an error, as StcsChan does for things STC-S cannot express.
An optional attribute could allow writing an approximation (for example the Region's outline as a POLYGON), but should be off by default.

## Open questions

1. **`INPUT`**: refers to the mask supplied to `ARD_WORK`, which has no Region equivalent.
   Options: an error on reading; or a method or attribute on the channel through which the caller supplies a Region to stand in for it.
2. **`FRAME`**: needs the bounds of the mask (and, in ARD, an isomorphic user-to-pixel mapping).
   Options: an error unless the caller supplies the grid bounds and the pixel FrameSet to the channel; or a dedicated Region that is resolved when masked.
3. **Default coordinate system**: whether the channel should accept an application FrameSet from the caller (the equivalent of `ARD_WCS`) so that descriptions without `COFRAME`/`WCS` are interpreted as the ARD library would.
4. **Version-1 statements**: whether to support `COEFFS`/`OFFSET`/`SCALE`/`TWIST`/`STRETCH` on reading (they are deprecated but appear in old files), and never write them.
5. **Comments and GRP syntax**: which parts of the GRP-level syntax (indirection files, continuation, comment characters, the `<!! ... !!>` verbatim markers around `WCS` dumps) the channel accepts.
6. **Class name** for the line Region.

## Testing

- For every example in SUN/183 and the ARD library's own tests (`ard_test`, `ard_ctest`), compare `astMask<X>` on the Region read through ArdChan with `ARD_WORK` on the same description, over grids chosen to include integer and half-integer positions, regions touching pixel edges and corners, and lines at many angles.
- Round-trip: read, write and read again, and compare masks.
- Sky regions: compare against the ARD library with `COFRAME(SKY, ...)` and `WCS` statements, including regions crossing RA=0 and near the poles.
- Unit tests in `ast_tester` for the new line Region on its own (masking, negation, mapping, outline drawing).

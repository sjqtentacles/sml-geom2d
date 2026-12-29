# sml-geom2d

[![CI](https://github.com/sjqtentacles/sml-geom2d/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-geom2d/actions/workflows/ci.yml)

Constructive 2D computational geometry in pure Standard ML — the orientation
(cross-product) primitive, segment intersection, signed polygon area and
centroid, point-in-polygon, **Andrew's monotone-chain convex hull**, a
**Bowyer-Watson Delaunay triangulation** (with an empty-circumcircle validator),
and **Sutherland-Hodgman polygon clipping** (half-plane and convex-polygon).
Points are `Glm.Vec2.t` from the vendored
[`sml-glm`](https://github.com/sjqtentacles/sml-glm). No FFI, no external
dependencies, and **deterministic**, byte-identically under both
[MLton](http://mlton.org/) and [Poly/ML](https://www.polyml.org/).

This is *constructive* geometry (build hulls / triangulations / clipped
polygons), distinct from collision detection and response.

## Status

- 163 assertions, green on MLton and Poly/ML.
- Basis-library + vendored `sml-glm` only; deterministic across compilers.
- Vendors `sml-glm` (Layout B), so the repo builds standalone.

## Install

With [`smlpkg`](https://github.com/diku-dk/smlpkg):

```
smlpkg add github.com/sjqtentacles/sml-geom2d
smlpkg sync
```

Include the MLB from your own (it pulls in the vendored `sml-glm`):

```
local
  $(SML_LIB)/basis/basis.mlb
  lib/github.com/sjqtentacles/sml-geom2d/... (via smlpkg)
in
  ...
end
```

This brings `structure Geom2D` (and the vendored `Glm`) into scope.

## Quick start

```sml
val p = Geom2D.pt   (* (real * real) -> point *)

(* orientation primitive *)
val c  = Geom2D.cross (p (0.0,0.0), p (1.0,0.0), p (0.0,1.0))   (* 1.0, CCW *)
val o  = Geom2D.orientation (p (0.0,0.0), p (1.0,0.0), p (0.0,1.0)) (* CounterClockwise *)

(* segment intersection *)
val hit = Geom2D.segmentsIntersect
            ((p (0.0,0.0), p (2.0,2.0)), (p (0.0,2.0), p (2.0,0.0)))   (* true *)
val xy  = Geom2D.segmentIntersection
            ((p (0.0,0.0), p (2.0,2.0)), (p (0.0,2.0), p (2.0,0.0)))   (* SOME (1,1) *)

(* polygons (vertex list, implicitly closed) *)
val sq   = [p (0.0,0.0), p (1.0,0.0), p (1.0,1.0), p (0.0,1.0)]
val a    = Geom2D.area sq                       (* 1.0 *)
val g    = Geom2D.centroid sq                   (* (0.5, 0.5) *)
val reg  = Geom2D.pointInPolygon sq (p (0.5,0.5))   (* Inside *)

(* convex hull: CCW, canonical order, collinear points dropped *)
val hull = Geom2D.convexHull
             [p (0.0,0.0), p (2.0,0.0), p (2.0,2.0), p (0.0,2.0), p (1.0,1.0)]

(* Delaunay triangulation: index triples in canonical order *)
val tris = Geom2D.delaunay sq                   (* two triangles *)
val ok   = Geom2D.isDelaunay sq                 (* empty-circumcircle property *)

(* Sutherland-Hodgman clipping *)
val left = Geom2D.clipHalfPlane (p (0.5,0.0), p (0.5,1.0)) sq  (* x <= 0.5 half *)
val clp  = Geom2D.clipPolygon { subject = sq, clip = hull }
```

## API (`signature GEOM2D`)

```sml
type point = Glm.Vec2.t
val pt : real * real -> point
val px : point -> real
val py : point -> real
val eps : real
exception NonFinite

(* orientation primitive *)
val cross : point * point * point -> real
datatype turn = CounterClockwise | Clockwise | Collinear
val orientation : point * point * point -> turn

(* segments *)
val segmentsIntersect   : (point * point) * (point * point) -> bool
val segmentIntersection : (point * point) * (point * point) -> point option

(* polygons (vertex list, implicitly closed) *)
val signedArea : point list -> real
val area       : point list -> real
val centroid   : point list -> point
datatype region = Inside | Outside | OnBoundary
val pointInPolygon : point list -> point -> region
val containsPoint  : point list -> point -> bool

(* convex hull (Andrew's monotone chain) *)
val convexHull : point list -> point list

(* Delaunay triangulation (Bowyer-Watson) *)
val delaunay   : point list -> (int * int * int) list
val isDelaunay : point list -> bool

(* clipping (Sutherland-Hodgman) *)
val clipHalfPlane : point * point -> point list -> point list
val clipPolygon   : { subject : point list, clip : point list } -> point list

(* deterministic ASCII rendering *)
val renderHull : { points : point list, cols : int, rows : int } -> string
```

### Conventions

- **Points** are `Glm.Vec2.t`; `pt`/`px`/`py` construct and project so callers
  never need to `open Glm`. Polygons are vertex lists, implicitly closed.
- **Orientation**: `cross (a,b,c)` is twice the signed area of the triangle
  `(b-a) x (c-a)` — positive for a counter-clockwise turn, negative clockwise,
  zero collinear. `orientation` reports `Collinear` when `cross` is within
  rounding error of zero.
- **`signedArea`** is the shoelace sum: positive when the vertices wind CCW.
  `area` is its absolute value; `centroid` is the area-weighted polygon
  centroid (falling back to the vertex average for a degenerate polygon, and
  raising `Empty` on the empty list).
- **`convexHull`** uses Andrew's monotone chain and returns the hull
  counter-clockwise starting at the lexicographically smallest vertex
  (x then y), dropping collinear edge points. Fewer than three distinct points
  return the deduplicated input.
- **`delaunay`** is Bowyer-Watson with a vertex at infinity in place of the
  usual finite super-triangle, so the triangles always cover the convex hull.
  Triangles are index
  triples into the input list, each triple sorted ascending and the list sorted
  lexicographically, so the result is **canonical** and identical on both
  compilers. `isDelaunay` checks the defining empty-circumcircle property.
  Cocircular inputs (e.g. a square) have an ambiguous diagonal; the count and
  the Delaunay property are still well-defined.
- **Clipping** is Sutherland-Hodgman: `clipHalfPlane (a,b)` keeps the side to
  the *left* of the directed line `a -> b`; `clipPolygon` clips a (possibly
  non-convex) subject by a **convex, CCW** clip polygon. A vertex on the clip
  line appears once, and a subject that only touches the line from outside
  gives `[]`.
- **Tolerances**: a predicate treats its result as zero when it is within the
  rounding error of the coordinates it came from, so scaling the input does not
  change the answer. A call too close to make in floating point is made in
  exact integers, so it is the same on every compiler and processor. `eps` (`1e-9`) is only the relative slack at the ends of
  the segments in `segmentIntersection`. Combinatorial output (hull vertices,
  triangle indices, clipped vertices) is exact.
- **`NonFinite`** is raised by the hull, Delaunay, clipping and rendering
  functions when a coordinate is NaN or infinite.

## Build & test

```
make test        # MLton
make test-poly   # Poly/ML
make all-tests   # both
make example     # build + run examples/demo.sml (writes assets/hull.txt)
make clean
```

Both compilers run the same strict-TDD suite seeded with closed-form vectors:
hand-computed cross products and orientations; segment-intersection true/false
cases with exact intersection points; unit-square area `= 1`, the `(0,0),(4,0),
(0,3)` triangle area `= 6`, and centroids `(0.5,0.5)` / `(2,2)`; in/out/boundary
point classification for convex and concave polygons; a canonical convex hull
pinned vertex-for-vertex; Delaunay of a square (2 triangles), a square + centre
(4 triangles) and a general-position set, each checked for valid indices, the
empty-circumcircle property, and triangle-area sums; and half-plane / convex
clips pinned to known vertices and areas.

## Example

`make example` takes a fixed 12-point set, computes its convex hull and a
Delaunay triangulation, and renders a deterministic ASCII scatter plus a hull /
triangle listing (output is byte-identical under MLton and Poly/ML, and is the
committed asset [`assets/hull.txt`](assets/hull.txt)):

```
=== sml-geom2d demo ===========================================

Point set (12 points):
  (0.0, 0.0)  (8.0, 0.0)  (10.0, 4.0)  (7.0, 9.0)  (2.0, 10.0)  (-2.0, 6.0)  (3.0, 3.0)  (5.0, 5.0)  (6.0, 2.0)  (1.0, 5.0)  (4.0, 7.0)  (8.0, 6.0)

Convex hull (Andrew's monotone chain, canonical CCW order):
  (-2.0, 6.0) -> (0.0, 0.0) -> (8.0, 0.0) -> (10.0, 4.0) -> (7.0, 9.0) -> (2.0, 10.0)
  vertices = 6   area = 89.00   centroid = (3.9, 4.6)

ASCII scatter  ( o = point,  # = hull vertex,  * = hull edge ):

+------------------------------------------------+
|................#****...........................|
|..............**.....**********.................|
|............**.................****#............|
|..........**........................*...........|
|........**...........................**.........|
|......**...............................*........|
|....**..................o...............*.......|
|..**.....................................**.....|
|#*.....................................o...*....|
|.*..........................................*...|
|.*..........o..............o.................**.|
|..*............................................#|
|...*..........................................*.|
|....*...............o........................*..|
|....*.......................................*...|
|.....*.........................o...........*....|
|......*...................................*.....|
|.......*.................................*......|
|.......*................................*.......|
|........#******************************#........|
+------------------------------------------------+

Delaunay triangulation (Bowyer-Watson, canonical index order):
  [0, 1, 8]  (0.0, 0.0) (8.0, 0.0) (6.0, 2.0)
  [0, 5, 9]  (0.0, 0.0) (-2.0, 6.0) (1.0, 5.0)
  [0, 6, 8]  (0.0, 0.0) (3.0, 3.0) (6.0, 2.0)
  [0, 6, 9]  (0.0, 0.0) (3.0, 3.0) (1.0, 5.0)
  [1, 2, 8]  (8.0, 0.0) (10.0, 4.0) (6.0, 2.0)
  [2, 3, 11]  (10.0, 4.0) (7.0, 9.0) (8.0, 6.0)
  [2, 8, 11]  (10.0, 4.0) (6.0, 2.0) (8.0, 6.0)
  [3, 4, 10]  (7.0, 9.0) (2.0, 10.0) (4.0, 7.0)
  [3, 10, 11]  (7.0, 9.0) (4.0, 7.0) (8.0, 6.0)
  [4, 5, 9]  (2.0, 10.0) (-2.0, 6.0) (1.0, 5.0)
  [4, 9, 10]  (2.0, 10.0) (1.0, 5.0) (4.0, 7.0)
  [6, 7, 8]  (3.0, 3.0) (5.0, 5.0) (6.0, 2.0)
  [6, 7, 9]  (3.0, 3.0) (5.0, 5.0) (1.0, 5.0)
  [7, 8, 11]  (5.0, 5.0) (6.0, 2.0) (8.0, 6.0)
  [7, 9, 10]  (5.0, 5.0) (1.0, 5.0) (4.0, 7.0)
  [7, 10, 11]  (5.0, 5.0) (4.0, 7.0) (8.0, 6.0)
  triangles = 16   empty-circumcircle property holds = true

===============================================================
```

### Poly/ML note

CI builds Poly/ML 5.9.1 from source rather than using the Ubuntu package
(Poly/ML 5.7.1), whose X86 code generator crashes (`asGenReg raised while
compiling`) on heavy real-arithmetic code. See `.github/workflows/ci.yml`.

The renderer rounds with `floor (x + 0.5)` rather than `Real.round`, because
`Real.round`'s round-half-to-even tie handling differs between the two
compilers; `floor (x + 0.5)` keeps the ASCII asset byte-identical.

## License

MIT — see [LICENSE](LICENSE).

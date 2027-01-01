# sml-geom2d

[![CI](https://github.com/sjqtentacles/sml-geom2d/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-geom2d/actions/workflows/ci.yml)

Constructive 2D computational geometry in pure Standard ML — the orientation
(cross-product) primitive, segment intersection, signed polygon area and
centroid, point-in-polygon, **Andrew's monotone-chain convex hull**, a
**Bowyer-Watson Delaunay triangulation** (with an empty-circumcircle validator),
and **Sutherland-Hodgman polygon clipping** (half-plane and convex-polygon).
On top of those: **exact predicates** (`orient2d`, `inCircle`), polygon
queries (perimeter, bounding box, orientation, convexity, simplicity, winding
number, distances), `segmentHit` (which reports collinear overlap), a **fast
exact Delaunay** (`delaunayFast`) and tools for any triangle list (validator,
edges, neighbours, circumcircles).
Points are `Glm.Vec2.t` from the vendored
[`sml-glm`](https://github.com/sjqtentacles/sml-glm). No FFI, no external
dependencies, and **deterministic**, byte-identically under both
[MLton](http://mlton.org/) and [Poly/ML](https://www.polyml.org/).

This is *constructive* geometry (build hulls / triangulations / clipped
polygons), distinct from collision detection and response.

## Status

- 567 assertions, green on MLton and Poly/ML.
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

(* exact predicates: signs, no tolerance *)
val s1 = Geom2D.orient2d (p (0.0,0.0), p (1.0,1.0), p (2.0,2.0))          (* 0 *)
val s2 = Geom2D.inCircle (p (0.0,0.0), p (2.0,0.0), p (0.0,2.0), p (1.0,1.0)) (* 1, inside *)

(* polygon queries *)
val len  = Geom2D.perimeter sq                              (* 4.0 *)
val box  = Geom2D.boundingBox sq                            (* SOME ((0,0), (1,1)) *)
val ccw  = Geom2D.isCCW sq                                  (* true *)
val cvx  = Geom2D.isConvex sq                               (* true *)
val smp  = Geom2D.isSimple sq                               (* true *)
val wn   = Geom2D.windingNumber sq (p (0.5,0.5))            (* 1 *)
val d    = Geom2D.distPointPolygon sq (p (3.0,0.5))         (* 2.0 *)
val txt  = Geom2D.pointToString (p (1.5,~0.25))             (* "(1.500000, -0.250000)" *)

(* segments: overlap is told apart from a miss *)
val h1 = Geom2D.segmentHit ((p (0.0,0.0), p (2.0,0.0)), (p (1.0,0.0), p (3.0,0.0)))
           (* Overlap ((1,0), (2,0)) *)
val h2 = Geom2D.segmentHit ((p (0.0,0.0), p (2.0,2.0)), (p (0.0,2.0), p (2.0,0.0)))
           (* Point (1,1) *)

(* a clip polygon in either direction, refused if not convex *)
val chk = Geom2D.clipPolygonChecked { subject = sq, clip = List.rev hull }   (* SOME ring *)

(* fast exact Delaunay, and tools for any triangle list *)
val fast  = Geom2D.delaunayFast sq                          (* two triangles *)
val valid = Geom2D.isDelaunayTriangulation sq fast          (* true *)
val es    = Geom2D.delaunayEdges fast                       (* five edges, (i, j) with i < j *)
val nbs   = Geom2D.triangleNeighbours fast                  (* ~1 marks a hull edge *)
val cc    = Geom2D.circumcenter (p (0.0,0.0), p (2.0,0.0), p (0.0,2.0))  (* SOME (1,1) *)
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

(* exact predicates: 1, 0 or ~1 *)
val orient2d : point * point * point -> int
val inCircle : point * point * point * point -> int

(* points *)
val pointEq          : point * point -> bool
val pointToString    : point -> string
val pointToStringFix : int -> point -> string

(* polygon queries *)
val perimeter        : point list -> real
val boundingBox      : point list -> (point * point) option
val isCCW            : point list -> bool
val ensureCCW        : point list -> point list
val isConvex         : point list -> bool
val isSimple         : point list -> bool
val windingNumber    : point list -> point -> int
val distPointSegment : point -> point * point -> real
val distPointPolygon : point list -> point -> real

(* segment intersection with overlap; checked clipping *)
datatype hit = NoHit | Point of point | Overlap of point * point
val segmentHit : (point * point) * (point * point) -> hit
val clipPolygonChecked :
  { subject : point list, clip : point list } -> point list option

(* triangles and triangulations *)
val circumcenter : point * point * point -> point option
val circumradius : point * point * point -> real option
val delaunayFast : point list -> (int * int * int) list
val isDelaunayTriangulation : point list -> (int * int * int) list -> bool
val delaunayEdges      : (int * int * int) list -> (int * int) list
val triangleNeighbours : (int * int * int) list -> (int * int * int) list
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
- **`segmentIntersection`** returns the meeting point of two segments that are
  not parallel, a touch at an endpoint included. It returns `NONE` both for a
  miss and for collinear segments, overlapping or not; use `segmentHit` to tell
  those apart.
- **A non-convex subject** clipped by Sutherland-Hodgman still comes back as a
  single ring: if the clip cuts it into several pieces, they are joined by
  edges that run along the clip line on top of each other (so the ring is not
  simple, though its area is right). `clipPolygon` gives `[]` for a clockwise
  clip polygon; `clipPolygonChecked` accepts either direction and returns
  `NONE` for a clip that is not convex.

### Exact predicates and what is built on them

The functions above work with a tolerance: points within rounding error of a
line count as on it. `orient2d`, `inCircle` and everything listed after them in
the API decide on the coordinates exactly as given, with no tolerance:

- **`orient2d (a, b, c)`** is the sign of `cross (a, b, c)`; **`inCircle
  (a, b, c, d)`** is 1 when `d` is strictly inside the circle through
  counter-clockwise `a, b, c`, ~1 outside, 0 exactly on it (reversed for a
  clockwise triangle). Each is evaluated in floating point with an error bound
  (Shewchuk 1997) and, when the bound does not settle it, again in `IntInf` on
  the mantissas, so the answer is the true sign for any finite doubles,
  subnormal and huge ones included.
- **`isCCW`, `ensureCCW`, `isConvex`, `isSimple`, `windingNumber`,
  `segmentHit`** use those signs. `isConvex` accepts either direction, allows
  vertices in the middle of a straight edge and repeated consecutive vertices,
  and rejects rings that turn one way but go round more than once (a
  pentagram). `isSimple` tests every pair of edges, so it is quadratic.
  `windingNumber` is not meaningful for a point on the ring itself.
- **`segmentHit`** returns `Point` with the exact endpoint when the segments
  touch at one, `Point` with the crossing otherwise (the exact one, each
  coordinate rounded once to the nearest real, also for nearly parallel
  segments), and `Overlap (p, q)` with `p` before `q` in (x, y) order for collinear segments that share
  a stretch.
- **`clipPolygonChecked`** is Sutherland-Hodgman in integers, with the corners
  rounded once at the end. It has no tolerance, so unlike `clipPolygon` it does
  not lose a clip polygon thinner than rounding error or one of extreme size.
  It is slower: 0.58 s against 0.13 s for a 2,000-gon clipped by a 2,000-gon,
  0.27 s against 0.01 s for a 100,000-gon clipped by a square (MLton).
- **`circumcenter`, `circumradius`** are computed in integers too and rounded at
  the end, so thin, tiny and huge triangles give the right circle. `NONE` means
  collinear corners, a non-finite coordinate, or a circle too large for a real.
  About 4 microseconds a call.
- **`distPointSegment`, `distPointPolygon`, `perimeter`** are floating point with
  an integer fallback where that would overflow, underflow or cancel: relative
  error below 1e-12 at any scale above the subnormal range, and a distance of
  exactly 0 for a point exactly on the segment. They never raise; a NaN or
  infinite coordinate makes a distance NaN. Their last bits may differ where a
  compiler fuses multiply and add.
- **`pointToString`** prints six decimals (`pointToStringFix k` prints `k`),
  rounding the exact binary value half to even in integers, because
  `Real.fmt` does not round the same way on both compilers.
- **Non-finite coordinates**: the exact functions raise `NonFinite`;
  those returning an option (`clipPolygonChecked`, `circumcenter`,
  `circumradius`) return `NONE`; `boundingBox` (which skips NaN), `pointEq`,
  `pointToString`, `perimeter` and the distance functions never raise.

### `delaunay` and `delaunayFast`

`delaunayFast` is a second triangulator, not a replacement: `delaunay` keeps
its behaviour and its results.

| | `delaunay` | `delaunayFast` |
|---|---|---|
| Near-collinear hull points | treated as collinear, no sliver triangles | a real sliver triangle if the point is off the line by even one unit in the last place |
| Four points on a circle | tie left as found | tie left as found; may pick the other diagonal |
| Repeated points | within rounding of each other | exactly equal only |
| Cost | quadratic | expected O(n log n) for points that are not adversarially placed |
| Passes `isDelaunayTriangulation` | unless rounding made it drop a sliver | always |

Both return index triples sorted ascending in a lexicographically sorted list,
and both give the same list for points in general position (the suite checks
120 uniform clouds). `delaunayFast` inserts points along a Hilbert curve,
locates each by walking from the previous one, and keeps the mesh in arrays
with a vertex at infinity for the hull.

The case where `delaunayFast` is slow is a far outlier together with many
collinear points in scattered order: the curve's grid of 2^15 by 2^15 cells
covers the bounding box, so the outlier pushes all the others into one cell and
they are inserted in input order. With (1e9, 1e9) and n points (i * 7919 mod n,
0), n = 5,000 / 10,000 / 20,000 took 0.6 / 1.3 / 7.0 s on MLton and 0.9 / 2.3 /
13.3 s on Poly/ML. Leave the outlier out, or sort the points first. An outlier
next to a cluster that is not collinear does little harm.

CPU time measured once on one machine (Apple Silicon, MLton 20241230 and
Poly/ML 5.9.2; the growth is what matters), uniform random points, with both
functions returning the same triangles:

| points | `delaunay` MLton | `delaunayFast` MLton | `delaunay` Poly/ML | `delaunayFast` Poly/ML |
|---:|---:|---:|---:|---:|
| 2,000 | 35 ms | 3 ms | 91 ms | 4 ms |
| 20,000 | 2,740 ms | 50 ms | 7,151 ms | 65 ms |
| 200,000 | not run | 661 ms | not run | 885 ms |

`isDelaunayTriangulation points tris` checks any triangle list in O(n log n):
indices in range, no degenerate triangle, every edge shared correctly, the
boundary exactly the convex hull with every point on it a vertex, total area
equal to the hull's (in integers), every distinct point used, and no
neighbouring corner strictly inside a circumcircle. `delaunayEdges` and
`triangleNeighbours` work on any triangle list and never raise.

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

The later suites add: the exact predicates against an independent integer
oracle on grids of neighbouring doubles around collinear and cocircular
configurations, and at scales from subnormal to 2^900 (`test_exact.sml`); the
polygon queries, `segmentHit` against an integer oracle on 4,000 grid segment
pairs and on 200 nearly parallel ones, distances against integer arithmetic,
inputs from the subnormal range to 2^1021, and rings of 20,000 vertices
(`test_queries.sml`); `delaunayFast` and
`isDelaunayTriangulation` against a brute-force oracle on 240 small clouds and
1,920 damaged triangulations, then on 10,000 points
(`test_triangulation.sml`); exact values where the first suites only checked a
bound (`test_pins.sml`); and properties of the hull, `delaunay`, clipping and
segment intersection over seeded clouds of 3 to 200 points
(`test_properties.sml`). Clouds come from a fixed-seed generator in
`test/gen.sml`.

## Example

`make example` takes a fixed 12-point set, computes its convex hull and a
Delaunay triangulation, renders a deterministic ASCII scatter plus a hull /
triangle listing, and then runs the polygon queries, the exact predicates,
`segmentHit` and the fast Delaunay on the same points (output is
byte-identical under MLton and Poly/ML, and is the committed asset
[`assets/hull.txt`](assets/hull.txt)):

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

Polygon queries on the hull:
  convex = true   counter-clockwise = true   simple = true
  perimeter = 35.38   bounding box = (-2.0, 0.0) .. (10.0, 10.0)
  winding number around (5.0, 5.0) = 1   distance from there to the boundary = 3.77

Exact predicates (no tolerance):
  orient2d (0,0) (1,1) (2,2)         = 0
  orient2d (0,0) (1,1) (2,2 + 2^-51) = 1
  inCircle (65,0) (0,65) (-65,0) (63,16)         = 0
  inCircle (65,0) (0,65) (-65,0) (63,16 - 2^-49) = 1

Segment hits:
  (0,0)-(4,4) with (0,4)-(4,0): point (2.00, 2.00)
  (0,0)-(4,0) with (1,0)-(6,0): overlap (1.00, 0.00) .. (4.00, 0.00)
  (0,0)-(4,0) with (4,0)-(6,3): point (4.00, 0.00)
  (0,0)-(4,0) with (5,0)-(6,0): no hit

Fast exact Delaunay and the tools on its triangle list:
  delaunayFast gives the same 16 triangles = true
  isDelaunayTriangulation = true   with one triangle removed = false
  edges = 27   of them on the hull = 6
  circumcircle of [0, 1, 8]: centre (4.00, -2.00)  radius 4.47

===============================================================
```

### Poly/ML note

CI builds Poly/ML 5.9.2 from source rather than using the Ubuntu package
(Poly/ML 5.7.1), whose X86 code generator crashes (`asGenReg raised while
compiling`) on heavy real-arithmetic code. See `.github/workflows/ci.yml`.

The renderer rounds with `floor (x + 0.5)` rather than `Real.round`, because
`Real.round`'s round-half-to-even tie handling differs between the two
compilers; `floor (x + 0.5)` keeps the ASCII asset byte-identical.

Poly/ML 5.9.2 on ARM has the same weakness under another name (`asFPReg raised
while compiling`) when too much real arithmetic is inlined into one function.
The in-circle filter in `src/geom2d.sml` is written around it and says so in a
comment: it adds its three terms in a recursive function, which is never
inlined. On ARM, `geom2d.sml` compiles with `PolyML.Compiler.maxInlineSize`
anywhere from 40 to 5,000 in the values tried (the default is 80).

## Related libraries

`sml-geom2d` builds hulls, triangulations and clipped polygons. Neighbouring
repositories go further in one direction or overlap with it:

- [`sml-clipper`](https://github.com/sjqtentacles/sml-clipper): polygon
  area/centroid/bbox, point-in-polygon, convex hull and Sutherland-Hodgman
  convex intersection, all of which this library has too, on plain
  `real * real` points; and a `union` that is the convex hull of both polygons,
  so it covers too much when the union is not convex.
- [`sml-voronoi`](https://github.com/sjqtentacles/sml-voronoi): Voronoi
  diagrams by half-plane intersection.
- [`sml-collision`](https://github.com/sjqtentacles/sml-collision): AABB,
  circle and SAT convex polygon collision detection.
- [`sml-spatialjoin`](https://github.com/sjqtentacles/sml-spatialjoin):
  point-in-polygon testing and point-to-polygon joins in bulk.
- [`sml-kdtree`](https://github.com/sjqtentacles/sml-kdtree): nearest-neighbour,
  k-NN, box and radius queries.

## License

MIT — see [LICENSE](LICENSE).

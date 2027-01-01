(* test_pins.sml -- exact answers where the older suites only checked a bound.

   Each value here was worked out by hand: the clipped ring and its area, the
   six triangles of the general-position set (the only triangulation with all
   circumcircles empty), the rendered grids character by character, hull
   vertex order, and the boundary cases of point-in-polygon. *)

structure PinTests =
struct
  open Support

  fun poly xs = map p xs
  fun showPts ps = String.concatWith " " (map (pointToStringFix 1) ps)
  fun showTris tris =
    String.concatWith " "
      (map (fn (a, b, c) => "(" ^ Int.toString a ^ "," ^ Int.toString b ^ ","
                            ^ Int.toString c ^ ")") tris)
  fun region Inside = "in" | region Outside = "out" | region OnBoundary = "on"

  fun run () =
    let
      val () = Harness.section "pinned: triangle clipped by square"
      val tri = poly [(0.0, 0.0), (2.0, 0.0), (1.0, 2.0)]
      val box = poly [(0.0, 0.0), (1.0, 0.0), (1.0, 1.0), (0.0, 1.0)]
      val rt = clipPolygon { subject = tri, clip = box }
      val () = Harness.checkInt "exactly four vertices" (4, length rt)
      (* the triangle's left side meets the top of the box at (0.5, 1) *)
      val () = Harness.checkString "the ring" ("(0.5, 1.0) (0.0, 0.0) (1.0, 0.0) (1.0, 1.0)", showPts rt)
      val () = checkApprox "area 0.75" (0.75, area rt)

      val () = Harness.section "pinned: Delaunay in general position"
      val gp = poly [(0.0, 0.0), (5.0, 0.0), (5.0, 4.0), (0.0, 4.0), (2.0, 1.0), (3.0, 3.0)]
      val () = Harness.checkString "the six triples"
                 ("(0,1,4) (0,3,4) (1,2,5) (1,4,5) (2,3,5) (3,4,5)", showTris (delaunay gp))

      val () = Harness.section "pinned: renderHull"
      val grid = List.concat (List.tabulate (3, fn r => List.tabulate (5, fn c => p (real c, real r))))
      val () = Harness.checkString "5 x 3 grid of points in a 5 x 3 picture"
                 ("+-----+\n|#ooo#|\n|ooooo|\n|#ooo#|\n+-----+\n",
                  renderHull { points = grid, cols = 5, rows = 3 })
      val () = Harness.checkString "a single point sits in the top left cell"
                 ("+----+\n|#...|\n|....|\n+----+\n",
                  renderHull { points = [p (3.0, 4.0)], cols = 4, rows = 2 })
      val () = Harness.checkString "no columns" ("", renderHull { points = grid, cols = 0, rows = 3 })
      val () = Harness.checkString "no rows" ("", renderHull { points = grid, cols = 5, rows = 0 })
      val () = Harness.checkString "negative size" ("", renderHull { points = grid, cols = ~2, rows = 3 })
      val () = Harness.checkString "no points" ("", renderHull { points = [], cols = 5, rows = 3 })
      val () = Harness.checkString "a triangle with its edges drawn"
                 ("+-----+\n|..#..|\n|.*.*.|\n|#***#|\n+-----+\n",
                  renderHull { points = poly [(0.0, 0.0), (4.0, 0.0), (2.0, 2.0)], cols = 5, rows = 3 })

      val () = Harness.section "pinned: hull vertex order"
      val () = Harness.checkString "two points come back sorted" ("(0.0, 0.0) (2.0, 2.0)",
                 showPts (convexHull (poly [(2.0, 2.0), (0.0, 0.0)])))
      val () = Harness.checkString "three collinear points: the two ends" ("(0.0, 0.0) (2.0, 2.0)",
                 showPts (convexHull (poly [(2.0, 2.0), (0.0, 0.0), (1.0, 1.0)])))
      val () = Harness.checkString "unsorted input with repeats"
                 ("(0.0, 0.0) (1.0, 0.0) (1.0, 1.0) (0.0, 1.0)",
                  showPts (convexHull (poly [(1.0, 1.0), (0.0, 0.0), (1.0, 1.0), (1.0, 0.0),
                                             (0.0, 0.0), (0.0, 1.0), (1.0, 0.0)])))
      val () = Harness.checkString "one point repeated" ("(3.0, 3.0)",
                 showPts (convexHull (poly [(3.0, 3.0), (3.0, 3.0), (3.0, 3.0)])))
      val () = Harness.checkString "start is the lowest of the leftmost points"
                 ("(-1.0, -2.0) (4.0, 0.0) (-1.0, 5.0)",
                  showPts (convexHull (poly [(~1.0, 5.0), (4.0, 0.0), (~1.0, ~2.0), (~1.0, 1.0), (0.0, 1.0)])))

      val () = Harness.section "pinned: pointInPolygon on boundaries"
      val diamond = poly [(0.0, 0.0), (2.0, ~1.0), (4.0, 0.0), (2.0, 1.0)]
      fun at ring q = region (pointInPolygon ring (p q))
      val () = Harness.checkString "level with two vertices: left, between, right"
                 ("out in out", String.concatWith " " (map (at diamond) [(~1.0, 0.0), (1.0, 0.0), (5.0, 0.0)]))
      val () = Harness.checkString "level with the top vertex only" ("out on out",
                 String.concatWith " " (map (at diamond) [(0.0, 1.0), (2.0, 1.0), (3.0, 1.0)]))
      val ell = poly [(0.0, 0.0), (2.0, 0.0), (2.0, 1.0), (1.0, 1.0), (1.0, 2.0), (0.0, 2.0)]
      val () = Harness.checkString "L shape: inner corner and the two edges at it" ("on on on",
                 String.concatWith " " (map (at ell) [(1.0, 1.0), (1.5, 1.0), (1.0, 1.5)]))
      val () = Harness.checkString "L shape: notch, arm, left edge, beyond both sides"
                 ("out in on out out", String.concatWith " "
                    (map (at ell) [(1.5, 1.5), (0.5, 1.5), (0.0, 1.0), (~0.5, 1.0), (2.5, 1.0)]))
      val () = Harness.checkString "L shape: level with the inner corner, inside" ("in", at ell (0.5, 1.0))
      val () = Harness.checkString "a two-vertex ring contains nothing, not even its own points"
                 ("out out", String.concatWith " "
                    (map (at (poly [(0.0, 0.0), (2.0, 0.0)])) [(1.0, 0.0), (0.0, 0.0)]))
      val () = Harness.checkString "the empty ring" ("out", at [] (0.0, 0.0))

      val () = Harness.section "pinned: clipPolygon with little to clip"
      val () = Harness.checkInt "empty subject" (0, length (clipPolygon { subject = [], clip = box }))
      val () = Harness.checkString "a clip of two vertices returns the subject"
                 (showPts tri, showPts (clipPolygon { subject = tri, clip = poly [(0.0, 0.0), (1.0, 0.0)] }))
      val () = Harness.checkString "an empty clip returns the subject"
                 (showPts tri, showPts (clipPolygon { subject = tri, clip = [] }))
      val () = Harness.checkInt "a clockwise clip gives nothing"
                 (0, length (clipPolygon { subject = tri, clip = List.rev box }))
    in
      ()
    end
end

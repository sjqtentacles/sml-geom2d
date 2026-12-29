(* test_polygon.sml -- signed area, area, centroid, point-in-polygon.

   Closed-form references:
     unit square area = 1, signed area = +1 (CCW) / -1 (CW)
     right triangle (0,0),(4,0),(0,3) area = 6
     unit square centroid = (0.5, 0.5); triangle (0,0),(6,0),(0,6) centroid (2,2) *)

structure PolygonTests =
struct
  open Support

  val unitSq = [p (0.0, 0.0), p (1.0, 0.0), p (1.0, 1.0), p (0.0, 1.0)]
  val unitSqCW = [p (0.0, 0.0), p (0.0, 1.0), p (1.0, 1.0), p (1.0, 0.0)]
  val tri = [p (0.0, 0.0), p (4.0, 0.0), p (0.0, 3.0)]

  fun run () =
    let
      val () = Harness.section "signed area / area"
      val () = checkApprox "signedArea unit square (CCW) = 1" (1.0, signedArea unitSq)
      val () = checkApprox "signedArea unit square (CW) = -1" (~1.0, signedArea unitSqCW)
      val () = checkApprox "area unit square = 1" (1.0, area unitSq)
      val () = checkApprox "area triangle = 6" (6.0, area tri)
      val () = checkApprox "area 3x5 rect = 15"
                 (15.0, area [p (0.0, 0.0), p (3.0, 0.0), p (3.0, 5.0), p (0.0, 5.0)])

      val () = Harness.section "centroid"
      val () = checkPoint "centroid unit square = (0.5,0.5)" ((0.5, 0.5), centroid unitSq)
      val () = checkPoint "centroid triangle = (2,2)"
                 ((2.0, 2.0), centroid [p (0.0, 0.0), p (6.0, 0.0), p (0.0, 6.0)])
      val () = Harness.checkRaises "centroid [] raises" (fn () => centroid [])

      val () = Harness.section "point in polygon"
      val () = Harness.check "centre is Inside" (pointInPolygon unitSq (p (0.5, 0.5)) = Inside)
      val () = Harness.check "far point is Outside" (pointInPolygon unitSq (p (2.0, 2.0)) = Outside)
      val () = Harness.check "negative point is Outside" (pointInPolygon unitSq (p (~1.0, 0.5)) = Outside)
      val () = Harness.check "corner is OnBoundary" (pointInPolygon unitSq (p (0.0, 0.0)) = OnBoundary)
      val () = Harness.check "edge midpoint is OnBoundary" (pointInPolygon unitSq (p (0.5, 0.0)) = OnBoundary)
      val () = Harness.checkBool "containsPoint centre" (true, containsPoint unitSq (p (0.5, 0.5)))
      val () = Harness.checkBool "containsPoint boundary" (true, containsPoint unitSq (p (1.0, 0.5)))
      val () = Harness.checkBool "containsPoint outside" (false, containsPoint unitSq (p (5.0, 5.0)))

      (* non-convex "L" polygon point tests (avoiding vertex y-levels) *)
      val lshape = [p (0.0, 0.0), p (4.0, 0.0), p (4.0, 1.0),
                    p (1.0, 1.0), p (1.0, 4.0), p (0.0, 4.0)]
      val () = Harness.check "concave: vertical bar Inside"
                 (pointInPolygon lshape (p (0.5, 2.0)) = Inside)
      val () = Harness.check "concave: horizontal bar Inside"
                 (pointInPolygon lshape (p (3.0, 0.5)) = Inside)
      val () = Harness.check "concave: missing corner Outside"
                 (pointInPolygon lshape (p (3.0, 3.0)) = Outside)

      val () = Harness.section "area and centroid far from the origin"
      fun at (ox, oy) = map (fn (x, y) => p (ox + x, oy + y))
      val square = [(0.0, 0.0), (1.0, 0.0), (1.0, 1.0), (0.0, 1.0)]
      val () = checkApprox "signedArea of a unit square at 1e8 = 1"
                 (1.0, signedArea (at (1E8, 1E8) square))
      val () = checkApprox "signedArea (CW) at 1e6 = -1"
                 (~1.0, signedArea (rev (at (1E6, ~1E6) square)))
      val () = checkPoint "centroid of a unit square at 1e8"
                 ((100000000.5, 100000000.5), centroid (at (1E8, 1E8) square))
      val () = checkPoint "centroid of a small triangle at 1e6"
                 ((1000000.1, 1000000.1),
                  centroid (at (1E6, 1E6) [(0.0, 0.0), (0.3, 0.0), (0.0, 0.3)]))

      val () = Harness.section "centroid of small and of degenerate polygons"
      val c = centroid [p (0.0, 0.0), p (5E~6, 0.0), p (1E~5, 0.0),
                        p (1E~5, 1E~5), p (0.0, 1E~5)]
      val () = Harness.check "1e-5 square with an extra edge vertex"
                 (approxTol 1E~14 (5E~6, px c) andalso approxTol 1E~14 (5E~6, py c))
      val () = checkPoint "collinear ring: vertex average"
                 ((1.0, 3.0), centroid [p (0.0, 0.0), p (1.0, 3.0), p (2.0, 6.0)])
      val () = checkPoint "single vertex" ((3.0, 4.0), centroid [p (3.0, 4.0)])

      val () = Harness.section "point in polygon at several scales"
      val () = List.app
        (fn (name, s) =>
           let val sq = map (fn (x, y) => p (x * s, y * s)) square
               fun reg (x, y) = pointInPolygon sq (p (x * s, y * s))
           in
             Harness.check ("just inside an edge is Inside, scale " ^ name)
               (reg (0.5, 0.001) = Inside);
             Harness.check ("just outside an edge is Outside, scale " ^ name)
               (reg (0.5, ~0.001) = Outside);
             Harness.check ("edge point is OnBoundary, scale " ^ name)
               (reg (1.0, 0.3) = OnBoundary)
           end)
        [("1e-6", 1E~6), ("1", 1.0), ("1e6", 1E6)]
    in
      ()
    end
end

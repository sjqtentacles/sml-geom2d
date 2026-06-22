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
    in
      ()
    end
end

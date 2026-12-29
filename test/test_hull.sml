(* test_hull.sml -- Andrew's monotone-chain convex hull.

   The hull is returned counter-clockwise starting at the lexicographically
   smallest vertex, with collinear edge points dropped, so the order is
   canonical and pinned exactly. *)

structure HullTests =
struct
  open Support

  (* A 2x2 box plus collinear edge points and interior points. *)
  val pts =
    [p (0.0, 0.0), p (1.0, 0.0), p (2.0, 0.0), p (2.0, 2.0),
     p (0.0, 2.0), p (1.0, 1.0), p (0.0, 1.0), p (2.0, 1.0)]

  (* Expected canonical hull: CCW box, collinear midpoints removed. *)
  val expected = [(0.0, 0.0), (2.0, 0.0), (2.0, 2.0), (0.0, 2.0)]

  fun run () =
    let
      val () = Harness.section "convex hull (canonical order)"
      val h = convexHull pts
      val () = Harness.checkInt "hull has 4 vertices" (4, length h)
      val () = checkPoints "hull vertices in canonical CCW order" (expected, h)

      val () = Harness.section "convex hull (triangle + interior)"
      val t =
        convexHull [p (0.0, 0.0), p (4.0, 0.0), p (2.0, 3.0), p (2.0, 1.0)]
      val () = Harness.checkInt "triangle hull = 3 vertices" (3, length t)
      val () = checkPoints "triangle hull canonical"
                 ([(0.0, 0.0), (4.0, 0.0), (2.0, 3.0)], t)

      val () = Harness.section "convex hull (already convex pentagon)"
      val pent =
        [p (0.0, 0.0), p (2.0, 0.0), p (3.0, 2.0), p (1.0, 3.0), p (~1.0, 2.0)]
      val ph = convexHull pent
      val () = Harness.checkInt "pentagon hull = 5 vertices" (5, length ph)
      val () = checkApprox "hull area = polygon area" (area pent, area ph)

      val () = Harness.section "convex hull (degenerate inputs)"
      val () = Harness.checkInt "single point hull = 1" (1, length (convexHull [p (3.0, 3.0)]))
      val () = Harness.checkInt "two points hull = 2"
                 (2, length (convexHull [p (0.0, 0.0), p (1.0, 1.0)]))
      val () = Harness.checkInt "duplicate points collapse"
                 (1, length (convexHull [p (1.0, 1.0), p (1.0, 1.0), p (1.0, 1.0)]))

      val () = Harness.section "convex hull at several scales"
      val () = List.app
        (fn (name, s) =>
           let
             fun q (x, y) = p (x * s, y * s)
             (* a unit square, then eight points along y = 0.3 x and an apex *)
             val sq = convexHull (map q [(0.0, 0.0), (1.0, 0.0), (1.0, 1.0), (0.0, 1.0)])
             val line = List.tabulate (8, fn i => (real i / 7.0, 0.3 * (real i / 7.0)))
             val tri = convexHull (map q ((0.0, 2.0) :: line))
           in
             Harness.checkInt ("square keeps 4 vertices, scale " ^ name) (4, length sq);
             Harness.checkInt ("collinear edge points dropped, scale " ^ name) (3, length tri)
           end)
        [("1e-200", 1E~200), ("1e-6", 1E~6), ("1", 1.0), ("1e6", 1E6), ("1e200", 1E200)]

      val () = Harness.section "convex hull (non-finite input)"
      fun raisesNonFinite f = (ignore (f ()); false) handle NonFinite => true | _ => false
      val nan = 0.0 / 0.0
      val inf = 1.0 / 0.0
      val () = Harness.check "NaN raises NonFinite"
                 (raisesNonFinite (fn () => convexHull [p (nan, 0.0), p (0.0, 0.0)]))
      val () = Harness.check "infinity raises NonFinite"
                 (raisesNonFinite (fn () => convexHull [p (0.0, inf), p (0.0, 0.0)]))
    in
      ()
    end
end

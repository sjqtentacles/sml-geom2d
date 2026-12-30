(* test_delaunay.sml -- Bowyer-Watson Delaunay triangulation.

   We pin the combinatorial facts (triangle counts, index validity) exactly and
   assert the defining empty-circumcircle property via `isDelaunay`. For a
   convex point set with all points on the hull the count is n-2; the square is
   cocircular so we pin the count (2) and the Delaunay property rather than a
   particular diagonal. Triangle area sums are checked against the hull area. *)

structure DelaunayTests =
struct
  open Support

  val square = [p (0.0, 0.0), p (1.0, 0.0), p (1.0, 1.0), p (0.0, 1.0)]

  fun triArea (a, b, c) = area [a, b, c]

  fun trianglesAreaSum (pts, tris) =
    let
      val v = Vector.fromList pts
      fun get i = Vector.sub (v, i)
    in
      foldl (fn ((a, b, c), acc) => acc + triArea (get a, get b, get c)) 0.0 tris
    end

  fun validIndices (n, tris) =
    List.all (fn (a, b, c) =>
      a >= 0 andalso b >= 0 andalso c >= 0
      andalso a < n andalso b < n andalso c < n
      andalso a <> b andalso b <> c andalso a <> c) tris

  fun run () =
    let
      val () = Harness.section "Delaunay of a unit square"
      val t = delaunay square
      val () = Harness.checkInt "square -> 2 triangles" (2, length t)
      val () = Harness.checkBool "square indices valid" (true, validIndices (4, t))
      val () = Harness.checkBool "square triangulation is Delaunay" (true, isDelaunay square)
      val () = checkApprox "triangle areas sum to 1" (1.0, trianglesAreaSum (square, t))

      val () = Harness.section "Delaunay of square + centre"
      val sq5 = square @ [p (0.5, 0.5)]
      val t5 = delaunay sq5
      val () = Harness.checkInt "square+centre -> 4 triangles" (4, length t5)
      val () = Harness.checkBool "square+centre indices valid" (true, validIndices (5, t5))
      val () = Harness.checkBool "square+centre is Delaunay" (true, isDelaunay sq5)
      val () = checkApprox "areas sum to 1" (1.0, trianglesAreaSum (sq5, t5))

      val () = Harness.section "Delaunay (general position)"
      val gp =
        [p (0.0, 0.0), p (5.0, 0.0), p (5.0, 4.0), p (0.0, 4.0),
         p (2.0, 1.0), p (3.0, 3.0)]
      val tg = delaunay gp
      val () = Harness.checkBool "general indices valid" (true, validIndices (6, tg))
      val () = Harness.checkBool "general triangulation is Delaunay" (true, isDelaunay gp)
      val () = checkApprox "areas sum to hull area (20)"
                 (20.0, trianglesAreaSum (gp, tg))
      (* canonical order: the triple list is sorted ascending, so it is
         identical across runs and compilers. *)
      val () =
        let
          fun le ((a1, b1, c1), (a2, b2, c2)) =
            a1 < a2 orelse (a1 = a2 andalso (b1 < b2 orelse (b1 = b2 andalso c1 <= c2)))
          fun sorted [] = true
            | sorted [_] = true
            | sorted (x :: (rest as y :: _)) = le (x, y) andalso sorted rest
        in Harness.checkBool "triangles in canonical sorted order" (true, sorted tg) end

      val () = Harness.section "Delaunay (degenerate)"
      val () = Harness.checkInt "collinear points -> 0 triangles"
                 (0, length (delaunay [p (0.0, 0.0), p (1.0, 0.0), p (2.0, 0.0), p (3.0, 0.0)]))
      val () = Harness.checkInt "fewer than 3 points -> 0 triangles"
                 (0, length (delaunay [p (0.0, 0.0), p (1.0, 1.0)]))

      val () = Harness.section "Delaunay covers the hull"
      (* n points, all used, h of them on the hull: 2n - 2 - h triangles *)
      fun covers (name, pts, h) =
        let
          val t = delaunay pts
          val hullArea = area (convexHull pts)
        in
          Harness.checkInt (name ^ ": 2n - 2 - h triangles")
            (2 * length pts - 2 - h, length t);
          Harness.check (name ^ ": areas sum to the hull area")
            (Real.abs (trianglesAreaSum (pts, t) - hullArea) <= 1E~9 * hullArea);
          Harness.checkBool (name ^ ": is Delaunay") (true, isDelaunay pts)
        end
      val four = [p (7.0, 4.0), p (10.0, 5.0), p (0.0, 2.0), p (6.0, 1.0)]
      val () = Harness.check "four points give all three triangles"
                 (delaunay four = [(0, 1, 2), (0, 1, 3), (0, 2, 3)])
      val () = covers ("four points", four, 3)
      (* reproducible scatter in the unit square; integer-valued reals only *)
      val seed = ref 12345.0
      fun rnd () =
        let val x = !seed * 16807.0
            val r = x - 2147483647.0 * real (Real.floor (x / 2147483647.0))
        in seed := r; real (Real.floor (r / 2048.0)) / 1048576.0 end
      val scatter = List.tabulate (100, fn _ => let val x = rnd () in (x, rnd ()) end)
      fun placed (s, off) = map (fn (x, y) => p (off + x * s, off + y * s)) scatter
      val h = length (convexHull (placed (1.0, 0.0)))
      val () = covers ("100 points", placed (1.0, 0.0), h)
      val () = covers ("100 points, scale 1e-6", placed (1E~6, 0.0), h)
      val () = covers ("100 points, scale 1e6", placed (1E6, 0.0), h)
      val () = covers ("100 points, offset 1e6", placed (1.0, 1E6), h)
      val () = Harness.check "scale 2^-300 gives the same triangles"
                 (delaunay (placed (1.0, 0.0))
                  = delaunay (placed (Real.fromManExp {man = 1.0, exp = ~300}, 0.0)))
      val () = Harness.check "scaling does not change the triangles"
                 (delaunay (placed (1.0, 0.0)) = delaunay (placed (1048576.0, 0.0)))
      val tiny = map (fn (x, y) => p (x, y))
                   [(0.0, 0.0), (1E~3, 0.0), (1E~3, 1E~3), (0.0, 1E~3), (5E~4, 5E~4)]
      val () = Harness.check "1e-3 square + centre uses the centre"
                 (delaunay tiny = [(0, 1, 4), (0, 3, 4), (1, 2, 4), (2, 3, 4)])

      val () = Harness.section "Delaunay (collinear runs and duplicates)"
      val grid = List.concat (List.tabulate (4, fn i =>
                   List.tabulate (4, fn j => (real i, real j))))
      (* the same grid turned by the angle of a 3-4-5 triangle: its edges are
         straight only up to rounding *)
      val turned = map (fn (x, y) => p (0.6 * x - 0.8 * y, 0.8 * x + 0.6 * y)) grid
      val () = covers ("4 x 4 grid", map p grid, 12)
      val () = covers ("turned 4 x 4 grid", turned, 12)
      val () = Harness.checkInt "nearly collinear points -> 0 triangles"
                 (0, length (delaunay [p (0.1, 0.3), p (0.2, 0.6), p (0.3, 0.9), p (0.7, 2.1)]))
      val () = Harness.check "duplicates keep the first index"
                 (delaunay (four @ four) = delaunay four)

      val () = Harness.section "Delaunay (points at the tolerance)"
      (* coordinates are n / 2^33, close to a line y = 2^20 *)
      fun q (x, y) = p (Real.fromLargeInt x / 8589934592.0,
                        Real.fromLargeInt y / 8589934592.0)
      (* point 2 is a hull vertex off the line by a few roundings *)
      val () = Harness.check "a point barely off the line is not dropped"
                 (delaunay (map q
                    [(8589940671342987, 8589934592000032), (8589939229350770, 8589934592000062),
                     (8589937138968825, 8589934592000034), (8589940775088343, 8589934592000003),
                     (8589937396727789, 8589934592000034), (8589943012504248, 8589934592000071),
                     (8589939600500274, 8589934592000079)])
                  = [(0, 3, 5), (0, 3, 6), (0, 5, 6), (1, 3, 4), (1, 3, 6), (2, 3, 4)])
      val () = Harness.check "a borderline triangle is collinear on every compiler"
                 (null (delaunay (map q
                    [(8589942266351020, 8589934592000045), (8589934769082784, 8589934592000037),
                     (8589939014771510, 8589934592000035)])))
      val () = Harness.check "scale 2^600 gives the same triangles"
                 (delaunay (placed (1.0, 0.0))
                  = delaunay (placed (Real.fromManExp {man = 1.0, exp = 600}, 0.0)))
      val () = Harness.check "NaN raises NonFinite"
                 ((ignore (delaunay (p (0.0 / 0.0, 0.0) :: four)); false)
                  handle NonFinite => true | _ => false)
    in
      ()
    end
end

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
    in
      ()
    end
end

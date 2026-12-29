(* test_clip.sml -- Sutherland-Hodgman clipping.

   Clipping the unit square by the half-plane x <= 0.5 yields the known
   rectangle (0,0),(0.5,0),(0.5,1),(0,1); clipping by a smaller centred square
   yields that square (area 0.25). Vertex counts and areas are pinned. *)

structure ClipTests =
struct
  open Support

  val unitSq = [p (0.0, 0.0), p (1.0, 0.0), p (1.0, 1.0), p (0.0, 1.0)]

  fun run () =
    let
      val () = Harness.section "half-plane clip"
      (* directed line (0.5,0)->(0.5,1); LEFT side is x <= 0.5 *)
      val clipped = clipHalfPlane (p (0.5, 0.0), p (0.5, 1.0)) unitSq
      val () = Harness.checkInt "half-plane clip -> 4 vertices" (4, length clipped)
      val () = checkPoints "half-plane clip vertices"
                 ([(0.0, 0.0), (0.5, 0.0), (0.5, 1.0), (0.0, 1.0)], clipped)
      val () = checkApprox "half-plane clip area = 0.5" (0.5, area clipped)

      val () = Harness.section "half-plane clip (no cut / full cut)"
      (* line far to the right: whole square is on the left -> unchanged area *)
      val keepAll = clipHalfPlane (p (5.0, 0.0), p (5.0, 1.0)) unitSq
      val () = checkApprox "clip keeps full square" (1.0, area keepAll)
      (* vertical line at x=-5 directed upward: LEFT side is x < -5, so the
         whole square (x in [0,1]) is clipped away -> empty *)
      val cutAll = clipHalfPlane (p (~5.0, 0.0), p (~5.0, 1.0)) unitSq
      val () = Harness.checkInt "clip removes everything" (0, length cutAll)

      val () = Harness.section "convex polygon clip"
      val inner =
        [p (0.25, 0.25), p (0.75, 0.25), p (0.75, 0.75), p (0.25, 0.75)]
      val r = clipPolygon { subject = unitSq, clip = inner }
      val () = Harness.checkInt "square clipped by inner -> 4 vertices" (4, length r)
      val () = checkApprox "clip area = 0.25" (0.25, area r)
      val () = Harness.checkBool "centre still inside clip"
                 (true, containsPoint r (p (0.5, 0.5)))

      val () = Harness.section "convex polygon clip (subject inside clip)"
      val big = [p (~1.0, ~1.0), p (2.0, ~1.0), p (2.0, 2.0), p (~1.0, 2.0)]
      val r2 = clipPolygon { subject = unitSq, clip = big }
      val () = checkApprox "subject within clip preserved (area 1)" (1.0, area r2)

      val () = Harness.section "triangle clipped by square"
      val tri = [p (0.0, 0.0), p (2.0, 0.0), p (1.0, 2.0)]
      val box = [p (0.0, 0.0), p (1.0, 0.0), p (1.0, 1.0), p (0.0, 1.0)]
      val rt = clipPolygon { subject = tri, clip = box }
      val () = Harness.checkBool "triangle-in-box clip non-empty" (true, length rt >= 3)
      val () = Harness.checkBool "clip area within box area"
                 (true, area rt <= 1.0 + eps andalso area rt > 0.0)

      val () = Harness.section "clip line through a vertex"
      val l1 = (p (1.0, 0.0), p (1.0, 1.0))      (* keeps x <= 1 *)
      val () = checkPoints "vertex on the line appears once"
                 ([(0.0, 0.0), (1.0, 0.0), (1.0, 1.0)],
                  clipHalfPlane l1 [p (0.0, 0.0), p (2.0, 0.0), p (1.0, 1.0)])
      val () = checkPoints "diagonal cut through two vertices"
                 ([(0.0, 0.0), (1.0, 1.0), (0.0, 1.0)],
                  clipHalfPlane (p (0.0, 0.0), p (1.0, 1.0)) unitSq)
      val () = Harness.checkInt "touching along an edge from outside -> empty"
                 (0, length (clipHalfPlane (p (0.0, 0.0), p (0.0, 1.0)) unitSq))
      val () = Harness.checkInt "touching at a vertex from outside -> empty"
                 (0, length (clipHalfPlane (p (0.0, 0.0), p (~1.0, 1.0))
                               (map (fn (x, y) => p (x, y)) [(0.0, 0.0), (1.0, 0.0), (1.0, 1.0)])))
      val () = checkPoints "touching along an edge from inside keeps all"
                 ([(0.0, 0.0), (1.0, 0.0), (1.0, 1.0), (0.0, 1.0)], clipHalfPlane l1 unitSq)
      val () = Harness.checkInt "polygon clipped by itself keeps its vertices"
                 (4, length (clipPolygon { subject = unitSq, clip = unitSq }))
      val () = Harness.checkInt "repeated clip vertex is harmless"
                 (4, length (clipPolygon { subject = unitSq, clip = inner @ [hd inner] }))
      val tinySq = map (fn (x, y) => p (x, y))
                     [(0.0, 0.0), (1E~6, 0.0), (1E~6, 1E~6), (0.0, 1E~6)]
      val half = clipHalfPlane (p (5E~7, 0.0), p (5E~7, 1E~6)) tinySq
      val () = Harness.check "1e-6 square is cut in half"
                 (approxTol 1E~21 (5E~13, area half))
      fun raisesNonFinite f = (ignore (f ()); false) handle NonFinite => true | _ => false
      val bad = [p (0.0, 0.0), p (1.0, 0.0), p (0.0 / 0.0, 1.0)]
      val () = Harness.check "NaN subject raises NonFinite"
                 (raisesNonFinite (fn () => clipPolygon { subject = bad, clip = unitSq }))
      val () = Harness.check "NaN clip raises NonFinite"
                 (raisesNonFinite (fn () => clipPolygon { subject = unitSq, clip = bad }))
    in
      ()
    end
end

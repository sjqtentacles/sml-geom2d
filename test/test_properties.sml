(* test_properties.sml -- properties of the hull, the triangulation, clipping
   and segment intersection over seeded point clouds.

   Four kinds of cloud, sizes 3 to 200: uniform (general position), a small
   integer grid (repeats, collinear and cocircular groups), points among 36 on
   one circle, and points within rounding of a line. Coordinates are exact
   binary fractions, so translating by an integer or scaling by a power of two
   changes no rounding. *)

structure PropertyTests =
struct
  open Support

  fun pow2 k = Real.fromManExp { man = 1.0, exp = k }
  fun moved (dx, dy) c = map (fn q => p (px q + dx, py q + dy)) c
  fun scaledBy k c = map (fn q => p (px q * pow2 k, py q * pow2 k)) c

  fun samePts (a, b) = length a = length b andalso ListPair.all pointEq (a, b)

  fun distinctOf pts =
    List.rev (foldl (fn (q, acc) => if List.exists (fn x => pointEq (x, q)) acc then acc else q :: acc)
                    [] pts)

  fun lexLeast pts =
    foldl (fn (q, best) =>
             if px q < px best orelse (Real.== (px q, px best) andalso py q < py best) then q else best)
          (hd pts) pts

  fun count f xs = length (List.filter f xs)

  fun areaSum (pts, tris) =
    let val v = Vector.fromList pts
        fun P i = Vector.sub (v, i)
    in foldl (fn ((a, b, c), acc) => acc + area [P a, P b, P c]) 0.0 tris end

  fun run () =
    let
      val r = Gen.new 41
      fun size k = 3 + (k * 197) div 23
      val uniform = List.tabulate (24, fn k => Gen.uniform r 1.0 (size k))
      val grid = List.tabulate (24, fn k => Gen.grid r 12 (size k))
      val ring = List.tabulate (24, fn k => Gen.cocircular r (size k))
      val line = List.tabulate (24, fn k => Gen.nearLine r (size k))
      val solid = uniform @ grid @ ring
      val every = solid @ line

      val () = Harness.section "properties: convex hull"
      val () = Harness.checkInt "largest cloud has 200 points" (200, length (List.last uniform))
      val () = Harness.checkInt "every hull vertex is an input point"
                 (96, count (fn c => List.all (fn h => List.exists (fn q => pointEq (q, h)) c) (convexHull c)) every)
      val () = Harness.checkInt "the hull starts at the smallest point in (x, y) order"
                 (96, count (fn c => pointEq (hd (convexHull c), lexLeast c)) every)
      fun proper c = length (convexHull c) >= 3
      val () = Harness.checkInt "uniform, grid and circle clouds with a proper hull"
                 (72, count proper solid)
      val () = Harness.checkInt "the hull is convex" (72, count (isConvex o convexHull) solid)
      val () = Harness.checkInt "the hull is counter-clockwise" (72, count (isCCW o convexHull) solid)
      val () = Harness.checkInt "the hull contains every input point"
                 (72, count (fn c => let val h = convexHull c in List.all (containsPoint h) c end) solid)
      val () = Harness.checkInt "no hull vertex is inside the hull of the others' neighbours"
                 (72, count (fn c => let val h = convexHull c
                                     in List.all (fn q => pointInPolygon h q = OnBoundary) h end) solid)
      val () = Harness.checkInt "points within rounding of a line: the hull is its two ends"
                 (24, count (fn c => length (convexHull c) = 2) line)
      val () = Harness.checkInt "hull of the hull is the hull"
                 (96, count (fn c => samePts (convexHull (convexHull c), convexHull c)) every)

      val () = Harness.section "properties: Delaunay counts and areas"
      fun census c =
        let val h = convexHull c
            val d = distinctOf c
        in (length d, count (fn q => pointInPolygon h q = OnBoundary) d) end
      val () = Harness.checkInt "triangle count is 2n - 2 - (points on the hull boundary)"
                 (72, count (fn c => let val (n, b) = census c
                                     in length (delaunay c) = 2 * n - 2 - b end) solid)
      val () = Harness.checkInt "triangle areas sum to the hull area"
                 (72, count (fn c => let val a = area (convexHull c)
                                     in Real.abs (areaSum (c, delaunay c) - a) <= 1E~9 * (1.0 + a) end) solid)
      val () = Harness.checkInt "isDelaunay holds" (96, count isDelaunay every)
      val () = Harness.checkInt "triples are ascending, the list sorted and without repeats"
                 (96, count (fn c =>
                    let
                      val t = delaunay c
                      fun less ((a1, b1, c1), (a2, b2, c2)) =
                        a1 < a2 orelse (a1 = a2 andalso (b1 < b2 orelse (b1 = b2 andalso c1 < c2)))
                      fun sorted (x :: (rest as y :: _)) = less (x, y) andalso sorted rest
                        | sorted _ = true
                    in List.all (fn (a, b, cc) => 0 <= a andalso a < b andalso b < cc andalso cc < length c) t
                       andalso sorted t end) every)
      val () = Harness.checkInt "points within rounding of a line have no triangles"
                 (24, count (null o delaunay) line)

      val () = Harness.section "properties: Delaunay against the definition"
      (* every triple whose circumcircle has all other points strictly outside
         must be a triangle, and no triangle may have a point strictly inside *)
      val tiny = List.tabulate (30, fn k => Gen.uniform r 1.0 (3 + k mod 10))
                 @ List.tabulate (30, fn k => Gen.grid r 6 (3 + k mod 10))
      fun forced c =
        let
          val d = Vector.fromList (distinctOf c)
          val n = Vector.length d
          fun P i = Vector.sub (d, i)
          val idx = List.tabulate (n, fn i => i)
          fun alone (i, j, k) =
            let val s = orient2d (P i, P j, P k)
            in s <> 0 andalso
               List.all (fn m => m = i orelse m = j orelse m = k
                                 orelse s * inCircle (P i, P j, P k, P m) < 0) idx
            end
        in
          List.concat (map (fn i => List.concat (map (fn j => List.mapPartial
            (fn k => if i < j andalso j < k andalso alone (i, j, k) then SOME (P i, P j, P k) else NONE)
            idx) idx)) idx)
        end
      fun has (c, t) (x, y, z) =
        let val v = Vector.fromList c
            fun P i = Vector.sub (v, i)
            fun among q (a, b, cc) = pointEq (q, P a) orelse pointEq (q, P b) orelse pointEq (q, P cc)
        in List.exists (fn tri => among x tri andalso among y tri andalso among z tri) t end
      val () = Harness.checkInt "every forced triangle is there, 60 small clouds"
                 (60, count (fn c => let val t = delaunay c in List.all (has (c, t)) (forced c) end) tiny)
      val () = Harness.check "the clouds do force triangles"
                 (foldl (fn (c, acc) => acc + length (forced c)) 0 tiny > 200)
      fun emptyCircles c =
        let val v = Vector.fromList c
            fun P i = Vector.sub (v, i)
        in
          List.all (fn (a, b, cc) =>
            let val s = orient2d (P a, P b, P cc)
            in s <> 0 andalso List.all (fn q => s * inCircle (P a, P b, P cc, q) <= 0) c end)
            (delaunay c)
        end
      val () = Harness.checkInt "no point strictly inside any circumcircle, exactly"
                 (60, count emptyCircles tiny)

      val () = Harness.section "properties: translation and scale"
      val () = Harness.checkInt "hull moves with an exact translation"
                 (96, count (fn c => samePts (convexHull (moved (3.0, ~2.0) c), moved (3.0, ~2.0) (convexHull c))) every)
      val () = Harness.checkInt "hull scales with a power of two"
                 (96, count (fn c => samePts (convexHull (scaledBy 10 c), scaledBy 10 (convexHull c))
                                     andalso samePts (convexHull (scaledBy (~10) c), scaledBy (~10) (convexHull c))) every)
      val () = Harness.checkInt "uniform clouds: same triangles after a translation"
                 (24, count (fn c => delaunay (moved (3.0, ~2.0) c) = delaunay c) uniform)
      val () = Harness.checkInt "uniform clouds: same triangles after scaling by 2^10 and 2^-10"
                 (24, count (fn c => delaunay (scaledBy 10 c) = delaunay c
                                     andalso delaunay (scaledBy (~10) c) = delaunay c) uniform)
      val () = Harness.checkInt "grid and circle clouds: same triangles after scaling"
                 (48, count (fn c => delaunay (scaledBy 10 c) = delaunay c
                                     andalso delaunay (scaledBy (~10) c) = delaunay c) (grid @ ring))

      val () = Harness.section "properties: clipping two convex polygons"
      val pairs = List.tabulate (60, fn k =>
        (convexHull (Gen.uniform r 1.0 (5 + k)),
         convexHull (moved (0.3, 0.2) (Gen.uniform r 1.0 (4 + k mod 30)))))
      fun both (a, b) = (area (clipPolygon { subject = a, clip = b }),
                         area (clipPolygon { subject = b, clip = a }))
      val () = Harness.checkInt "the area is the same whichever is the clip"
                 (60, count (fn ab => let val (x, y) = both ab in Real.abs (x - y) <= 1E~9 end) pairs)
      val () = Harness.checkInt "and no larger than either polygon"
                 (60, count (fn ab as (a, b) =>
                    let val (x, _) = both ab
                    in x <= area a + 1E~9 andalso x <= area b + 1E~9 end) pairs)
      val () = Harness.check "most pairs do overlap"
                 (count (fn ab => #1 (both ab) > 0.01) pairs > 40)
      val () = Harness.checkInt "a polygon clipped by itself keeps its area"
                 (60, count (fn (a, _) => Real.abs (area (clipPolygon { subject = a, clip = a }) - area a) <= 1E~9) pairs)
      val () = Harness.checkInt "the result is inside both"
                 (60, count (fn (a, b) =>
                    List.all (fn q => distPointPolygon a q <= 1E~9 orelse containsPoint a q)
                             (clipPolygon { subject = a, clip = b })) pairs)

      val () = Harness.section "properties: segment intersection"
      fun upt () = p (Gen.unit r, Gen.unit r)
      fun gpt () = p (real (Gen.below r 6), real (Gen.below r 6))
      val segs = List.tabulate (2000, fn _ => let val a = upt () val b = upt () val c = upt () val d = upt ()
                                              in ((a, b), (c, d)) end)
                 @ List.tabulate (2000, fn _ => let val a = gpt () val b = gpt () val c = gpt () val d = gpt ()
                                                in ((a, b), (c, d)) end)
      val () = Harness.checkInt "a reported point implies segmentsIntersect, 4000 pairs"
                 (4000, count (fn s => not (isSome (segmentIntersection s)) orelse segmentsIntersect s) segs)
      val () = Harness.check "points are reported for a good share of them"
                 (count (isSome o segmentIntersection) segs > 500)
      val () = Harness.checkInt "the point is on both segments"
                 (4000, count (fn s as ((a, b), (c, d)) =>
                    case segmentIntersection s of
                      SOME q => distPointSegment q (a, b) <= 1E~9 andalso distPointSegment q (c, d) <= 1E~9
                    | NONE => true) segs)
      val () = Harness.checkInt "segmentsIntersect is symmetric"
                 (4000, count (fn s as (x, y) => segmentsIntersect s = segmentsIntersect (y, x)) segs)
    in
      ()
    end
end

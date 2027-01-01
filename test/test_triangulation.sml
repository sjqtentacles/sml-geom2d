(* test_triangulation.sml -- circumcircles, `delaunayFast`, and the tools
   that work on a triangle list.

   `bruteValid` is the oracle: the definition of a Delaunay triangulation
   checked the slow way (every point against every circumcircle, every edge
   against every point), sharing nothing with `isDelaunayTriangulation` but
   the two exact predicates, which test_exact.sml checks on their own. *)

structure TriangulationTests =
struct
  open Support

  fun poly xs = map p xs
  fun showTris tris =
    String.concatWith " "
      (map (fn (a, b, c) => "(" ^ Int.toString a ^ "," ^ Int.toString b ^ ","
                            ^ Int.toString c ^ ")") tris)
  fun showPairs es =
    String.concatWith " "
      (map (fn (a, b) => "(" ^ Int.toString a ^ "," ^ Int.toString b ^ ")") es)

  fun raisesNonFinite f = (ignore (f ()); false) handle NonFinite => true | _ => false
  fun total f = (ignore (f ()); true) handle _ => false

  val nan = 0.0 / 0.0
  val inf = 1.0 / 0.0
  fun pow2 k = Real.fromManExp { man = 1.0, exp = k }

  val square = poly [(0.0, 0.0), (1.0, 0.0), (1.0, 1.0), (0.0, 1.0)]
  val gp = poly [(0.0, 0.0), (5.0, 0.0), (5.0, 4.0), (0.0, 4.0), (2.0, 1.0), (3.0, 3.0)]

  (* ---- the slow oracle ------------------------------------------------- *)

  fun bruteValid pts tris =
    let
      val v = Vector.fromList pts
      val n = Vector.length v
      fun P i = Vector.sub (v, i)
      val idx = List.tabulate (n, fn i => i)
      (* first index with the same coordinates *)
      fun rep i = valOf (List.find (fn j => pointEq (P j, P i)) idx)
      val distinct = List.filter (fn i => rep i = i) idx
      val inRange = List.all (fn (a, b, c) =>
        List.all (fn i => i >= 0 andalso i < n) [a, b, c]) tris
    in
      inRange andalso
      let
        val flat =
          case distinct of
            a :: b :: rest => List.all (fn c => orient2d (P a, P b, P c) = 0) rest
          | _ => true
        val ts = map (fn (a, b, c) => (rep a, rep b, rep c)) tris
        fun solid (a, b, c) = orient2d (P a, P b, P c) <> 0
        fun ccw (t as (a, b, c)) = if orient2d (P a, P b, P c) > 0 then t else (a, c, b)
      in
        if flat then null tris
        else
          List.all solid ts andalso
          let
            val ts = map ccw ts
            val edges = List.concat (map (fn (a, b, c) => [(a, b), (b, c), (c, a)]) ts)
            fun times e = length (List.filter (fn e' => e' = e) edges)
            fun emptyCircle (a, b, c) =
              List.all (fn i => inCircle (P a, P b, P c, P i) <= 0) distinct
            fun hullEdge (a, b) =
              List.all (fn i => orient2d (P a, P b, P i) >= 0) distinct
            (* a point strictly between a and b on a hull edge would have to
               be a vertex, which splits the edge *)
            fun unsplit (a, b) =
              List.all (fn i => i = a orelse i = b orelse orient2d (P a, P b, P i) <> 0
                                orelse not (Real.min (px (P a), px (P b)) <= px (P i)
                                            andalso px (P i) <= Real.max (px (P a), px (P b))
                                            andalso Real.min (py (P a), py (P b)) <= py (P i)
                                            andalso py (P i) <= Real.max (py (P a), py (P b))))
                       distinct
            val used = List.concat (map (fn (a, b, c) => [a, b, c]) ts)
            val hull = convexHull pts
            val sum = foldl (fn ((a, b, c), acc) => acc + area [P a, P b, P c]) 0.0 ts
          in
            List.all (fn e => times e = 1) edges
            andalso List.all (fn (a, b) => times (b, a) = 1 orelse (hullEdge (a, b) andalso unsplit (a, b))) edges
            andalso List.all emptyCircle ts
            andalso List.all (fn i => List.exists (fn j => j = i) used) distinct
            andalso Real.abs (sum - area hull) <= 1E~9 * (1.0 + area hull)
          end
      end
    end

  (* distinct points, and how many of them are on the hull boundary *)
  fun census pts =
    let
      val v = Vector.fromList pts
      val n = Vector.length v
      fun P i = Vector.sub (v, i)
      val idx = List.tabulate (n, fn i => i)
      val distinct =
        List.filter (fn i => not (List.exists (fn j => j < i andalso pointEq (P j, P i)) idx)) idx
      fun onHull i =
        List.exists (fn j => j <> i
                             andalso List.all (fn k => orient2d (P i, P j, P k) >= 0) distinct)
                    distinct
    in (length distinct, length (List.filter onHull distinct)) end

  (* Exchange the diagonal of the `which`-th pair of triangles that share an
     edge and whose four corners make a strictly convex quadrilateral; the
     list itself if there is no such pair. *)
  fun flip (pts, tris) which =
    let
      val v = Vector.fromList pts
      fun P i = Vector.sub (v, i)
      val numbered = ListPair.zip (List.tabulate (length tris, fn i => i), tris)
      fun corners (a, b, c) = [a, b, c]
      fun candidate ((i, s), (j, t)) =
        if i >= j then NONE
        else
          case (List.filter (fn x => List.exists (fn y => y = x) (corners t)) (corners s),
                List.filter (fn x => not (List.exists (fn y => y = x) (corners t))) (corners s),
                List.filter (fn x => not (List.exists (fn y => y = x) (corners s))) (corners t)) of
            ([u, w], [x], [y]) =>
              if orient2d (P x, P y, P u) * orient2d (P x, P y, P w) < 0
                 andalso orient2d (P u, P w, P x) * orient2d (P u, P w, P y) < 0
              then SOME (i, j, (x, y, u), (x, y, w))
              else NONE
          | _ => NONE
      val found =
        List.concat (map (fn s => List.mapPartial (fn t => candidate (s, t)) numbered) numbered)
    in
      case found of
        [] => tris
      | _ =>
          let val (i, j, t1, t2) = List.nth (found, which mod length found)
          in map (fn (k, t) => if k = i then t1 else if k = j then t2 else t) numbered end
    end

  fun run () =
    let
      val () = Harness.section "circumcenter and circumradius"
      fun cc (a, b, c) = circumcenter (p a, p b, p c)
      fun cr (a, b, c) = circumradius (p a, p b, p c)
      val () = checkPoint "right triangle: middle of the hypotenuse"
                 ((1.0, 1.0), valOf (cc ((0.0, 0.0), (2.0, 0.0), (0.0, 2.0))))
      val () = checkApprox "its radius" (Math.sqrt 2.0, valOf (cr ((0.0, 0.0), (2.0, 0.0), (0.0, 2.0))))
      val () = checkPoint "3-4-5 lattice points on the circle of radius 65"
                 ((0.0, 0.0), valOf (cc ((63.0, 16.0), (~25.0, 60.0), (33.0, ~56.0))))
      val () = checkApprox "radius 65" (65.0, valOf (cr ((63.0, 16.0), (~25.0, 60.0), (33.0, ~56.0))))
      val () = checkPoint "clockwise corners give the same centre"
                 ((1.0, 1.0), valOf (cc ((0.0, 0.0), (0.0, 2.0), (2.0, 0.0))))
      val () = Harness.check "far from the origin the centre keeps its digits"
                 (case cc ((1E6, 1E6), (1E6 + 2.0, 1E6), (1E6, 1E6 + 2.0)) of
                    SOME q => approxTol 1E~6 (1E6 + 1.0, px q) andalso approxTol 1E~6 (1E6 + 1.0, py q)
                  | NONE => false)
      val () = Harness.check "collinear corners have no circle"
                 (not (isSome (cc ((0.0, 0.0), (1.0, 1.0), (2.0, 2.0))))
                  andalso not (isSome (cr ((0.0, 0.0), (1.0, 1.0), (2.0, 2.0)))))
      val () = Harness.check "a repeated corner has no circle"
                 (not (isSome (cc ((0.0, 0.0), (0.0, 0.0), (2.0, 2.0)))))
      val () = Harness.check "NaN and infinity give NONE, no exception"
                 (not (isSome (cc ((nan, 0.0), (1.0, 0.0), (0.0, 1.0))))
                  andalso not (isSome (cr ((0.0, 0.0), (inf, 0.0), (0.0, 1.0))))
                  andalso not (isSome (cc ((0.0, 0.0), (1.0, 0.0), (0.0, ~inf)))))
      val () = Harness.check "a circle too large for a real gives NONE"
                 (not (isSome (cc ((0.0, 0.0), (1E300, 1E~300), (2E300, 0.0))))
                  andalso not (isSome (cr ((0.0, 0.0), (1E300, 1E~300), (2E300, 0.0))))
                  andalso not (isSome (cr ((~1E308, 0.0), (0.0, 1E~300), (1E308, 0.0)))))
      (* corners (0, 0), (k, 0), (0, k): centre (k/2, k/2), radius k / sqrt 2 *)
      fun near (e, a) = Real.abs (a - e) <= 1E~12 * e
      fun rightAt k =
        case (cc ((0.0, 0.0), (k, 0.0), (0.0, k)), cr ((0.0, 0.0), (k, 0.0), (0.0, k))) of
          (SOME q, SOME rad) =>
            near (0.5 * k, px q) andalso near (0.5 * k, py q) andalso near (k * Math.sqrt 0.5, rad)
        | _ => false
      val () = Harness.check "circles of every size"
                 (List.all rightAt [1E307, 1E200, 1E155, 1E103, 1E50, 1.0, 1E~50, 1E~107, 1E~108, 1E~130,
                                    1E~160, 1E~163, 1E~200, 1E~290])
      (* three corners one unit in the last place from a line: the centre is
         far off, and still right; (1, 1 + 2^-52) between (0, 0) and (2, 2) *)
      val () = Harness.check "a triangle as thin as they come"
                 (case cc ((0.0, 0.0), (1.0, 1.0 + pow2 (~52)), (2.0, 2.0)) of
                    SOME q => pointEq (q, p (pow2 52 + 1.0, 1.0 - pow2 52))
                  | NONE => false)
      val r = Gen.new 31
      val tris3 = List.tabulate (300, fn _ =>
        let fun c () = 8.0 * Gen.unit r - 4.0
        in (p (c (), c ()), p (c (), c ()), p (c (), c ())) end)
      val () = Harness.check "the centre is the same distance from all three corners"
                 (List.all (fn (a, b, c) =>
                    case (circumcenter (a, b, c), circumradius (a, b, c)) of
                      (SOME q, SOME rad) =>
                        let fun d v = distPointSegment q (v, v)
                            val tol = 1E~6 * (1.0 + rad)
                        in Real.abs (d a - rad) <= tol andalso Real.abs (d b - rad) <= tol
                           andalso Real.abs (d c - rad) <= tol end
                    | (NONE, NONE) => orient2d (a, b, c) = 0
                    | _ => false) tris3)
      (* Cramer's rule in integers, on coordinates that are multiples of 2^-13 *)
      fun oracle (a, b, c) =
        let
          val (ax, ay) = Gen.fixedPt a and (bx, by) = Gen.fixedPt b and (cx, cy) = Gen.fixedPt c
          val a2 = ax * ax + ay * ay and b2 = bx * bx + by * by and c2 = cx * cx + cy * cy
          val d = 2 * (ax * (by - cy) + bx * (cy - ay) + cx * (ay - by))
          val x = a2 * (by - cy) + b2 * (cy - ay) + c2 * (ay - by)
          val y = a2 * (cx - bx) + b2 * (ax - cx) + c2 * (bx - ax)
          val (ex, ey) = (x - ax * d, y - ay * d)
          fun unit v = v / 1099511627776.0
        in
          if d = 0 then NONE
          else SOME (unit (Gen.ratio (x, d)), unit (Gen.ratio (y, d)),
                     unit (Math.sqrt (Gen.ratio (ex * ex + ey * ey, d * d))))
        end
      fun agrees t =
        case (circumcenter t, circumradius t, oracle t) of
          (SOME q, SOME rad, SOME (x, y, rad')) =>
            Real.abs (px q - x) <= 1E~13 * Real.abs x andalso Real.abs (py q - y) <= 1E~13 * Real.abs y
            andalso near (rad', rad)
        | (NONE, NONE, NONE) => true
        | _ => false
      val () = Harness.checkInt "300 centres and radii against integer arithmetic"
                 (300, length (List.filter agrees tris3))

      val () = Harness.section "delaunayEdges and triangleNeighbours"
      val two = [(0, 1, 2), (0, 2, 3)]
      val () = Harness.checkString "edges of two triangles" ("(0,1) (0,2) (0,3) (1,2) (2,3)",
                 showPairs (delaunayEdges two))
      val () = Harness.checkString "edges whatever the order inside a triple"
                 ("(0,1) (0,2) (0,3) (1,2) (2,3)", showPairs (delaunayEdges [(3, 2, 0), (2, 0, 1)]))
      val () = Harness.checkString "no triangles, no edges" ("", showPairs (delaunayEdges []))
      val () = Harness.checkString "a repeated corner gives no self-edge" ("(4,7)",
                 showPairs (delaunayEdges [(4, 4, 7)]))
      val () = Harness.checkString "neighbours of two triangles" ("(~1,~1,1) (0,~1,~1)",
                 showTris (triangleNeighbours two))
      val () = Harness.checkString "a triangle alone" ("(~1,~1,~1)", showTris (triangleNeighbours [(5, 6, 7)]))
      val () = Harness.checkString "no triangles" ("", showTris (triangleNeighbours []))
      val () = Harness.checkString "three triangles on one edge: the first other one"
                 ("(1,~1,~1) (0,~1,~1) (0,~1,~1)",
                  showTris (triangleNeighbours [(0, 1, 2), (0, 1, 3), (0, 1, 4)]))
      val () = Harness.checkString "the same triangle twice" ("(1,1,1) (0,0,0)",
                 showTris (triangleNeighbours [(0, 1, 2), (2, 0, 1)]))
      val () = Harness.checkString "square and centre" ("(~1,2,1) (~1,3,0) (~1,3,0) (~1,1,2)",
                 showTris (triangleNeighbours [(0, 1, 4), (0, 3, 4), (1, 2, 4), (2, 3, 4)]))
      val () = Harness.check "never raises on odd input"
                 (total (fn () => (triangleNeighbours [(~5, ~5, ~5), (0, 0, 0)], delaunayEdges [(~1, ~2, ~3)])))

      val () = Harness.section "isDelaunayTriangulation"
      val ok = isDelaunayTriangulation
      val gpTris = [(0, 1, 4), (0, 3, 4), (1, 2, 5), (1, 4, 5), (2, 3, 5), (3, 4, 5)]
      val () = Harness.check "the six triangles of the general-position set" (ok gp gpTris)
      val () = Harness.check "in any order, corners in any order"
                 (ok gp [(5, 4, 3), (5, 3, 2), (4, 1, 0), (5, 1, 4), (4, 0, 3), (2, 1, 5)])
      val () = Harness.check "square: either diagonal (four points on a circle)"
                 (ok square [(0, 1, 2), (0, 2, 3)] andalso ok square [(0, 1, 3), (1, 2, 3)])
      val () = Harness.check "square: both diagonals at once overlap"
                 (not (ok square [(0, 1, 2), (0, 1, 3)]))
      (* edge 4-5 exchanged for 1-3: still a triangulation of the hull, but
         point 5 is inside the circumcircle of (1, 3, 4) *)
      val flipped = [(0, 1, 4), (0, 3, 4), (1, 2, 5), (2, 3, 5), (1, 3, 4), (1, 3, 5)]
      val () = Harness.check "a flipped edge is not Delaunay" (not (ok gp flipped))
      val () = Harness.check "the flipped list is a triangulation all the same"
                 (length (delaunayEdges flipped) = length (delaunayEdges gpTris)
                  andalso inCircle (List.nth (gp, 1), List.nth (gp, 3), List.nth (gp, 4), List.nth (gp, 5)) > 0)
      val () = Harness.check "triangles that do not fit together"
                 (not (ok gp [(0, 1, 4), (0, 3, 4), (1, 2, 5), (1, 4, 5), (2, 3, 4), (2, 4, 5)]))
      val () = Harness.check "square: all four corner triangles cover it twice"
                 (not (ok square [(0, 1, 2), (1, 2, 3), (2, 3, 0), (3, 0, 1)]))
      val () = Harness.check "a missing triangle" (not (ok gp (tl gpTris)))
      val () = Harness.check "a triangle twice" (not (ok gp (hd gpTris :: gpTris)))
      val () = Harness.check "an index out of range"
                 (not (ok gp ((0, 1, 6) :: tl gpTris)) andalso not (ok gp ((~1, 1, 4) :: tl gpTris)))
      val () = Harness.check "a triangle with a repeated corner"
                 (not (ok gp ((0, 1, 1) :: gpTris)))
      val () = Harness.check "nothing at all for points that do span a triangle" (not (ok gp []))
      val () = Harness.check "an unused interior point"
                 (not (ok (square @ poly [(0.5, 0.25)]) [(0, 1, 2), (0, 2, 3)]))
      val line = poly [(0.0, 0.0), (1.0, 1.0), (2.0, 2.0), (3.0, 3.0)]
      val () = Harness.check "collinear points: only the empty list"
                 (ok line [] andalso not (ok line [(0, 1, 2)]))
      val () = Harness.check "no points, one point, two points"
                 (ok [] [] andalso ok (poly [(1.0, 1.0)]) [] andalso ok (poly [(1.0, 1.0), (2.0, 0.0)]) []
                  andalso not (ok [] [(0, 0, 0)]))
      val twice = square @ square
      val () = Harness.check "repeated points: either copy's index will do"
                 (ok twice [(0, 1, 2), (0, 2, 3)] andalso ok twice [(4, 5, 6), (0, 6, 7)])
      val () = Harness.check "a point on a hull edge must split it"
                 (not (ok (poly [(0.0, 0.0), (2.0, 0.0), (1.0, 2.0), (1.0, 0.0)]) [(0, 1, 2)])
                  andalso ok (poly [(0.0, 0.0), (2.0, 0.0), (1.0, 2.0), (1.0, 0.0)]) [(0, 3, 2), (3, 1, 2)])
      val () = Harness.check "NaN raises NonFinite"
                 (raisesNonFinite (fn () => ok (poly [(0.0, 0.0), (nan, 0.0), (1.0, 1.0)]) []))

      val () = Harness.section "delaunayFast on small inputs"
      val () = Harness.checkString "general position" (showTris gpTris, showTris (delaunayFast gp))
      val () = Harness.checkString "the same as delaunay there"
                 (showTris (delaunay gp), showTris (delaunayFast gp))
      val () = Harness.checkInt "square: two triangles" (2, length (delaunayFast square))
      (* ties are left as they fall, which is the same everywhere *)
      val () = Harness.checkString "square: the diagonal chosen" ("(0,1,2) (0,2,3)",
                 showTris (delaunayFast square))
      val () = Harness.checkString "eight points on one circle" ("(0,1,6) (0,6,7) (1,2,6) (2,3,6) (3,4,6) (4,5,6)",
                 showTris (delaunayFast (poly [(65.0, 0.0), (39.0, 52.0), (0.0, 65.0), (~52.0, 39.0),
                                              (~65.0, 0.0), (~33.0, ~56.0), (0.0, ~65.0), (60.0, ~25.0)])))
      val () = Harness.check "square: valid" (ok square (delaunayFast square))
      val () = Harness.checkString "square and centre" ("(0,1,4) (0,3,4) (1,2,4) (2,3,4)",
                 showTris (delaunayFast (square @ poly [(0.5, 0.5)])))
      val () = Harness.checkString "one triangle, clockwise input" ("(0,1,2)",
                 showTris (delaunayFast (poly [(0.0, 0.0), (0.0, 1.0), (1.0, 0.0)])))
      val () = Harness.checkInt "fewer than three points"
                 (0, length (delaunayFast []) + length (delaunayFast (poly [(1.0, 2.0)]))
                     + length (delaunayFast (poly [(1.0, 2.0), (3.0, 4.0)])))
      val () = Harness.checkInt "collinear points" (0, length (delaunayFast line))
      val () = Harness.checkInt "one point many times"
                 (0, length (delaunayFast (List.tabulate (50, fn _ => p (2.0, 3.0)))))
      val () = Harness.checkString "repeated points: the first index is used" ("(0,1,3) (1,2,3)",
                 showTris (delaunayFast (poly [(0.0, 0.0), (4.0, 0.0), (4.0, 3.0), (0.0, 2.0),
                                              (4.0, 3.0), (0.0, 0.0), (0.0, 2.0), (4.0, 0.0)])))
      val () = Harness.checkString "a point on a hull edge splits it" ("(0,2,3) (1,2,3)",
                 showTris (delaunayFast (poly [(0.0, 0.0), (2.0, 0.0), (1.0, 2.0), (1.0, 0.0)])))
      val () = Harness.checkString "points beyond the hull along one line" ("(0,1,2) (1,2,3) (2,3,4)",
                 showTris (delaunayFast (poly [(0.0, 0.0), (1.0, 0.0), (0.0, 1.0), (2.0, 0.0), (3.0, 0.0)])))
      val () = Harness.check "NaN raises NonFinite"
                 (raisesNonFinite (fn () => delaunayFast (poly [(0.0, 0.0), (nan, 0.0), (1.0, 1.0)])))
      val () = Harness.check "infinity raises NonFinite"
                 (raisesNonFinite (fn () => delaunayFast (poly [(0.0, 0.0), (1.0, 0.0), (1.0, ~inf)])))
      (* point 1 is one unit in the last place inside hull edge 0-2: a real
         triangle here, a point on a straight edge for `delaunay` *)
      val u53 = 1.0 / 9007199254740992.0
      val sliver = poly [(0.0, 0.0), (1.0, 1.0 - u53), (2.0, 2.0), (2.0, 0.0)]
      val () = Harness.checkString "a sliver stays" ("(0,1,2) (0,1,3) (1,2,3)",
                 showTris (delaunayFast sliver))
      val () = Harness.checkString "delaunay drops it" ("(0,1,3) (1,2,3)", showTris (delaunay sliver))
      val () = Harness.check "so only the first passes the exact check"
                 (ok sliver (delaunayFast sliver) andalso not (ok sliver (delaunay sliver)))

      val () = Harness.section "delaunayFast against the slow oracle"
      fun kinds k =
        case k mod 5 of
          0 => Gen.uniform r 1.0 (3 + k mod 23)
        | 1 => Gen.grid r 5 (3 + k mod 19)
        | 2 => Gen.cocircular r (3 + k mod 17)
        | 3 => Gen.nearLine r (3 + k mod 13)
        | _ => Gen.grid r 2 (3 + k mod 4)        (* mostly repeats *)
      val small = List.tabulate (240, kinds)
      val results = map (fn c => (c, delaunayFast c)) small
      val () = Harness.checkInt "valid by the oracle on 240 small clouds"
                 (240, length (List.filter (fn (c, t) => bruteValid c t) results))
      val () = Harness.checkInt "and by isDelaunayTriangulation"
                 (240, length (List.filter (fn (c, t) => ok c t) results))
      val () = Harness.checkInt "triangle count is 2n - 2 - (points on the hull)"
                 (240, length (List.filter
                   (fn (c, t) => let val (n, b) = census c
                                 in null t orelse length t = 2 * n - 2 - b end) results))
      val () = Harness.checkString "empty results / results of more than ten triangles" ("15 / 91",
                 Int.toString (length (List.filter (fn (_, t) => null t) results)) ^ " / "
                 ^ Int.toString (length (List.filter (fn (_, t) => length t > 10) results)))
      (* the checker against the oracle on damaged triangulations *)
      fun damage (c, t) k =
        let
          val n = length c and m = length t
          val i = Gen.below r (Int.max (m, 1))
          val j = Gen.below r (Int.max (n, 1))
        in
          case k mod 4 of
            3 => flip (c, t) i                                              (* flip an edge *)
          | 0 => List.take (t, i) @ List.drop (t, Int.min (m, i + 1))       (* drop one *)
          | 1 => List.tabulate (m, fn q =>                                  (* move a corner *)
                   let val (a, b, cc) = List.nth (t, q) in if q = i then (a, b, j) else (a, b, cc) end)
          | _ => (case t of [] => [(0, 0, 0)] | x :: _ => x :: t)           (* one twice *)
        end
      val damaged =
        List.concat (map (fn ct as (c, _) => List.tabulate (8, fn k => (c, damage ct k))) results)
      val () = Harness.checkInt "the checker agrees with the oracle on 1920 damaged lists"
                 (1920, length (List.filter (fn (c, t) => ok c t = bruteValid c t) damaged))
      val () = Harness.check "most damaged lists are invalid, a few happen to be valid"
                 (let val good = length (List.filter (fn (c, t) => ok c t) damaged)
                  in good > 0 andalso good < 600 end)
      val flips = List.mapPartial (fn (c, t) => let val t' = flip (c, t) 0
                                                in if t' = t then NONE else SOME (c, t') end) results
      val () = Harness.check "flipping an edge is caught unless its four corners are on one circle"
                 (length flips > 100
                  andalso List.all (fn (c, t) => ok c t = bruteValid c t) flips
                  andalso length (List.filter (fn (c, t) => not (ok c t)) flips) > 60)

      val () = Harness.section "delaunayFast and delaunay"
      val general = List.tabulate (120, fn k => Gen.uniform r 1.0 (3 + k mod 58))
      val () = Harness.checkInt "equal on 120 uniform clouds"
                 (120, length (List.filter (fn c => delaunayFast c = delaunay c) general))
      val () = Harness.checkInt "delaunay passes the exact check on all of them"
                 (120, length (List.filter (fn c => ok c (delaunay c)) general))
      val grids = List.tabulate (40, fn k => Gen.grid r 6 (4 + k))
      val () = Harness.checkInt "on grids both are valid though the diagonals may differ"
                 (40, length (List.filter (fn c => ok c (delaunay c) andalso ok c (delaunayFast c)
                                                   andalso length (delaunay c) = length (delaunayFast c)) grids))

      val () = Harness.section "delaunayFast: translation, scale, extremes"
      fun moved (dx, dy) c = map (fn q => p (px q + dx, py q + dy)) c
      fun scaledBy k c = map (fn q => p (px q * pow2 k, py q * pow2 k)) c
      val mixed = general @ grids
      val () = Harness.checkInt "unchanged by an exact translation"
                 (160, length (List.filter (fn c => delaunayFast (moved (3.0, ~2.0) c) = delaunayFast c) mixed))
      val () = Harness.checkInt "unchanged by scaling by 2^10 and 2^-10"
                 (160, length (List.filter (fn c => delaunayFast (scaledBy 10 c) = delaunayFast c
                                                   andalso delaunayFast (scaledBy (~10) c) = delaunayFast c) mixed))
      val () = Harness.checkInt "unchanged by scaling by 2^900 and 2^-900"
                 (160, length (List.filter (fn c => delaunayFast (scaledBy 900 c) = delaunayFast c
                                                   andalso delaunayFast (scaledBy (~900) c) = delaunayFast c) mixed))
      val () = Harness.checkInt "grids scaled into the subnormal range"
                 (40, length (List.filter (fn c => delaunayFast (scaledBy (~1070) c) = delaunayFast c) grids))
      (* magnitudes too far apart to rescale: everything goes through integers *)
      val wild = poly [(0.0, 0.0), (1E300, 0.0), (0.0, 1E300), (1E~300, 1E~300), (2E~300, 1E~300),
                       (1E300, 1E300), (1E~300, 2E~300), (~1E300, 1E~300)]
      val () = Harness.check "coordinates from 1e-300 to 1e300 together"
                 (let val t = delaunayFast wild in ok wild t andalso length t = 9 end)

      val () = Harness.section "delaunayFast at size"
      fun euler (c, t) =
        let
          val nb = triangleNeighbours t
          val hullEdges = foldl (fn ((a, b, cc), acc) =>
            acc + (if a < 0 then 1 else 0) + (if b < 0 then 1 else 0) + (if cc < 0 then 1 else 0)) 0 nb
          val edges = delaunayEdges t
          val corners = Array.array (length c, false)
          val () = List.app (fn (a, b) => (Array.update (corners, a, true); Array.update (corners, b, true))) edges
          val v = Array.foldl (fn (used, acc) => if used then acc + 1 else acc) 0 corners
        in
          (* Euler's formula for a triangulated disc, twice over *)
          length t = 2 * v - 2 - hullEdges andalso 2 * length edges = 3 * length t + hullEdges
        end
      val c10k = Gen.uniform r 1.0 10000
      val t10k = delaunayFast c10k
      val () = Harness.check "10,000 uniform points: valid" (ok c10k t10k)
      val () = Harness.check "10,000 uniform points: counts fit Euler's formula" (euler (c10k, t10k))
      val () = Harness.check "10,000 uniform points: about two triangles a point"
                 (length t10k > 19500 andalso length t10k < 20000)
      val nbs = Vector.fromList (triangleNeighbours t10k)
      val () = Harness.check "neighbours point back at each other"
                 (Vector.foldli (fn (i, (a, b, c), acc) =>
                    acc andalso List.all (fn j => j < 0 orelse
                      let val (x, y, z) = Vector.sub (nbs, j) in x = i orelse y = i orelse z = i end)
                      [a, b, c]) true nbs)
      val cGrid = Gen.grid r 60 10000
      val tGrid = delaunayFast cGrid
      val () = Harness.check "10,000 points on a 60 x 60 grid (repeats, ties): valid" (ok cGrid tGrid)
      val () = Harness.check "10,000 grid points: Euler" (euler (cGrid, tGrid))
      val cRing = Gen.cocircular r 10000
      val () = Harness.check "10,000 points, all among 36 on one circle: valid"
                 (let val t = delaunayFast cRing in ok cRing t andalso length t = 34 end)
      val cLine = Gen.nearLine r 5000
      val () = Harness.check "5,000 points within rounding of a line: valid"
                 (let val t = delaunayFast cLine in ok cLine t andalso euler (cLine, t) end)
      val () = Harness.checkInt "10,000 exactly collinear points"
                 (0, length (delaunayFast (List.tabulate (10000, fn i => p (real i, 2.0 * real i)))))
      (* the slow case the signature names: one far point leaves the others, in
         scattered order on a line, in a single cell of the Hilbert grid *)
      val outlier = p (1E9, 1E9) :: List.tabulate (1000, fn i => p (real (i * 7919 mod 1000), 0.0))
      val () = Harness.check "a far point and 1,000 collinear ones: valid"
                 (let val t = delaunayFast outlier in ok outlier t andalso length t = 999 end)
      val () = Harness.check "a damaged large triangulation is caught"
                 (not (ok c10k (tl t10k)) andalso not (ok c10k (hd t10k :: t10k)))
    in
      ()
    end
end

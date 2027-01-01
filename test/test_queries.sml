(* test_queries.sml -- polygon queries, point formatting, `segmentHit` and
   `clipPolygonChecked`.

   Shapes are small and hand-checkable; the property checks run over seeded
   star polygons (simple, counter-clockwise, usually not convex) and over
   segments on a small integer grid, where a plain integer oracle decides. *)

structure QueryTests =
struct
  open Support

  fun poly xs = map p xs

  val square = poly [(0.0, 0.0), (1.0, 0.0), (1.0, 1.0), (0.0, 1.0)]
  val ell = poly [(0.0, 0.0), (2.0, 0.0), (2.0, 1.0), (1.0, 1.0), (1.0, 2.0), (0.0, 2.0)]
  val bowtie = poly [(0.0, 0.0), (2.0, 2.0), (2.0, 0.0), (0.0, 2.0)]
  (* every second corner of the convex pentagon (3,0) (1,3) (-2,2) (-2,-2) (1,-3) *)
  val pentagram = poly [(3.0, 0.0), (~2.0, 2.0), (1.0, ~3.0), (1.0, 3.0), (~2.0, ~2.0)]

  fun showPts ps = String.concatWith " " (map (pointToStringFix 1) ps)

  fun raisesNonFinite f = (ignore (f ()); false) handle NonFinite => true | _ => false
  fun total f = (ignore (f ()); true) handle _ => false

  val nan = 0.0 / 0.0
  val inf = 1.0 / 0.0
  val u53 = 1.0 / 9007199254740992.0

  fun hitToString NoHit = "none"
    | hitToString (Point q) = "point " ^ pointToStringFix 2 q
    | hitToString (Overlap (a, b)) =
        "overlap " ^ pointToStringFix 2 a ^ " " ^ pointToStringFix 2 b

  fun pow2 k = Real.fromManExp { man = 1.0, exp = k }
  (* m * 2^-k, for inputs where the last bit matters: not every compiler reads
     a 17-digit decimal to the nearest real *)
  fun dyadic (m : IntInf.int, k) = Real.fromManExp { man = Real.fromLargeInt m, exp = ~k }
  fun relative tol (expected, actual) =
    Real.abs (actual - expected) <= tol * Real.abs expected

  fun seg ((a, b), (c, d)) = segmentHit ((p a, p b), (p c, p d))

  fun run () =
    let
      val () = Harness.section "pointEq and pointToString"
      val () = Harness.check "equal points" (pointEq (p (1.5, ~2.0), p (1.5, ~2.0)))
      val () = Harness.check "different points" (not (pointEq (p (1.5, ~2.0), p (1.5, 2.0))))
      val () = Harness.check "0.0 equals ~0.0" (pointEq (p (0.0, 0.0), p (~0.0, ~0.0)))
      val () = Harness.check "a NaN equals nothing" (not (pointEq (p (nan, 0.0), p (nan, 0.0))))
      val () = Harness.check "neighbouring doubles differ"
                 (not (pointEq (p (0.5, 0.5), p (0.5 + u53, 0.5))))
      val () = Harness.checkString "six decimals, minus sign"
                 ("(1.500000, -0.250000)", pointToString (p (1.5, ~0.25)))
      val () = Harness.checkString "a third" ("(0.333333, -0.333333)",
                 pointToString (p (1.0 / 3.0, ~1.0 / 3.0)))
      val () = Harness.checkString "ties go to even" ("(0, 2) (2, -2) (4, -4)",
                 String.concatWith " " (map (pointToStringFix 0 o p)
                   [(0.5, 1.5), (2.5, ~2.5), (3.5, ~3.5)]))
      val () = Harness.checkString "0.125 to two places" ("(0.12, 0.38)",
                 pointToStringFix 2 (p (0.125, 0.375)))
      val () = Harness.checkString "the binary value decides, not the decimal literal"
                 ("(0.3, 1.00)", "(" ^ String.extract (pointToStringFix 1 (p (0.35, 0.0)), 1, SOME 3)
                                 ^ ", " ^ String.extract (pointToStringFix 2 (p (1.005, 0.0)), 1, SOME 4) ^ ")")
      val () = Harness.checkString "twenty decimals of 0.1"
                 ("(0.10000000000000000555, 0.00000000000000000000)", pointToStringFix 20 (p (0.1, 0.0)))
      val () = Harness.checkString "large value" ("(10000000000000000000000.0, 123456789.5)",
                 pointToStringFix 1 (p (1E22, 123456789.5)))
      val () = Harness.checkString "rounds to zero without a sign"
                 ("(0.000000, 0.000000)", pointToString (p (~1E~7, ~0.0)))
      val () = Harness.checkString "carries into a new digit" ("(10.00, -1.0)",
                 "(" ^ String.extract (pointToStringFix 2 (p (9.999, 0.0)), 1, SOME 5)
                 ^ ", " ^ String.extract (pointToStringFix 1 (p (~0.96, 0.0)), 1, SOME 4) ^ ")")
      val () = Harness.checkString "negative decimals count as none" ("(8, -8)",
                 pointToStringFix (~3) (p (7.7, ~7.7)))
      val () = Harness.checkString "every digit of the smallest subnormal"
                 ("4940656458412465441765687928682213723650598026143247644255856825006755072702087518652998363616359923797965646954457177309266567103559397963987747960107818781263007131903114045278458171678489821036887186360569987307230500063874091535649843873124733972731696151400317153853980741262385655911710266585566867681870395603106249319452715914924553293054565444011274801297099995419319894090804165633245247571478690147267801593552386115501348035264934720193790268107107491703332226844753335720832431936092382893458368060106011506169809753078342277318329247904982524730776375927247874656084778203734469699533647017972677717585125660551199131504891101451037862738167250955837389733598993664809941164205702637090279242767544565229087538682506419718265533447265625",
                  String.extract (pointToStringFix 1074 (p (Real.minPos, 0.0)), 326, SOME 751))
      val big = ref (valOf Int.maxInt)
      val () = Harness.checkInt "more than 1100 decimals counts as 1100"
                 (size (pointToStringFix 1100 (p (0.1, 2.5))), size (pointToStringFix (!big) (p (0.1, 2.5))))
      val () = Harness.checkInt "which is two numbers of 1100 decimals"
                 (2 * 1102 + 4, size (pointToStringFix 5000 (p (0.1, 2.5))))
      val () = Harness.checkString "non-finite" ("(nan, inf) (-inf, 0.000000)",
                 pointToString (p (nan, inf)) ^ " " ^ pointToString (p (~inf, 0.0)))
      val () = Harness.checkString "smallest subnormal" ("(0.000, 0.000)",
                 pointToStringFix 3 (p (Real.minPos, ~Real.minPos)))

      val () = Harness.section "perimeter and boundingBox"
      val () = checkApprox "unit square" (4.0, perimeter square)
      val () = checkApprox "3-4-5 triangle" (12.0, perimeter (poly [(0.0, 0.0), (4.0, 0.0), (0.0, 3.0)]))
      val () = checkApprox "two vertices: there and back"
                 (10.0, perimeter (poly [(0.0, 0.0), (3.0, 4.0)]))
      val () = checkApprox "one vertex" (0.0, perimeter (poly [(3.0, 4.0)]))
      val () = checkApprox "empty" (0.0, perimeter [])
      val () = Harness.check "NaN gives NaN, no exception"
                 (Real.isNan (perimeter (poly [(0.0, 0.0), (nan, 1.0), (1.0, 1.0)])))
      val () = Harness.check "empty has no box" (not (isSome (boundingBox [])))
      val () = Harness.checkString "box of the L" ("(0.0, 0.0) (2.0, 2.0)",
                 case boundingBox ell of SOME (lo, hi) => showPts [lo, hi] | NONE => "none")
      val () = Harness.checkString "box of scattered points" ("(-3.0, -7.5) (4.0, 2.0)",
                 case boundingBox (poly [(1.0, 2.0), (~3.0, 0.0), (4.0, ~7.5), (0.0, 0.0)]) of
                   SOME (lo, hi) => showPts [lo, hi] | NONE => "none")
      val () = Harness.checkString "box of one point" ("(5.0, -1.0) (5.0, -1.0)",
                 case boundingBox (poly [(5.0, ~1.0)]) of
                   SOME (lo, hi) => showPts [lo, hi] | NONE => "none")
      fun box xs = case boundingBox (poly xs) of SOME (lo, hi) => showPts [lo, hi] | NONE => "none"
      val () = Harness.checkString "a NaN is skipped wherever it stands"
                 ("(1.0, 1.0) (2.0, 3.0)|(1.0, 1.0) (2.0, 3.0)|(1.0, 1.0) (2.0, 3.0)",
                  box [(nan, nan), (1.0, 1.0), (2.0, 3.0)] ^ "|" ^ box [(1.0, 1.0), (nan, nan), (2.0, 3.0)]
                  ^ "|" ^ box [(1.0, 1.0), (2.0, 3.0), (nan, nan)])
      val () = Harness.checkString "only the NaN coordinate of a point is skipped"
                 ("(1.0, 2.0) (5.0, 7.0)", box [(nan, 7.0), (1.0, 2.0), (5.0, nan)])
      val () = Harness.checkString "no number for one of the axes: no box" ("none|none|none",
                 box [(nan, nan)] ^ "|" ^ box [(nan, 1.0), (nan, 2.0)] ^ "|" ^ box [(1.0, nan)])
      val () = Harness.checkString "infinities count" ("(-inf, 0.0) (inf, inf)",
                 box [(inf, inf), (~inf, 0.0)])
      val () = Harness.check "perimeter where squares overflow and underflow"
                 (List.all (fn e => relative 1E~12 (4.0 * pow2 e,
                     perimeter (map (fn q => p (px q * pow2 e, py q * pow2 e)) square)))
                   [1000, 700, 520, ~520, ~700, ~1070])

      val () = Harness.section "isCCW and ensureCCW"
      val () = Harness.check "square is counter-clockwise" (isCCW square)
      val () = Harness.check "reversed square is not" (not (isCCW (List.rev square)))
      val () = Harness.check "collinear ring is not" (not (isCCW (poly [(0.0, 0.0), (1.0, 1.0), (2.0, 2.0)])))
      val () = Harness.check "empty ring is not" (not (isCCW []))
      val sliverUp = poly [(0.0, 0.0), (1.0, 1.0), (2.0, 2.0 + 4.0 * u53)]
      val sliverDown = poly [(0.0, 0.0), (1.0, 1.0), (2.0 + 4.0 * u53, 2.0)]
      val () = Harness.check "a sliver one unit in the last place wide is decided exactly"
                 (isCCW sliverUp andalso not (isCCW sliverDown))
      val () = Harness.check "far from the origin" (isCCW (map (fn q => p (px q + 1E15, py q - 1E15)) square))
      val () = Harness.checkString "ensureCCW keeps a counter-clockwise ring"
                 (showPts square, showPts (ensureCCW square))
      val () = Harness.checkString "ensureCCW reverses from the same first vertex"
                 ("(0.0, 0.0) (1.0, 0.0) (1.0, 1.0) (0.0, 1.0)",
                  showPts (ensureCCW (poly [(0.0, 0.0), (0.0, 1.0), (1.0, 1.0), (1.0, 0.0)])))
      val () = Harness.checkString "ensureCCW leaves a flat ring alone"
                 ("(2.0, 2.0) (0.0, 0.0) (1.0, 1.0)",
                  showPts (ensureCCW (poly [(2.0, 2.0), (0.0, 0.0), (1.0, 1.0)])))
      val () = Harness.checkInt "ensureCCW of nothing" (0, length (ensureCCW []))
      val () = Harness.check "ensureCCW turns the sliver" (isCCW (ensureCCW sliverDown))
      val () = Harness.check "isCCW with NaN raises NonFinite"
                 (raisesNonFinite (fn () => isCCW (poly [(0.0, 0.0), (nan, 1.0), (1.0, 1.0)])))
      val () = Harness.check "ensureCCW with infinity raises NonFinite"
                 (raisesNonFinite (fn () => ensureCCW (poly [(0.0, 0.0), (inf, 1.0), (1.0, 1.0)])))

      val () = Harness.section "isConvex"
      val () = Harness.check "square" (isConvex square)
      val () = Harness.check "clockwise square" (isConvex (List.rev square))
      val () = Harness.check "triangle" (isConvex (poly [(0.0, 0.0), (4.0, 0.0), (0.0, 3.0)]))
      val () = Harness.check "L shape is not" (not (isConvex ell))
      val () = Harness.check "bow tie is not" (not (isConvex bowtie))
      val () = Harness.check "pentagram turns one way but goes round twice"
                 (not (isConvex pentagram))
      val () = Harness.check "vertex in the middle of an edge is allowed"
                 (isConvex (poly [(0.0, 0.0), (0.5, 0.0), (1.0, 0.0), (1.0, 1.0), (0.0, 1.0)]))
      val () = Harness.check "repeated vertex is allowed"
                 (isConvex (poly [(0.0, 0.0), (1.0, 0.0), (1.0, 0.0), (1.0, 1.0), (0.0, 1.0), (0.0, 0.0)]))
      val () = Harness.check "collinear ring is not" (not (isConvex (poly [(0.0, 0.0), (1.0, 1.0), (2.0, 2.0)])))
      val () = Harness.check "back and forth along an edge is not"
                 (not (isConvex (poly [(0.0, 0.0), (2.0, 0.0), (1.0, 0.0), (3.0, 0.0), (3.0, 3.0), (0.0, 3.0)])))
      val () = Harness.check "two vertices are not" (not (isConvex (poly [(0.0, 0.0), (1.0, 0.0)])))
      val () = Harness.check "one point repeated is not"
                 (not (isConvex (poly [(1.0, 1.0), (1.0, 1.0), (1.0, 1.0), (1.0, 1.0)])))
      val () = Harness.check "empty is not" (not (isConvex []))
      val () = Harness.check "a dent of one unit in the last place"
                 (not (isConvex (poly [(0.0, 0.0), (1.0, 1.0), (2.0 + 4.0 * u53, 2.0), (0.0, 2.0)]))
                  andalso isConvex (poly [(0.0, 0.0), (1.0, 1.0), (2.0, 2.0), (0.0, 2.0)]))
      val () = Harness.check "isConvex with NaN raises NonFinite"
                 (raisesNonFinite (fn () => isConvex (poly [(0.0, 0.0), (nan, 1.0), (1.0, 1.0)])))
      (* for a simple counter-clockwise ring, convex means no vertex is to the
         right of any edge *)
      val r = Gen.new 21
      fun bruteConvex ring =
        let
          val v = Vector.fromList ring
          val n = Vector.length v
          fun e i = (Vector.sub (v, i), Vector.sub (v, (i + 1) mod n))
        in
          List.all (fn i => let val (a, b) = e i
                            in List.all (fn q => orient2d (a, b, q) >= 0) ring end)
                   (List.tabulate (n, fn i => i))
        end
      val stars = List.tabulate (300, fn k => Gen.star r (0.0, 0.0) (4 + 4 * (k mod 3)))
      val convexStars = List.filter bruteConvex stars
      val () = Harness.checkInt "agrees with the brute-force test on 300 star polygons"
                 (300, length (List.filter (fn s => isConvex s = bruteConvex s) stars))
      val () = Harness.check "the sample has both kinds"
                 (length convexStars > 10 andalso length convexStars < 290)
      val () = Harness.checkInt "direction does not matter"
                 (300, length (List.filter (fn s => isConvex (List.rev s) = isConvex s) stars))
      val clouds = List.tabulate (60, fn k => Gen.uniform r 1.0 (5 + k))
      val () = Harness.check "every convex hull is convex"
                 (List.all (fn c => isConvex (convexHull c)) clouds)

      val () = Harness.section "isSimple"
      val () = Harness.check "square" (isSimple square)
      val () = Harness.check "L shape" (isSimple ell)
      val () = Harness.check "clockwise L shape" (isSimple (List.rev ell))
      val () = Harness.check "bow tie crosses itself" (not (isSimple bowtie))
      val () = Harness.check "pentagram crosses itself" (not (isSimple pentagram))
      val () = Harness.check "triangle" (isSimple (poly [(0.0, 0.0), (4.0, 0.0), (0.0, 3.0)]))
      val () = Harness.check "flat triangle is not" (not (isSimple (poly [(0.0, 0.0), (1.0, 1.0), (2.0, 2.0)])))
      val () = Harness.check "two vertices are not" (not (isSimple (poly [(0.0, 0.0), (1.0, 0.0)])))
      val () = Harness.check "empty is not" (not (isSimple []))
      val () = Harness.check "repeated consecutive vertex is not"
                 (not (isSimple (poly [(0.0, 0.0), (1.0, 0.0), (1.0, 0.0), (1.0, 1.0), (0.0, 1.0)])))
      val () = Harness.check "vertex visited twice is not"
                 (not (isSimple (poly [(0.0, 0.0), (2.0, 0.0), (1.0, 1.0), (2.0, 2.0), (0.0, 2.0), (1.0, 1.0)])))
      val () = Harness.check "vertex touching another edge is not"
                 (not (isSimple (poly [(0.0, 0.0), (4.0, 0.0), (4.0, 4.0), (2.0, 0.0), (0.0, 4.0)])))
      val () = Harness.check "spike back along an edge is not"
                 (not (isSimple (poly [(0.0, 0.0), (2.0, 0.0), (1.0, 0.0), (1.0, 1.0)])))
      val () = Harness.check "vertex in the middle of an edge is fine"
                 (isSimple (poly [(0.0, 0.0), (0.5, 0.0), (1.0, 0.0), (1.0, 1.0), (0.0, 1.0)]))
      (* only the closing edge and the edge two before it cross, at (0, 1.4) *)
      val () = Harness.check "a crossing with the closing edge is found"
                 (not (isSimple (poly [(0.0, 0.0), (4.0, 0.0), (4.0, 3.0), (~1.0, 1.0), (0.0, 3.0)])))
      val () = Harness.check "a vertex on an edge is found from either end of the list"
                 (not (isSimple (poly [(4.0, 4.0), (2.0, 0.0), (0.0, 4.0), (0.0, 0.0), (4.0, 0.0)]))
                  andalso not (isSimple (poly [(0.0, 4.0), (0.0, 0.0), (4.0, 0.0), (4.0, 4.0), (2.0, 0.0)])))
      val () = Harness.check "edges one unit in the last place apart do not touch"
                 (isSimple (poly [(0.0, 0.0), (2.0, 2.0), (1.0, 1.0 + 2.0 * u53), (0.0, 2.0)])
                  andalso not (isSimple (poly [(0.0, 0.0), (2.0, 2.0), (1.0, 1.0), (0.0, 2.0)])))
      val () = Harness.check "isSimple with NaN raises NonFinite"
                 (raisesNonFinite (fn () => isSimple (poly [(0.0, 0.0), (nan, 1.0), (1.0, 1.0)])))
      val () = Harness.check "300 star polygons are simple" (List.all isSimple stars)
      val bigStar = Gen.star r (5.0, 5.0) 2000
      val () = Harness.checkInt "a 2000-vertex star" (2000, length bigStar)
      val () = Harness.check "the 2000-vertex star is simple" (isSimple bigStar)
      (* exchanging two vertices far apart makes edges cross *)
      val crossed =
        List.tabulate (2000, fn i =>
          List.nth (bigStar, if i = 500 then 1500 else if i = 1500 then 500 else i))
      val () = Harness.check "with two far vertices exchanged it is not" (not (isSimple crossed))

      val () = Harness.section "windingNumber"
      val () = Harness.checkInt "inside a counter-clockwise square" (1, windingNumber square (p (0.5, 0.5)))
      val () = Harness.checkInt "inside a clockwise square" (~1, windingNumber (List.rev square) (p (0.5, 0.5)))
      val () = Harness.checkInt "outside" (0, windingNumber square (p (1.5, 0.5)))
      val () = Harness.checkInt "level with a vertex, outside" (0, windingNumber square (p (2.0, 1.0)))
      val () = Harness.checkInt "centre of the pentagram" (2, windingNumber pentagram (p (0.0, 0.0)))
      val () = Harness.checkInt "a tip of the pentagram" (1, windingNumber pentagram (p (2.5, 0.0)))
      val () = Harness.checkInt "outside the pentagram" (0, windingNumber pentagram (p (3.0, 3.0)))
      val () = Harness.checkInt "the notch of the L" (0, windingNumber ell (p (1.5, 1.5)))
      val () = Harness.checkInt "inside the L" (1, windingNumber ell (p (0.5, 1.5)))
      val () = Harness.checkInt "bow tie: one lobe each way"
                 (0, windingNumber bowtie (p (1.5, 1.0)) + windingNumber bowtie (p (0.5, 1.0)))
      val () = Harness.check "bow tie lobes are not zero"
                 (abs (windingNumber bowtie (p (1.5, 1.0))) = 1)
      val () = Harness.checkInt "empty ring" (0, windingNumber [] (p (0.0, 0.0)))
      val () = Harness.checkInt "one unit in the last place inside the diagonal edge"
                 (1, windingNumber (poly [(0.0, 0.0), (2.0, 2.0), (0.0, 2.0)]) (p (1.0, 1.0 + 2.0 * u53)))
      val () = Harness.checkInt "one unit in the last place outside it"
                 (0, windingNumber (poly [(0.0, 0.0), (2.0, 2.0), (0.0, 2.0)]) (p (1.0 + 2.0 * u53, 1.0)))
      val () = Harness.check "windingNumber with NaN raises NonFinite"
                 (raisesNonFinite (fn () => windingNumber square (p (nan, 0.0))))
      (* on simple counter-clockwise rings it is 1 inside and 0 outside *)
      val probes = List.tabulate (40, fn _ => p (2.4 * Gen.unit r - 1.2, 2.4 * Gen.unit r - 1.2))
      fun agrees s q =
        case pointInPolygon s q of
          Inside => windingNumber s q = 1 andalso windingNumber (List.rev s) q = ~1
        | Outside => windingNumber s q = 0
        | OnBoundary => true
      val () = Harness.checkInt "matches pointInPolygon on 300 stars x 40 points"
                 (300, length (List.filter (fn s => List.all (agrees s) probes) stars))
      val inside = List.filter (fn q => pointInPolygon (hd stars) q = Inside) probes
      val () = Harness.check "some probes are inside and some outside"
                 (length inside > 3 andalso length inside < 37)

      val () = Harness.section "distPointSegment and distPointPolygon"
      fun dps (q, (a, b)) = distPointSegment (p q) (p a, p b)
      val () = checkApprox "above the middle" (3.0, dps ((2.0, 3.0), ((0.0, 0.0), (4.0, 0.0))))
      val () = checkApprox "past the end: distance to the endpoint"
                 (5.0, dps ((7.0, 4.0), ((0.0, 0.0), (4.0, 0.0))))
      val () = checkApprox "before the start" (5.0, dps ((~3.0, ~4.0), ((0.0, 0.0), (4.0, 0.0))))
      val () = checkApprox "on the segment" (0.0, dps ((1.0, 1.0), ((0.0, 0.0), (4.0, 4.0))))
      val () = checkApprox "slanted segment" (Math.sqrt 2.0, dps ((0.0, 2.0), ((0.0, 0.0), (4.0, 4.0))))
      val () = checkApprox "segment of no length" (5.0, dps ((3.0, 4.0), ((0.0, 0.0), (0.0, 0.0))))
      val () = Harness.check "NaN gives NaN, no exception"
                 (Real.isNan (dps ((nan, 0.0), ((0.0, 0.0), (1.0, 0.0)))))
      val () = checkApprox "centre of the unit square" (0.5, distPointPolygon square (p (0.5, 0.5)))
      val () = checkApprox "outside, nearest an edge" (2.0, distPointPolygon square (p (3.0, 0.5)))
      val () = checkApprox "outside, nearest a corner" (5.0, distPointPolygon square (p (4.0, 5.0)))
      val () = checkApprox "on the boundary" (0.0, distPointPolygon square (p (1.0, 0.25)))
      val () = checkApprox "in the notch of the L" (0.5, distPointPolygon ell (p (1.5, 1.5)))
      val () = checkApprox "one-vertex ring" (5.0, distPointPolygon (poly [(3.0, 4.0)]) (p (0.0, 0.0)))
      val () = Harness.check "empty ring is infinitely far"
                 (not (Real.isFinite (distPointPolygon [] (p (0.0, 0.0))))
                  andalso distPointPolygon [] (p (0.0, 0.0)) > 0.0)
      val () = Harness.check "never below the distance to the nearest vertex's edge"
                 (List.all (fn s => List.all (fn q =>
                    let val d = distPointPolygon s q
                    in d >= 0.0 andalso List.all (fn v => d <= distPointSegment q (v, v) + 1E~12) s end)
                    probes) (List.take (stars, 40)))
      val sample = List.tabulate (400, fn _ =>
        let
          fun c () = 20.0 * Gen.unit r - 10.0
          val q = p (c (), c ()) val a = p (c (), c ()) val b = p (c (), c ())
        in (q, a, b) end)
      val () = Harness.checkInt "400 distances against integer arithmetic"
                 (400, length (List.filter (fn (q, a, b) =>
                    relative 1E~12 (Gen.segmentDistance (q, a, b), distPointSegment q (a, b))) sample))
      fun edgesOf ring = ListPair.zip (ring, tl ring @ [hd ring])
      (* the other way to a length: no square can overflow here either *)
      fun edgeLength (a, b) =
        let val dx = Real.abs (px a - px b) and dy = Real.abs (py a - py b)
            val big = Real.max (dx, dy) and small = Real.min (dx, dy)
        in if big > 0.0 then big * Math.sqrt (1.0 + (small / big) * (small / big)) else 0.0 end
      val () = Harness.checkInt "300 perimeters, each against the sum of its edges"
                 (300, length (List.filter (fn s =>
                    relative 1E~12 (foldl (fn (e, acc) => acc + edgeLength e) 0.0 (edgesOf s), perimeter s)) stars))
      val probe = p (0.25, ~0.75)
      val () = Harness.checkInt "300 ring distances against integer arithmetic"
                 (300, length (List.filter (fn s =>
                    approx (foldl (fn ((a, b), acc) => Real.min (acc, Gen.segmentDistance (probe, a, b))) inf (edgesOf s),
                            distPointPolygon s probe)) stars))
      (* any size: squares of these coordinates overflow or underflow *)
      fun sized k (x, y) = (x * k, y * k)
      val sizes = map pow2 [1000, 660, 520, 470, ~470, ~520, ~660, ~1000]
      val () = Harness.check "distance to a segment at any scale"
                 (List.all (fn k =>
                    relative 1E~12 (k, dps (sized k (5.0, 1.0), (sized k (0.0, 0.0), sized k (10.0, 0.0))))
                    andalso relative 1E~12 (5.0 * k, dps (sized k (13.0, 4.0), (sized k (0.0, 0.0), sized k (10.0, 0.0))))
                    andalso relative 1E~12 (5.0 * k, dps (sized k (~3.0, ~4.0), (sized k (0.0, 0.0), sized k (10.0, 0.0))))
                    andalso relative 1E~12 (k * Math.sqrt 2.0, dps (sized k (0.0, 2.0), (sized k (0.0, 0.0), sized k (4.0, 4.0)))))
                   sizes)
      val () = Harness.check "distance to a ring at any scale"
                 (List.all (fn k =>
                    relative 1E~12 (k, distPointPolygon (map (p o sized k) [(0.0, 0.0), (10.0, 0.0), (10.0, 10.0), (0.0, 10.0)])
                                         (p (sized k (5.0, 1.0))))) sizes)
      val () = Harness.check "a tiny distance to a huge segment"
                 (relative 1E~12 (1E~200, dps ((3E199, 1E~200), ((0.0, 0.0), (1E200, 0.0)))))
      val () = Harness.check "a distance too large for a real is infinite"
                 (let val d = dps ((~1.7E308, ~1.7E308), ((1.7E308, 1.7E308), (1.7E308, 1.7E308)))
                  in d > 0.0 andalso not (Real.isFinite d) end)
      (* lattice points of spacing 2^-27, k sevenths of the way along *)
      val r2 = Gen.new 22
      fun lattice () = real (8 * (Gen.below r2 65536 * 64 - 2000000)) / 1073741824.0
      val onEdges = List.tabulate (400, fn k =>
        let val (ax, ay) = (lattice (), lattice ()) and (vx, vy) = (lattice (), lattice ())
            fun at i = (ax + real i * vx, ay + real i * vy)
        in (at (k mod 8), (at 0, at 7)) end)
      val () = Harness.checkInt "exactly 0 for 400 points exactly on a segment"
                 (400, length (List.filter (fn c => Real.== (dps c, 0.0)) onEdges))
      val () = Harness.check "exactly 0 on an edge where projecting onto it is inexact"
                 (Real.== (dps ((5.0, dyadic (2527701179211215, 53)), ((5.0, 2.0), (5.0, 0.0))), 0.0))
      val () = Harness.check "and not 0 one unit in the last place off it"
                 (relative 1E~12 (2.0 * u53 / Math.sqrt 2.0, dps ((1.0, 1.0 + 2.0 * u53), ((0.0, 0.0), (3.0, 3.0)))))
      val () = Harness.check "a NaN or infinity anywhere gives NaN"
                 (List.all Real.isNan
                    [distPointPolygon (poly [(0.0, 0.0), (1.0, 0.0), (1.0, 1.0)]) (p (nan, 0.0)),
                     distPointPolygon (poly [(0.0, 0.0), (nan, 0.0), (1.0, 1.0)]) (p (5.0, 0.0)),
                     distPointPolygon (poly [(0.0, 0.0), (1.0, 0.0), (1.0, inf)]) (p (5.0, 0.0)),
                     dps ((0.0, inf), ((0.0, 0.0), (1.0, 0.0))),
                     dps ((0.0, 1.0), ((0.0, 0.0), (~inf, 0.0)))])

      val () = Harness.section "segmentHit"
      val () = Harness.checkString "crossing" ("point (1.00, 1.00)",
                 hitToString (seg (((0.0, 0.0), (2.0, 2.0)), ((0.0, 2.0), (2.0, 0.0)))))
      val () = Harness.checkString "miss" ("none",
                 hitToString (seg (((0.0, 0.0), (1.0, 1.0)), ((2.0, 0.0), (3.0, 1.0)))))
      val () = Harness.checkString "lines cross beyond the segments" ("none",
                 hitToString (seg (((0.0, 0.0), (1.0, 1.0)), ((3.0, 0.0), (0.0, 3.0)))))
      val () = Harness.checkString "shared endpoint" ("point (2.00, 2.00)",
                 hitToString (seg (((0.0, 0.0), (2.0, 2.0)), ((2.0, 2.0), (5.0, 0.0)))))
      val () = Harness.checkString "endpoint on the other's interior" ("point (1.00, 0.00)",
                 hitToString (seg (((0.0, 0.0), (2.0, 0.0)), ((1.0, 0.0), (1.0, 3.0)))))
      val () = Harness.checkString "parallel" ("none",
                 hitToString (seg (((0.0, 0.0), (2.0, 0.0)), ((0.0, 1.0), (2.0, 1.0)))))
      val () = Harness.checkString "collinear overlap" ("overlap (1.00, 0.00) (2.00, 0.00)",
                 hitToString (seg (((0.0, 0.0), (2.0, 0.0)), ((1.0, 0.0), (3.0, 0.0)))))
      val () = Harness.checkString "overlap is ordered whatever the directions"
                 ("overlap (1.00, 0.00) (2.00, 0.00)",
                  hitToString (seg (((2.0, 0.0), (0.0, 0.0)), ((3.0, 0.0), (1.0, 0.0)))))
      val () = Harness.checkString "one inside the other" ("overlap (1.00, 1.00) (2.00, 2.00)",
                 hitToString (seg (((0.0, 0.0), (5.0, 5.0)), ((2.0, 2.0), (1.0, 1.0)))))
      val () = Harness.checkString "vertical overlap is ordered by y" ("overlap (3.00, -1.00) (3.00, 2.00)",
                 hitToString (seg (((3.0, 5.0), (3.0, ~1.0)), ((3.0, 2.0), (3.0, ~4.0)))))
      val () = Harness.checkString "identical segments" ("overlap (0.00, 0.00) (2.00, 1.00)",
                 hitToString (seg (((0.0, 0.0), (2.0, 1.0)), ((2.0, 1.0), (0.0, 0.0)))))
      val () = Harness.checkString "collinear, touching end to end" ("point (2.00, 0.00)",
                 hitToString (seg (((0.0, 0.0), (2.0, 0.0)), ((2.0, 0.0), (3.0, 0.0)))))
      val () = Harness.checkString "collinear, apart" ("none",
                 hitToString (seg (((0.0, 0.0), (1.0, 0.0)), ((2.0, 0.0), (3.0, 0.0)))))
      val () = Harness.checkString "a point on a segment" ("point (1.00, 1.00)",
                 hitToString (seg (((1.0, 1.0), (1.0, 1.0)), ((0.0, 0.0), (2.0, 2.0)))))
      val () = Harness.checkString "a point off a segment" ("none",
                 hitToString (seg (((1.0, 2.0), (1.0, 2.0)), ((0.0, 0.0), (2.0, 2.0)))))
      val () = Harness.checkString "a point on the line but past the end" ("none",
                 hitToString (seg (((0.0, 0.0), (2.0, 2.0)), ((3.0, 3.0), (3.0, 3.0)))))
      val () = Harness.checkString "two equal points" ("point (4.00, -1.00)",
                 hitToString (seg (((4.0, ~1.0), (4.0, ~1.0)), ((4.0, ~1.0), (4.0, ~1.0)))))
      val () = Harness.checkString "two different points" ("none",
                 hitToString (seg (((4.0, ~1.0), (4.0, ~1.0)), ((4.0, 1.0), (4.0, 1.0)))))
      val () = Harness.check "where segmentIntersection cannot tell overlap from a miss"
                 (not (isSome (segmentIntersection ((p (0.0, 0.0), p (2.0, 0.0)), (p (1.0, 0.0), p (3.0, 0.0)))))
                  andalso not (isSome (segmentIntersection ((p (0.0, 0.0), p (1.0, 0.0)), (p (2.0, 0.0), p (3.0, 0.0))))))
      (* one unit in the last place decides between touching and missing *)
      val () = Harness.checkString "endpoint exactly on the diagonal" ("point (1.00, 1.00)",
                 hitToString (seg (((0.0, 0.0), (2.0, 2.0)), ((1.0, 1.0), (0.0, 2.0)))))
      val () = Harness.checkString "endpoint one unit short of the diagonal" ("none",
                 hitToString (seg (((0.0, 0.0), (2.0, 2.0)), ((1.0, 1.0 + 2.0 * u53), (0.0, 2.0)))))
      val () = Harness.check "the endpoint is returned exactly"
                 (case seg (((0.1, 0.0), (0.1, 1.0)), ((0.1, 0.3), (5.0, 0.7))) of
                    Point q => pointEq (q, p (0.1, 0.3))
                  | _ => false)
      val () = Harness.check "segmentHit with NaN raises NonFinite"
                 (raisesNonFinite (fn () => seg (((0.0, 0.0), (1.0, nan)), ((0.0, 1.0), (1.0, 0.0)))))
      val () = Harness.check "segmentHit with infinity raises NonFinite"
                 (raisesNonFinite (fn () => seg (((0.0, 0.0), (1.0, 1.0)), ((0.0, inf), (1.0, 0.0)))))
      fun hitAt (x, y) s =
        case seg s of Point q => relative 1E~15 (x, px q) andalso relative 1E~15 (y, py q) | _ => false
      val () = Harness.check "the crossing at any scale"
                 (List.all (fn e =>
                    let val k = pow2 e
                    in hitAt (0.75 * k, 0.75 * k) (((0.0, 0.0), (4.0 * k, 4.0 * k)), ((0.0, k), (3.0 * k, 0.0))) end)
                   [1021, 1000, 530, 200, 0, ~200, ~530, ~560, ~1000, ~1072])
      val () = Harness.check "huge coordinates both sides of the origin"
                 (case seg (((~1E300, ~1E300), (1E300, 1E300)), ((~1E300, 1E300), (1E300, ~1E300))) of
                    Point q => pointEq (q, p (0.0, 0.0))
                  | _ => false)
      (* Nearly parallel, coordinates around 20: the cross products cancel down
         to their last bits. The expected point is from Python's `fractions`. *)
      val () = Harness.check "nearly parallel segments"
                 (hitAt (9.3440109486609, ~1.997001252346539)
                    (((dyadic (1292753713728589, 49), dyadic (851337733398225, 46)), (dyadic (1099844136584927, 46), dyadic (~8201296890715849, 49))),
                     ((dyadic (5525276453182333, 48), dyadic (~794056032380397, 45)), (dyadic (8590306930617839, 50), dyadic (3223609456100567, 51)))))
      (* y = x meets y = k - m x at k / (m + 1); a quotient of two reals is
         rounded once, so the two must be equal and not just close *)
      val () = Harness.check "the crossing is the nearest real"
                 (List.all (fn m =>
                    List.all (fn k =>
                      let val q = real (k + 1) / real (m + 1)
                      in
                        case seg (((0.0, 0.0), (1.0, 1.0)), ((0.0, real (k + 1)), (1.0, real (k + 1 - m)))) of
                          Point at => pointEq (at, p (q, q))
                        | _ => false
                      end) (List.tabulate (m, fn k => k)))
                    (List.tabulate (30, fn m => m + 1)))
      (* More of them: directions (n, n + 1) and (n + 3, n + 4), whose cross
         product is -3, in units of 2^-26. They cross a third of the way from
         one lattice point to the next. *)
      fun thin k =
        let
          val n = 500000000 + 1000003 * k
          val (i, j) = (100000000 + 777777 * k, 90000000 + 654321 * k)
          val a = (i - n, j - n - 1) and b = (i + 2 * n, j + 2 * n + 2)
          val c = (i - 2 * n - 5, j - 2 * n - 7) and d = (i + n + 4, j + n + 5)
          fun whole (x, y) = (IntInf.fromInt x, IntInf.fromInt y)
          val (ax, ay) = whole a and (bx, by) = whole b and (cx, cy) = whole c and (dx, dy) = whole d
          fun side (x, y) = (dx - cx) * (y - cy) - (dy - cy) * (x - cx)
          val s1 = side (ax, ay) and s2 = side (bx, by)
          fun place (u, v) = Gen.ratio (v * s1 - u * s2, (s1 - s2) * 67108864)
          fun r26 (x, y) = (real x / 67108864.0, real y / 67108864.0)
        in
          (IntInf.sign s1 * IntInf.sign s2, (place (ax, bx), place (ay, by)), ((r26 a, r26 b), (r26 c, r26 d)))
        end
      val thins = List.tabulate (200, thin)
      val () = Harness.checkInt "200 nearly parallel pairs against integer arithmetic"
                 (200, length (List.filter (fn (s, at, pair) =>
                    case seg pair of
                      Point q => s < 0 andalso relative 1E~14 (#1 at, px q) andalso relative 1E~14 (#2 at, py q)
                    | _ => s >= 0) thins))
      val () = Harness.check "all of them do cross" (List.all (fn (s, _, _) => s < 0) thins)
      (* a zero in the crossing is 0.0: Real.min and Real.max pick different
         zeros on different compilers *)
      val () = Harness.check "no negative zero in a crossing"
                 (case seg (((~0.0, ~Real.maxFinite), (pow2 ~1022, ~0.0)), ((Real.maxFinite, ~Real.minPos), (0.0, 0.0))) of
                    Point q => List.all (fn v => not (Real.== (v, 0.0)) orelse 1.0 / v > 0.0) [px q, py q]
                  | _ => false)

      (* segments on a 7 x 7 integer grid against an integer oracle *)
      fun ipt () = (Gen.below r 7, Gen.below r 7)
      fun rp (x, y) = (real x, real y)
      fun oInt ((ax, ay), (bx, by), (cx, cy)) =
        Int.sign ((bx - ax) * (cy - ay) - (by - ay) * (cx - ax))
      fun boxed ((ax, ay), (qx, qy), (bx, by)) =
        Int.min (ax, bx) <= qx andalso qx <= Int.max (ax, bx)
        andalso Int.min (ay, by) <= qy andalso qy <= Int.max (ay, by)
      fun meet (a, b, c, d) =
        let val d1 = oInt (c, d, a) and d2 = oInt (c, d, b)
            val d3 = oInt (a, b, c) and d4 = oInt (a, b, d)
        in
          (d1 * d2 < 0 andalso d3 * d4 < 0)
          orelse (d1 = 0 andalso boxed (c, a, d)) orelse (d2 = 0 andalso boxed (c, b, d))
          orelse (d3 = 0 andalso boxed (a, c, b)) orelse (d4 = 0 andalso boxed (a, d, b))
        end
      val cases = List.tabulate (4000, fn _ =>
        let val a = ipt () val b = ipt () val c = ipt () val d = ipt () in (a, b, c, d) end)
      fun hitOf (a, b, c, d) = seg ((rp a, rp b), (rp c, rp d))
      val hits = map (fn q => (q, hitOf q)) cases
      val () = Harness.checkInt "hit exactly when the integer oracle says so, 4000 pairs"
                 (4000, length (List.filter (fn (q, h) => (case h of NoHit => false | _ => true) = meet q) hits))
      val () = Harness.checkInt "agrees with segmentsIntersect"
                 (4000, length (List.filter
                   (fn ((a, b, c, d), h) =>
                      (case h of NoHit => false | _ => true)
                      = segmentsIntersect ((p (rp a), p (rp b)), (p (rp c), p (rp d)))) hits))
      fun isEnd ((a, b, c, d), q) =
        List.exists (fn e => pointEq (p (rp e), q)) [a, b, c, d]
      fun near0 x = Real.abs x <= 1E~9
      fun onBoth ((a, b, c, d), q) =
        near0 (cross (p (rp a), p (rp b), q)) andalso near0 (cross (p (rp c), p (rp d), q))
      val () = Harness.check "every reported point is on both lines"
                 (List.all (fn (q, Point x) => onBoth (q, x) | _ => true) hits)
      val () = Harness.check "every overlap runs between input endpoints, in order"
                 (List.all (fn (q as (a, b, c, d), Overlap (x, y)) =>
                               isEnd (q, x) andalso isEnd (q, y)
                               andalso oInt (a, b, c) = 0 andalso oInt (a, b, d) = 0
                               andalso (px x < px y orelse (Real.== (px x, px y) andalso py x < py y))
                             | _ => true) hits)
      val () = Harness.checkInt "symmetric in its two segments"
                 (4000, length (List.filter
                   (fn ((a, b, c, d), h) => hitToString (hitOf (c, d, a, b)) = hitToString h) hits))
      fun count f = length (List.filter (fn (_, h) => f h) hits)
      val () = Harness.checkString "misses / points / overlaps in the sample" ("2692 / 1299 / 9",
                 Int.toString (count (fn NoHit => true | _ => false)) ^ " / "
                 ^ Int.toString (count (fn Point _ => true | _ => false)) ^ " / "
                 ^ Int.toString (count (fn Overlap _ => true | _ => false)))

      val () = Harness.section "clipPolygonChecked"
      val tri = poly [(0.0, 0.0), (2.0, 0.0), (1.0, 2.0)]
      fun clipped { subject, clip } =
        case clipPolygonChecked { subject = subject, clip = clip } of
          SOME ring => showPts ring
        | NONE => "NONE"
      val () = Harness.checkString "counter-clockwise clip: as clipPolygon"
                 (showPts (clipPolygon { subject = tri, clip = square }),
                  clipped { subject = tri, clip = square })
      val () = Harness.checkString "the clipped ring"
                 ("(0.5, 1.0) (0.0, 0.0) (1.0, 0.0) (1.0, 1.0)", clipped { subject = tri, clip = square })
      val () = Harness.checkInt "clipPolygon itself gives nothing for a clockwise clip"
                 (0, length (clipPolygon { subject = tri, clip = List.rev square }))
      val () = Harness.check "clockwise clip: same area as counter-clockwise"
                 (case clipPolygonChecked { subject = tri, clip = List.rev square } of
                    SOME ring => approx (0.75, area ring)
                  | NONE => false)
      val () = Harness.checkString "clip that is not convex" ("NONE", clipped { subject = tri, clip = ell })
      val () = Harness.checkString "self-crossing clip" ("NONE", clipped { subject = tri, clip = bowtie })
      val () = Harness.checkString "clip of two vertices" ("NONE",
                 clipped { subject = tri, clip = poly [(0.0, 0.0), (1.0, 0.0)] })
      val () = Harness.checkString "flat clip" ("NONE",
                 clipped { subject = tri, clip = poly [(0.0, 0.0), (1.0, 0.0), (2.0, 0.0)] })
      val () = Harness.checkString "empty subject" ("", clipped { subject = [], clip = square })
      val () = Harness.checkString "NaN in the subject" ("NONE",
                 clipped { subject = poly [(0.0, 0.0), (nan, 0.0), (1.0, 1.0)], clip = square })
      val () = Harness.checkString "infinity in the clip" ("NONE",
                 clipped { subject = tri, clip = poly [(0.0, 0.0), (inf, 0.0), (1.0, 1.0)] })
      val () = Harness.check "no exception on non-finite input"
                 (total (fn () => clipPolygonChecked { subject = poly [(nan, nan)], clip = poly [(inf, ~inf)] }))
      (* hulls of seeded clouds, either way round, give the same area *)
      val hulls = map convexHull clouds
      fun areaOf r = case r of SOME ring => area ring | NONE => ~1.0
      val () = Harness.check "direction of the clip never matters"
                 (List.all (fn h =>
                    let val a1 = areaOf (clipPolygonChecked { subject = hd stars, clip = h })
                        val a2 = areaOf (clipPolygonChecked { subject = hd stars, clip = List.rev h })
                    in a1 >= 0.0 andalso approx (a1, a2) end) hulls)

      val () = Harness.checkInt "the same area as clipPolygon on ordinary input"
                 (300, length (List.filter (fn s =>
                    List.all (fn h => approx (area (clipPolygon { subject = s, clip = h }),
                                              areaOf (clipPolygonChecked { subject = s, clip = h })))
                             (List.take (hulls, 3))) stars))
      (* square 0..4 clipped by the rectangle 1..3 x -1..3 *)
      fun boxAt k =
        clipPolygonChecked
          { subject = map (p o sized k) [(0.0, 0.0), (4.0, 0.0), (4.0, 4.0), (0.0, 4.0)],
            clip = map (p o sized k) [(1.0, ~1.0), (3.0, ~1.0), (3.0, 3.0), (1.0, 3.0)] }
      val () = Harness.check "the same ring at any scale"
                 (List.all (fn e =>
                    let val k = pow2 e
                    in case boxAt k of
                         SOME ring => ListPair.allEq pointEq
                           (ring, map (p o sized k) [(1.0, 3.0), (1.0, 0.0), (3.0, 0.0), (3.0, 3.0)])
                       | NONE => false
                    end) [1020, 665, 515, 300, 0, ~300, ~540, ~565, ~1000, ~1074])
      (* a clip 2^-51 wide, within the tolerance of `clipPolygon` *)
      val needle = poly [(1.0, 1.0), (3.0, 3.0), (2.0, 2.0 + 4.0 * u53)]
      val around = poly [(0.0, 0.0), (4.0, 0.0), (4.0, 4.0), (0.0, 4.0)]
      val () = Harness.checkInt "clipPolygon loses a needle of a clip"
                 (0, length (clipPolygon { subject = around, clip = needle }))
      val () = Harness.check "clipPolygonChecked keeps all of it, either way round"
                 (List.all (fn c =>
                    case clipPolygonChecked { subject = around, clip = c } of
                      SOME ring => length ring = 3
                        andalso List.all (fn v => List.exists (fn q => pointEq (q, v)) ring) needle
                    | NONE => false) [needle, List.rev needle])
      val () = Harness.checkString "only touching gives nothing" ("|",
                 clipped { subject = tri, clip = poly [(0.0, 0.0), (2.0, 0.0), (1.0, ~1.0)] } ^ "|"
                 ^ clipped { subject = tri, clip = poly [(1.0, 2.0), (2.0, 3.0), (0.0, 3.0)] })
      (* the top of the W is cut off in two places; the pieces stay joined *)
      val () = Harness.checkString "a subject that comes apart"
                 ("(0.0, 2.0) (0.5, 1.0) (1.5, 1.0) (2.0, 2.0) (2.5, 1.0) (3.5, 1.0) (4.0, 2.0)",
                  clipped { subject = poly [(0.0, 2.0), (1.0, 0.0), (2.0, 2.0), (3.0, 0.0), (4.0, 2.0)],
                            clip = poly [(~1.0, 1.0), (5.0, 1.0), (5.0, 3.0), (~1.0, 3.0)] })

      val () = Harness.section "queries on a ring of 20,000 vertices"
      val huge = Gen.star r (0.0, 0.0) 20000
      val back = List.rev huge
      val () = Harness.checkInt "20,000 vertices" (20000, length huge)
      val () = Harness.check "isCCW, and not when reversed" (isCCW huge andalso not (isCCW back))
      val () = Harness.check "ensureCCW turns the reversed ring and keeps its first vertex"
                 (let val fixed = ensureCCW back
                  in isCCW fixed andalso pointEq (hd fixed, hd back) andalso length fixed = 20000 end)
      val () = Harness.check "not convex" (not (isConvex huge))
      val () = Harness.checkInt "goes once round its centre" (1, windingNumber huge (p (0.0, 0.0)))
      val () = Harness.checkInt "and minus once when reversed" (~1, windingNumber back (p (0.0, 0.0)))
      val () = Harness.checkInt "not round a point outside" (0, windingNumber huge (p (1.5, 0.25)))
      val () = Harness.check "perimeter is longer than the inner square's and finite"
                 (let val len = perimeter huge in len > 2.0 andalso Real.isFinite len end)
      val () = Harness.check "perimeter is the same both ways round, to rounding"
                 (Real.abs (perimeter huge - perimeter back) <= 1E~6)
      val () = Harness.check "bounding box lies between the inner and outer squares"
                 (case boundingBox huge of
                    SOME (lo, hi) => px lo >= ~1.0 andalso px lo < ~0.25 andalso py hi <= 1.0 andalso py hi > 0.25
                  | NONE => false)
      (* every vertex is between 0.25 and 1.42 from the centre, and none has
         x above 1 *)
      val () = Harness.check "distance from the centre and from a far point are in range"
                 (let val d0 = distPointPolygon huge (p (0.0, 0.0))
                      val d3 = distPointPolygon huge (p (3.0, 0.0))
                  in d0 > 0.2 andalso d0 < 1.42 andalso d3 >= 2.0 andalso d3 <= 2.75 end)
      val () = Harness.check "a vertex is at distance 0"
                 (approx (0.0, distPointPolygon huge (List.nth (huge, 15555))))
      (* a convex ring of 20,000 vertices: lattice points of a parabola arc
         closed by one chord *)
      val arc = List.tabulate (20000, fn i => p (real i, real i * real i))
      val () = Harness.check "a convex ring of 20,000 vertices is convex, both ways"
                 (isConvex arc andalso isConvex (List.rev arc))
      (* (8000, 64000001) is exactly on the chord of its two neighbours *)
      fun dented y = List.tabulate (20000, fn i =>
        if i = 8000 then p (8000.0, y) else p (real i, real i * real i))
      val () = Harness.check "still convex with one vertex moved onto its neighbours' chord"
                 (isConvex (dented 64000001.0))
      val () = Harness.check "and not once it is pushed past the chord"
                 (not (isConvex (dented 64000002.0)))
      val () = Harness.check "clipPolygonChecked accepts it as a clip"
                 (case clipPolygonChecked { subject = poly [(10.0, 0.0), (20.0, 0.0), (20.0, 1000.0), (10.0, 1000.0)],
                                            clip = List.rev arc } of
                    SOME ring => length ring >= 3 andalso area ring > 0.0 andalso area ring < 10000.0
                  | NONE => false)
    in
      ()
    end
end

(* test_exact.sml -- the exact predicates `orient2d` and `inCircle`.

   The oracle here does not share code with the library: it turns a real into
   an integer number of units of 2^-66 by splitting it with `realFloor`, which
   is exact for 0 and for magnitudes from 2^-13 up to 2^20, and evaluates the
   determinants in IntInf. The grids are made of neighbouring doubles around
   collinear and cocircular configurations, where plain floating point gives
   wrong signs. *)

structure ExactTests =
struct
  open Support

  val two26 = 67108864.0
  val two40 = 1099511627776.0

  fun units (r : real) : IntInf.int =
    let
      val s = Real.abs r * two26
      val hi = Real.realFloor s
      val lo = (s - hi) * two40
      val v = Real.toLargeInt IEEEReal.TO_ZERO hi * 1099511627776
              + Real.toLargeInt IEEEReal.TO_ZERO lo
    in if r < 0.0 then ~v else v end

  fun orientOracle ((ax, ay), (bx, by), (cx, cy)) =
    let
      val ax = units ax and ay = units ay and bx = units bx and by = units by
      val cx = units cx and cy = units cy
    in IntInf.sign ((bx - ax) * (cy - ay) - (by - ay) * (cx - ax)) end

  fun inCircleOracle ((ax, ay), (bx, by), (cx, cy), (dx, dy)) =
    let
      val dx = units dx and dy = units dy
      val ax = units ax - dx and ay = units ay - dy
      val bx = units bx - dx and by = units by - dy
      val cx = units cx - dx and cy = units cy - dy
      fun l (x, y) : IntInf.int = x * x + y * y
    in
      IntInf.sign (l (ax, ay) * (bx * cy - cx * by) + l (bx, by) * (cx * ay - ax * cy)
                   + l (cx, cy) * (ax * by - bx * ay))
    end

  val u53 = 1.0 / 9007199254740992.0     (* one unit in the last place of [0.5, 1) *)

  fun o2 (a, b, c) = orient2d (p a, p b, p c)
  fun ic (a, b, c, d) = inCircle (p a, p b, p c, p d)

  fun raisesNonFinite f = (ignore (f ()); false) handle NonFinite => true | _ => false

  (* scale a coordinate by 2^k exactly *)
  fun pow2 k = Real.fromManExp { man = 1.0, exp = k }

  fun run () =
    let
      val () = Harness.section "orient2d"
      val () = Harness.checkInt "left turn" (1, o2 ((0.0, 0.0), (1.0, 0.0), (0.0, 1.0)))
      val () = Harness.checkInt "right turn" (~1, o2 ((0.0, 0.0), (0.0, 1.0), (1.0, 0.0)))
      val () = Harness.checkInt "collinear" (0, o2 ((0.0, 0.0), (1.0, 1.0), (3.0, 3.0)))
      val () = Harness.checkInt "a repeated point" (0, o2 ((2.0, 5.0), (2.0, 5.0), (7.0, 1.0)))
      val () = Harness.checkInt "one unit in the last place off the line"
                 (1, o2 ((0.0, 0.0), (1.0, 1.0), (2.0, 2.0 + 4.0 * u53)))
      val () = Harness.checkInt "one unit off, the other way"
                 (~1, o2 ((0.0, 0.0), (1.0, 1.0), (2.0 + 4.0 * u53, 2.0)))

      val () = Harness.section "orient2d on a grid of neighbouring doubles"
      (* a moves over 32 x 32 neighbouring doubles at (0.5, 0.5); b and c stay
         on the diagonal *)
      val b = (12.0, 12.0) and c = (24.0, 24.0)
      fun cell (i, j) = (0.5 + real i * u53, 0.5 + real j * u53)
      val cells = List.concat (List.tabulate (32, fn i => List.tabulate (32, fn j => (i, j))))
      val signs = map (fn ij => (ij, o2 (cell ij, b, c))) cells
      val () = Harness.checkInt "agrees with the integer oracle on all 1024"
                 (1024, length (List.filter (fn (ij, s) => s = orientOracle (cell ij, b, c)) signs))
      (* on the diagonal exactly when i = j *)
      val () = Harness.checkInt "32 exactly collinear"
                 (32, length (List.filter (fn (_, s) => s = 0) signs))
      val () = Harness.check "collinear exactly where i = j"
                 (List.all (fn ((i, j), s) => (s = 0) = (i = j)) signs)
      (* a above the diagonal (j > i) is to the left of b -> c *)
      val () = Harness.check "sign follows the side of the diagonal"
                 (List.all (fn ((i, j), s) => s = Int.sign (j - i)) signs)
      fun naive ij =
        let val v = cross (p (cell ij), p b, p c)
        in if v > 0.0 then 1 else if v < 0.0 then ~1 else 0 end
      val () = Harness.check "plain floating point gets some of them wrong"
                 (List.exists (fn (ij, s) => naive ij <> s) signs)
      val () = Harness.check "swapping two arguments flips every sign"
                 (List.all (fn (ij, s) => o2 (b, cell ij, c) = ~s) signs)
      val () = Harness.check "rotating the arguments keeps every sign"
                 (List.all (fn (ij, s) => o2 (b, c, cell ij) = s) signs)

      val () = Harness.section "inCircle"
      val () = Harness.checkInt "inside"
                 (1, ic ((0.0, 0.0), (2.0, 0.0), (0.0, 2.0), (1.0, 1.0)))
      val () = Harness.checkInt "outside"
                 (~1, ic ((0.0, 0.0), (2.0, 0.0), (0.0, 2.0), (3.0, 3.0)))
      val () = Harness.checkInt "on the circle"
                 (0, ic ((0.0, 0.0), (2.0, 0.0), (0.0, 2.0), (2.0, 2.0)))
      val () = Harness.checkInt "clockwise triangle reverses the sign"
                 (~1, ic ((0.0, 0.0), (0.0, 2.0), (2.0, 0.0), (1.0, 1.0)))
      val () = Harness.checkInt "a corner is on the circle"
                 (0, ic ((0.0, 0.0), (2.0, 0.0), (0.0, 2.0), (2.0, 0.0)))
      val () = Harness.checkInt "collinear triangle, point on the line"
                 (0, ic ((0.0, 0.0), (1.0, 1.0), (2.0, 2.0), (5.0, 5.0)))

      val () = Harness.section "inCircle on a grid of neighbouring doubles"
      (* (65,0), (0,65), (-65,0) and (63,16) lie on one circle exactly *)
      val ca = (65.0, 0.0) and cb = (0.0, 65.0) and cc = (~65.0, 0.0)
      val ux = 64.0 * u53 and uy = 32.0 * u53     (* units at 63 and at 16 *)
      fun dcell (i, j) = (63.0 + real i * ux, 16.0 + real j * uy)
      val dcells =
        List.concat (List.tabulate (17, fn i => List.tabulate (17, fn j => (i - 8, j - 8))))
      val dsigns = map (fn ij => (ij, ic (ca, cb, cc, dcell ij))) dcells
      val () = Harness.checkInt "agrees with the integer oracle on all 289"
                 (289, length (List.filter
                   (fn (ij, s) => s = inCircleOracle (ca, cb, cc, dcell ij)) dsigns))
      val () = Harness.checkInt "the unperturbed point is on the circle"
                 (0, ic (ca, cb, cc, dcell (0, 0)))
      val () = Harness.checkInt "strictly inside count"
                 (144, length (List.filter (fn (_, s) => s = 1) dsigns))
      val () = Harness.checkInt "strictly outside count"
                 (144, length (List.filter (fn (_, s) => s = ~1) dsigns))
      val () = Harness.check "moving inwards along x is inside, outwards outside"
                 (ic (ca, cb, cc, dcell (~1, 0)) = 1 andalso ic (ca, cb, cc, dcell (1, 0)) = ~1)
      val () = Harness.check "swapping two corners flips every sign"
                 (List.all (fn (ij, s) => ic (cb, ca, cc, dcell ij) = ~s) dsigns)
      val () = Harness.check "rotating the corners keeps every sign"
                 (List.all (fn (ij, s) => ic (cb, cc, ca, dcell ij) = s) dsigns)

      val () = Harness.section "predicates on a small integer grid"
      (* many exactly collinear and cocircular cases; the oracle is plain
         integer arithmetic *)
      val r = Gen.new 11
      fun ipt () = (Gen.below r 9, Gen.below r 9)
      fun rp (x, y) = (real x, real y)
      fun oInt ((ax, ay), (bx, by), (cx, cy)) =
        Int.sign ((bx - ax) * (cy - ay) - (by - ay) * (cx - ax))
      fun cInt ((ax, ay), (bx, by), (cx, cy), (dx, dy)) =
        let
          val ax = ax - dx and ay = ay - dy and bx = bx - dx and by = by - dy
          val cx = cx - dx and cy = cy - dy
          fun l (x, y) = x * x + y * y
        in
          Int.sign (l (ax, ay) * (bx * cy - cx * by) + l (bx, by) * (cx * ay - ax * cy)
                    + l (cx, cy) * (ax * by - bx * ay))
        end
      val quads = List.tabulate (3000, fn _ =>
        let val a = ipt () val b = ipt () val c = ipt () val d = ipt () in (a, b, c, d) end)
      val () = Harness.checkInt "orient2d agrees on 3000 triples"
                 (3000, length (List.filter
                   (fn (a, b, c, _) => o2 (rp a, rp b, rp c) = oInt (a, b, c)) quads))
      val () = Harness.checkInt "inCircle agrees on 3000 quadruples"
                 (3000, length (List.filter
                   (fn (a, b, c, d) => ic (rp a, rp b, rp c, rp d) = cInt (a, b, c, d)) quads))
      val () = Harness.check "the sample has collinear and cocircular cases"
                 (List.exists (fn (a, b, c, _) => oInt (a, b, c) = 0) quads
                  andalso List.exists (fn q as (a, b, c, _) => cInt q = 0 andalso oInt (a, b, c) <> 0) quads)

      val () = Harness.section "predicates at extreme scales"
      (* multiplying by a power of two is exact, so every sign must survive *)
      fun scaled k (x, y) = (x * pow2 k, y * pow2 k)
      fun sameOrient k =
        List.all (fn (ij, s) => o2 (scaled k (cell ij), scaled k b, scaled k c) = s) signs
      fun sameCircle k =
        List.all (fn (ij, s) =>
                    ic (scaled k ca, scaled k cb, scaled k cc, scaled k (dcell ij)) = s) dsigns
      val () = Harness.check "orient2d grid scaled by 2^900" (sameOrient 900)
      val () = Harness.check "orient2d grid scaled by 2^-900" (sameOrient (~900))
      val () = Harness.check "inCircle grid scaled by 2^900" (sameCircle 900)
      val () = Harness.check "inCircle grid scaled by 2^-900" (sameCircle (~900))
      val () = Harness.check "inCircle grid scaled by 2^300" (sameCircle 300)
      val () = Harness.check "inCircle grid scaled by 2^-300" (sameCircle (~300))
      (* scales at which the products of the floating-point evaluation fall
         among the subnormals and lose most of their digits: the error bound
         means nothing there, so these must go to integers *)
      val () = Harness.check "orient2d grid at every scale from 2^-540 to 2^-510"
                 (List.all (fn k => sameOrient (~540 + k)) (List.tabulate (31, fn k => k)))
      val () = Harness.check "inCircle grid at every scale from 2^-275 to 2^-255"
                 (List.all (fn k => sameCircle (~275 + k)) (List.tabulate (21, fn k => k)))
      (* Found by search: at this scale the two products differ in their last
         subnormal digit the wrong way round, and a bound computed from them
         rounds to zero, so a filter without its range check answers ~1. *)
      val wa = (0.5 + 49.0 * u53, 0.5 + 7.0 * u53)
      val wb = (12.0 + 1088.0 * u53, 7.0 + 896.0 * u53)
      val wc = (23.5 + 2272.0 * u53, 13.5 + 1872.0 * u53)
      val () = Harness.checkInt "the oracle's sign for a near-collinear triple"
                 (1, orientOracle (wa, wb, wc))
      val () = Harness.checkInt "orient2d agrees at unit scale" (1, o2 (wa, wb, wc))
      val () = Harness.checkInt "and at 2^-517, where the products are subnormal"
                 (1, o2 (scaled (~517) wa, scaled (~517) wb, scaled (~517) wc))
      (* subnormal coordinates: small integers times 2^-1070 *)
      val s = scaled (~1070)
      val () = Harness.checkInt "subnormal, collinear"
                 (0, o2 (s (0.0, 0.0), s (3.0, 1.0), s (6.0, 2.0)))
      val () = Harness.checkInt "subnormal, left turn"
                 (1, o2 (s (0.0, 0.0), s (3.0, 1.0), s (6.0, 3.0)))
      val () = Harness.checkInt "subnormal, on the circle"
                 (0, ic (s (0.0, 0.0), s (2.0, 0.0), s (0.0, 2.0), s (2.0, 2.0)))
      val () = Harness.checkInt "subnormal, inside"
                 (1, ic (s (0.0, 0.0), s (2.0, 0.0), s (0.0, 2.0), s (1.0, 1.0)))
      (* far apart in magnitude: the tiny offset decides *)
      val big = pow2 1000 and small = pow2 (~1000)
      val () = Harness.checkInt "huge and tiny coordinates together"
                 (1, o2 ((0.0, 0.0), (big, 0.0), (big, small)))
      val () = Harness.checkInt "tiny triangle, huge point outside its circle"
                 (~1, ic ((0.0, 0.0), (small, 0.0), (0.0, small), (big, big)))
      val () = Harness.checkInt "huge triangle, tiny point inside its circle"
                 (1, ic ((big, 0.0), (0.0, big), (~big, 0.0), (small, small)))
      val () = Harness.checkInt "huge triangle, tiny point outside its circle"
                 (~1, ic ((0.0, 0.0), (big, 0.0), (0.0, big), (~small, ~small)))

      val () = Harness.section "predicates and non-finite input"
      val nan = 0.0 / 0.0 and inf = 1.0 / 0.0
      val () = Harness.check "orient2d with NaN raises NonFinite"
                 (raisesNonFinite (fn () => o2 ((0.0, 0.0), (1.0, nan), (2.0, 2.0))))
      val () = Harness.check "orient2d with infinity raises NonFinite"
                 (raisesNonFinite (fn () => o2 ((0.0, 0.0), (inf, 1.0), (2.0, 2.0))))
      val () = Harness.check "inCircle with NaN raises NonFinite"
                 (raisesNonFinite (fn () => ic ((0.0, 0.0), (1.0, 0.0), (0.0, 1.0), (nan, 0.0))))
      val () = Harness.check "inCircle with infinity raises NonFinite"
                 (raisesNonFinite (fn () => ic ((0.0, 0.0), (1.0, 0.0), (~inf, 1.0), (0.0, 0.0))))
    in
      ()
    end
end

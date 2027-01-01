(* gen.sml -- seeded point clouds for the property tests.

   A 32-bit linear congruential generator (the constants of Numerical Recipes'
   `ranqd1`), written on Word32 so that it wraps the same way on every
   compiler. Only the top bits are used. *)

structure Gen =
struct
  type rng = Word32.word ref

  fun new (seed : int) : rng = ref (Word32.fromInt seed)

  fun next (r : rng) : Word32.word =
    (r := !r * 0w1664525 + 0w1013904223; !r)

  (* uniform in 0 .. k-1, for k up to 65536 *)
  fun below (r : rng) (k : int) : int =
    Word32.toInt (Word32.mod (Word32.>> (next r, 0w16), Word32.fromInt k))

  (* a multiple of 2^-16 in [0, 1) *)
  fun unit (r : rng) : real = real (below r 65536) / 65536.0

  fun pt (x, y) = Geom2D.pt (x, y)

  fun list (n : int) (f : int -> 'a) : 'a list = List.tabulate (n, f)

  (* n points uniform in the square [0, s) x [0, s) *)
  fun uniform r s n = list n (fn _ => let val x = unit r val y = unit r in pt (s * x, s * y) end)

  (* n points on the integer grid 0 .. k-1 squared: many repeats, many
     collinear and cocircular groups *)
  fun grid r k n =
    list n (fn _ => let val x = below r k val y = below r k in pt (real x, real y) end)

  (* n points on a circle of integer radius around the origin, picked among
     the exact lattice points of the 5-12-13 and 3-4-5 families scaled to 65 *)
  val onCircle65 =
    [(65, 0), (63, 16), (60, 25), (56, 33), (52, 39), (39, 52), (33, 56),
     (25, 60), (16, 63), (0, 65)]
  fun cocircular r n =
    let
      val base = Vector.fromList onCircle65
      fun pick () =
        let
          val (x, y) = Vector.sub (base, below r (Vector.length base))
          val sx = if below r 2 = 0 then 1 else ~1
          val sy = if below r 2 = 0 then 1 else ~1
        in pt (real (sx * x), real (sy * y)) end
    in list n (fn _ => pick ()) end

  (* n points within a few units in the last place of the line y = x / 3.
     The unit is written as a quotient: Poly/ML reads the decimal for 2^-55
     one unit out. *)
  val tiny = 1.0 / 36028797018963968.0
  fun nearLine r n =
    list n (fn _ =>
      let
        val x = unit r
        val k = below r 5 - 2
        val y = x / 3.0
      in pt (x, y + real k * tiny) end)

  (* A star-shaped polygon with n vertices around (cx, cy): simple, counter-
     clockwise, usually not convex. Angles are equally spaced; the directions
     come from a fixed table of exact unit-ish vectors so that no sine is
     needed. *)
  fun star r (cx, cy) n =
    let
      (* direction k of 4m: walk the boundary of the square [-1,1]^2 *)
      fun dir (k, m) =
        let
          val side = k div m and t = real (k mod m) / real m
          val u = 2.0 * t - 1.0
        in
          case side of
            0 => (1.0, u)
          | 1 => (~u, 1.0)
          | 2 => (~1.0, ~u)
          | _ => (u, ~1.0)
        end
      val m = (n + 3) div 4
      val total = 4 * m
    in
      list total (fn k =>
        let
          val (dx, dy) = dir (k, m)
          val rad = 0.25 + 0.75 * unit r
        in pt (cx + rad * dx, cy + rad * dy) end)
    end

  (* x * 2^40 as an integer: exact for the seeded points above, which are
     multiples of 2^-16 or so, and within 2^-40 for the rest. *)
  fun fixed (x : real) : IntInf.int =
    Real.toLargeInt IEEEReal.TO_ZERO (x * 1099511627776.0)
  fun fixedPt q = (fixed (Geom2D.px q), fixed (Geom2D.py q))

  (* n / d as a real, for n and d within the range of one *)
  fun ratio (n : IntInf.int, d : IntInf.int) : real =
    Real.fromLargeInt n / Real.fromLargeInt d

  (* Distance from q to the segment a-b, worked out in integers up to one last
     division and square root: an oracle for `distPointSegment`. *)
  fun segmentDistance (q, a, b) : real =
    let
      val (qx, qy) = fixedPt q and (ax, ay) = fixedPt a and (bx, by) = fixedPt b
      val dx = bx - ax and dy = by - ay
      val along = (qx - ax) * dx + (qy - ay) * dy
      val len2 = dx * dx + dy * dy
      fun square (x, y) : IntInf.int = x * x + y * y
      val (n, d) =
        if along <= 0 then (square (qx - ax, qy - ay), 1)
        else if along >= len2 then (square (qx - bx, qy - by), 1)
        else let val c = dx * (qy - ay) - dy * (qx - ax) in (c * c, len2) end
    in Math.sqrt (ratio (n, d)) / 1099511627776.0 end

  (* exact bits of a real, for comparing results across compilers *)
  fun bits (x : real) : string =
    if Real.isNan x then "nan"
    else if not (Real.isFinite x) then (if x > 0.0 then "inf" else "-inf")
    else
      let
        val {man, exp} = Real.toManExp x
        val m = Real.toLargeInt IEEEReal.TO_ZERO (man * 9007199254740992.0)
      in
        if m = 0 then "0"
        else (if m < 0 then "-" else "") ^ IntInf.fmt StringCvt.HEX (IntInf.abs m)
             ^ "p" ^ (if exp < 0 then "-" else "") ^ Int.toString (Int.abs exp)
      end

  (* A running checksum of strings (Fletcher-style, mod 65521, on Word32). *)
  fun checksum (ss : string list) : string =
    let
      fun add (c, (a, b)) =
        let val a = Word32.mod (a + Word32.fromInt (Char.ord c), 0w65521)
        in (a, Word32.mod (b + a, 0w65521)) end
      fun addS (s, acc) = CharVector.foldl add (add (#"|", acc)) s
      val (a, b) = foldl addS (0w1, 0w0) ss
    in Word32.fmt StringCvt.HEX (Word32.orb (Word32.<< (b, 0w16), a)) end
end

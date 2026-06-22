(* support.sml -- shared helpers for the sml-geom2d tests.

   Geometry is floating point, so real comparisons go through an explicit
   epsilon (`approx`) rather than `=`/`Real.toString` (which differ between
   compilers). Combinatorial facts -- hull vertex order, triangle index
   triples, clipped vertex counts -- are pinned exactly with the integer/list
   checks from the harness. *)

structure Support =
struct
  open Geom2D

  val eps = 1E~9

  fun approx (a, b) = Real.abs (a - b) <= eps
  fun approxTol tol (a, b) = Real.abs (a - b) <= tol

  fun checkApprox name (expected, actual) =
    Harness.check name (approx (expected, actual))

  (* A point equals an (x, y) pair within eps. *)
  fun checkPoint name ((ex, ey), p) =
    Harness.check name (approx (ex, px p) andalso approx (ey, py p))

  (* A list of points equals a list of (x, y) pairs, in order, within eps. *)
  fun checkPoints name (expected, actual) =
    let
      fun eq ([], []) = true
        | eq ((ex, ey) :: es, p :: ps) =
            approx (ex, px p) andalso approx (ey, py p) andalso eq (es, ps)
        | eq _ = false
    in Harness.check name (eq (expected, actual)) end

  fun p (x, y) = pt (x, y)
end

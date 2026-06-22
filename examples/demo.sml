(* demo.sml

   A deterministic tour of `sml-geom2d`: take a fixed point set, compute its
   convex hull and a Delaunay triangulation, render an ASCII scatter of the
   points + hull, and list the hull vertices, triangles, area and centroid.

   The full report is printed to stdout AND written verbatim to
   assets/hull.txt, so the committed asset is byte-identical under MLton and
   Poly/ML. Build and run with `make example`. *)

structure G = Geom2D

(* Real formatting that is byte-identical across compilers (always a decimal
   point; leading "-" rather than SML's "~"). *)
fun fmt k x = Real.fmt (StringCvt.FIX (SOME k)) x
fun fmtD k x =
  let val s = fmt k x
  in if String.isPrefix "~" s then "-" ^ String.extract (s, 1, NONE) else s end

val buf = ref []
fun line s = buf := (s ^ "\n") :: !buf
fun emit () = String.concat (List.rev (!buf))

(* A fixed point set (a wedge of a disc-ish scatter). *)
val raw =
  [(0, 0), (8, 0), (10, 4), (7, 9), (2, 10), (~2, 6),
   (3, 3), (5, 5), (6, 2), (1, 5), (4, 7), (8, 6)]
val points = map (fn (a, b) => G.pt (real a, real b)) raw

val hull = G.convexHull points
val tris = G.delaunay points

fun showPt p = "(" ^ fmtD 1 (G.px p) ^ ", " ^ fmtD 1 (G.py p) ^ ")"

val () = line "=== sml-geom2d demo ==========================================="
val () = line ""
val () = line ("Point set (" ^ Int.toString (length points) ^ " points):")
val () = line ("  " ^ String.concatWith "  " (map showPt points))
val () = line ""

val () = line "Convex hull (Andrew's monotone chain, canonical CCW order):"
val () = line ("  " ^ String.concatWith " -> " (map showPt hull))
val () = line ("  vertices = " ^ Int.toString (length hull)
               ^ "   area = " ^ fmtD 2 (G.area hull)
               ^ "   centroid = " ^ showPt (G.centroid hull))
val () = line ""

val () = line "ASCII scatter  ( o = point,  # = hull vertex,  * = hull edge ):"
val () = line ""
val () = line (G.renderHull { points = points, cols = 48, rows = 20 })

val () = line "Delaunay triangulation (Bowyer-Watson, canonical index order):"
val parr = Vector.fromList points
fun ix i = Vector.sub (parr, i)
val () =
  List.app
    (fn (a, b, c) =>
       line ("  [" ^ Int.toString a ^ ", " ^ Int.toString b ^ ", "
             ^ Int.toString c ^ "]  "
             ^ showPt (ix a) ^ " " ^ showPt (ix b) ^ " " ^ showPt (ix c)))
    tris
val () = line ("  triangles = " ^ Int.toString (length tris)
               ^ "   empty-circumcircle property holds = "
               ^ Bool.toString (G.isDelaunay points))
val () = line ""
val () = line "==============================================================="

val output = emit ()
val () = print output

(* Persist the byte-identical asset. *)
val () =
  let val os = TextIO.openOut "assets/hull.txt"
  in TextIO.output (os, output); TextIO.closeOut os end

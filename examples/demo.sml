(* demo.sml

   A deterministic tour of `sml-geom2d`: take a fixed point set, compute its
   convex hull and a Delaunay triangulation, render an ASCII scatter of the
   points + hull, and list the hull vertices, triangles, area and centroid;
   then the polygon queries, the exact predicates, `segmentHit`, and the fast
   Delaunay with the tools that work on its triangle list.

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

(* ---- exact predicates, polygon queries, triangulation tools ----------- *)

val fast = G.delaunayFast points
val edges = G.delaunayEdges fast
val hullEdges =
  foldl (fn ((a, b, c), n) =>
           n + (if a < 0 then 1 else 0) + (if b < 0 then 1 else 0) + (if c < 0 then 1 else 0))
        0 (G.triangleNeighbours fast)
val centre = G.pt (5.0, 5.0)
fun hitText G.NoHit = "no hit"
  | hitText (G.Point q) = "point " ^ G.pointToStringFix 2 q
  | hitText (G.Overlap (a, b)) =
      "overlap " ^ G.pointToStringFix 2 a ^ " .. " ^ G.pointToStringFix 2 b
fun seg (a, b, c, d) =
  G.segmentHit ((G.pt a, G.pt b), (G.pt c, G.pt d))

val () = line "Polygon queries on the hull:"
val () = line ("  convex = " ^ Bool.toString (G.isConvex hull)
               ^ "   counter-clockwise = " ^ Bool.toString (G.isCCW hull)
               ^ "   simple = " ^ Bool.toString (G.isSimple hull))
val () = line ("  perimeter = " ^ fmtD 2 (G.perimeter hull)
               ^ (case G.boundingBox hull of
                    SOME (lo, hi) => "   bounding box = " ^ showPt lo ^ " .. " ^ showPt hi
                  | NONE => ""))
val () = line ("  winding number around " ^ showPt centre ^ " = "
               ^ Int.toString (G.windingNumber hull centre)
               ^ "   distance from there to the boundary = "
               ^ fmtD 2 (G.distPointPolygon hull centre))
val () = line ""
val () = line "Exact predicates (no tolerance):"
val tiny = 1.0 / 4503599627370496.0          (* 2^-52 *)
val () = line ("  orient2d (0,0) (1,1) (2,2)         = "
               ^ Int.toString (G.orient2d (G.pt (0.0, 0.0), G.pt (1.0, 1.0), G.pt (2.0, 2.0))))
val () = line ("  orient2d (0,0) (1,1) (2,2 + 2^-51) = "
               ^ Int.toString (G.orient2d (G.pt (0.0, 0.0), G.pt (1.0, 1.0), G.pt (2.0, 2.0 + 2.0 * tiny))))
val () = line ("  inCircle (65,0) (0,65) (-65,0) (63,16)         = "
               ^ Int.toString (G.inCircle (G.pt (65.0, 0.0), G.pt (0.0, 65.0), G.pt (~65.0, 0.0), G.pt (63.0, 16.0))))
val () = line ("  inCircle (65,0) (0,65) (-65,0) (63,16 - 2^-49) = "
               ^ Int.toString (G.inCircle (G.pt (65.0, 0.0), G.pt (0.0, 65.0), G.pt (~65.0, 0.0),
                                           G.pt (63.0, 16.0 - 8.0 * tiny))))
val () = line ""
val () = line "Segment hits:"
val () = line ("  (0,0)-(4,4) with (0,4)-(4,0): " ^ hitText (seg ((0.0, 0.0), (4.0, 4.0), (0.0, 4.0), (4.0, 0.0))))
val () = line ("  (0,0)-(4,0) with (1,0)-(6,0): " ^ hitText (seg ((0.0, 0.0), (4.0, 0.0), (1.0, 0.0), (6.0, 0.0))))
val () = line ("  (0,0)-(4,0) with (4,0)-(6,3): " ^ hitText (seg ((0.0, 0.0), (4.0, 0.0), (4.0, 0.0), (6.0, 3.0))))
val () = line ("  (0,0)-(4,0) with (5,0)-(6,0): " ^ hitText (seg ((0.0, 0.0), (4.0, 0.0), (5.0, 0.0), (6.0, 0.0))))
val () = line ""
val () = line "Fast exact Delaunay and the tools on its triangle list:"
val () = line ("  delaunayFast gives the same " ^ Int.toString (length fast)
               ^ " triangles = " ^ Bool.toString (fast = tris))
val () = line ("  isDelaunayTriangulation = "
               ^ Bool.toString (G.isDelaunayTriangulation points fast)
               ^ "   with one triangle removed = "
               ^ Bool.toString (G.isDelaunayTriangulation points (tl fast)))
val () = line ("  edges = " ^ Int.toString (length edges)
               ^ "   of them on the hull = " ^ Int.toString hullEdges)
val () =
  case fast of
    (a, b, c) :: _ =>
      (case (G.circumcenter (ix a, ix b, ix c), G.circumradius (ix a, ix b, ix c)) of
         (SOME q, SOME rad) =>
           line ("  circumcircle of [" ^ Int.toString a ^ ", " ^ Int.toString b ^ ", "
                 ^ Int.toString c ^ "]: centre " ^ G.pointToStringFix 2 q
                 ^ "  radius " ^ fmtD 2 rad)
       | _ => ())
  | [] => ()
val () = line ""
val () = line "==============================================================="

val output = emit ()
val () = print output

(* Persist the byte-identical asset. *)
val () =
  let val os = TextIO.openOut "assets/hull.txt"
  in TextIO.output (os, output); TextIO.closeOut os end

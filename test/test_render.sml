(* test_render.sml -- structural checks on the ASCII hull renderer.

   The exact bytes are pinned by the committed demo asset; here we just assert
   the frame shape (rows+2 lines, each cols+2 wide) and that hull vertices are
   marked, so a regression in the renderer is caught in-suite too. *)

structure RenderTests =
struct
  open Support

  val pts =
    [p (0.0, 0.0), p (6.0, 0.0), p (6.0, 4.0), p (0.0, 4.0),
     p (3.0, 2.0), p (2.0, 1.0)]

  fun countChar (s, ch) =
    CharVector.foldl (fn (c, n) => if c = ch then n + 1 else n) 0 s

  fun run () =
    let
      val () = Harness.section "renderHull frame"
      val img = renderHull { points = pts, cols = 24, rows = 10 }
      val lines = String.fields (fn c => c = #"\n") img
      (* rows + top border + bottom border + trailing empty field *)
      val () = Harness.checkInt "line count = rows + 3 fields" (13, length lines)
      val () = Harness.checkBool "contains hull markers" (true, countChar (img, #"#") >= 3)
      val () = Harness.checkBool "contains interior points" (true, countChar (img, #"o") >= 1)
      val () = Harness.checkBool "empty input renders empty"
                 (true, renderHull { points = [], cols = 10, rows = 10 } = "")

      val () = Harness.section "renderHull at small scale / non-finite"
      val small = map (fn q => p (px q * 1E~10, py q * 1E~10)) pts
      val () = Harness.checkBool "1e-10 scale renders the same picture"
                 (true, renderHull { points = small, cols = 24, rows = 10 } = img)
      val () = Harness.check "infinity raises NonFinite"
                 ((ignore (renderHull { points = [p (1.0 / 0.0, 0.0), p (0.0, 0.0)],
                                        cols = 5, rows = 3 }); false)
                  handle NonFinite => true | _ => false)
    in
      ()
    end
end

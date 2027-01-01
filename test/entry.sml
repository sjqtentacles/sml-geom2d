(* entry.sml -- runs every suite and exits with a status code. *)

fun runAllSuites () =
  ( Harness.reset ()
  ; PrimitiveTests.run ()
  ; PolygonTests.run ()
  ; HullTests.run ()
  ; DelaunayTests.run ()
  ; ClipTests.run ()
  ; RenderTests.run ()
  ; ExactTests.run ()
  ; QueryTests.run ()
  ; TriangulationTests.run ()
  ; PinTests.run ()
  ; PropertyTests.run ()
  ; Harness.run () )

fun main () =
  OS.Process.exit
    (if runAllSuites () then OS.Process.success else OS.Process.failure)

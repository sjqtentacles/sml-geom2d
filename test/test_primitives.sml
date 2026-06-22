(* test_primitives.sml -- orientation cross product and segment intersection.

   Reference values are hand-computed on small integer coordinates:
     cross((0,0),(1,0),(0,1)) = 1  (counter-clockwise)
     segments (0,0)-(2,2) and (0,2)-(2,0) cross at exactly (1,1). *)

structure PrimitiveTests =
struct
  open Support

  fun run () =
    let
      val () = Harness.section "cross product / orientation"
      val () = checkApprox "cross CCW = 1" (1.0, cross (p (0.0, 0.0), p (1.0, 0.0), p (0.0, 1.0)))
      val () = checkApprox "cross CW = -1" (~1.0, cross (p (0.0, 0.0), p (0.0, 1.0), p (1.0, 0.0)))
      val () = checkApprox "cross collinear = 0" (0.0, cross (p (0.0, 0.0), p (1.0, 1.0), p (2.0, 2.0)))
      val () = Harness.check "orientation CCW"
                 (orientation (p (0.0, 0.0), p (1.0, 0.0), p (0.0, 1.0)) = CounterClockwise)
      val () = Harness.check "orientation CW"
                 (orientation (p (0.0, 0.0), p (0.0, 1.0), p (1.0, 0.0)) = Clockwise)
      val () = Harness.check "orientation collinear"
                 (orientation (p (0.0, 0.0), p (2.0, 2.0), p (5.0, 5.0)) = Collinear)

      val () = Harness.section "segmentsIntersect (true cases)"
      val () = Harness.checkBool "proper X crossing"
                 (true, segmentsIntersect ((p (0.0, 0.0), p (2.0, 2.0)), (p (0.0, 2.0), p (2.0, 0.0))))
      val () = Harness.checkBool "shared endpoint"
                 (true, segmentsIntersect ((p (0.0, 0.0), p (1.0, 0.0)), (p (1.0, 0.0), p (2.0, 0.0))))
      val () = Harness.checkBool "collinear overlap"
                 (true, segmentsIntersect ((p (0.0, 0.0), p (2.0, 0.0)), (p (1.0, 0.0), p (3.0, 0.0))))
      val () = Harness.checkBool "T junction (touch)"
                 (true, segmentsIntersect ((p (0.0, 0.0), p (2.0, 0.0)), (p (1.0, 0.0), p (1.0, 2.0))))

      val () = Harness.section "segmentsIntersect (false cases)"
      val () = Harness.checkBool "parallel apart"
                 (false, segmentsIntersect ((p (0.0, 0.0), p (1.0, 0.0)), (p (0.0, 1.0), p (1.0, 1.0))))
      val () = Harness.checkBool "collinear disjoint"
                 (false, segmentsIntersect ((p (0.0, 0.0), p (1.0, 0.0)), (p (2.0, 0.0), p (3.0, 0.0))))
      val () = Harness.checkBool "skew non-crossing"
                 (false, segmentsIntersect ((p (0.0, 0.0), p (1.0, 1.0)), (p (2.0, 0.0), p (3.0, 1.0))))

      val () = Harness.section "segmentIntersection (point)"
      val () =
        (case segmentIntersection ((p (0.0, 0.0), p (2.0, 2.0)), (p (0.0, 2.0), p (2.0, 0.0))) of
           SOME q => checkPoint "X crossing at (1,1)" ((1.0, 1.0), q)
         | NONE => Harness.check "X crossing at (1,1)" false)
      val () =
        (case segmentIntersection ((p (0.0, 0.0), p (4.0, 4.0)), (p (0.0, 4.0), p (4.0, 0.0))) of
           SOME q => checkPoint "X crossing at (2,2)" ((2.0, 2.0), q)
         | NONE => Harness.check "X crossing at (2,2)" false)
      val () = Harness.check "parallel -> NONE"
                 (not (isSome (segmentIntersection ((p (0.0, 0.0), p (1.0, 0.0)), (p (0.0, 1.0), p (1.0, 1.0))))))
      val () = Harness.check "non-overlapping -> NONE"
                 (not (isSome (segmentIntersection ((p (0.0, 0.0), p (1.0, 0.0)), (p (2.0, 2.0), p (3.0, 3.0))))))
    in
      ()
    end
end

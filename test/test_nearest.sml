(* test_nearest.sml -- nearest-rectangle queries with a brute-force cross-check.

   Same twelve-rectangle set. Distance ties break toward the lowest id, exactly
   matching the brute-force scan. *)

structure NearestTests =
struct
  open Support
  structure R = RTree

  val rects =
    [ R.box (0.0,0.0,2.0,2.0), R.box (3.0,3.0,5.0,5.0), R.box (6.0,6.0,8.0,8.0)
    , R.box (1.0,5.0,3.0,7.0), R.box (5.0,1.0,7.0,3.0), R.box (8.0,2.0,10.0,4.0)
    , R.box (2.0,8.0,4.0,10.0), R.box (9.0,9.0,11.0,11.0), R.box (4.0,4.0,6.0,6.0)
    , R.box (7.0,0.0,9.0,2.0), R.box (0.0,9.0,2.0,11.0), R.box (10.0,5.0,12.0,7.0) ]

  val tree = R.fromList (List.map (fn b => (b, ())) rects)

  fun idOf NONE = ~1
    | idOf (SOME e) = #id e

  fun run () =
    let
      val () = Harness.section "nearest rectangle (known answers)"
      val () = Harness.checkInt "point inside rect 11 -> id 11"
                 (11, idOf (R.nearest (11.5, 6.0) tree))
      val () = Harness.checkInt "point at (9,5): rects 5 and 11 tie, lower id 5"
                 (5, idOf (R.nearest (9.0, 5.0) tree))
      val () = checkApprox "that tie distance = 1.0"
                 (1.0,
                  case R.nearest (9.0,5.0) tree of
                    SOME e => R.pointDist ((9.0,5.0), #box e) | NONE => ~1.0)
      val () = Harness.checkInt "far corner point -> id 0"
                 (0, idOf (R.nearest (~3.0, ~3.0) tree))
      val () = Harness.checkBool "empty tree nearest = NONE"
                 (true, not (isSome (R.nearest (0.0,0.0) R.empty)))
      val nan = 0.0 / 0.0
      val () = checkBoxExn "nearest rejects NaN" (fn () => R.nearest (nan,nan) tree)
      val () = checkBoxExn "nearest rejects NaN on an empty tree"
                 (fn () => R.nearest (0.0,nan) R.empty)
      val () = checkBoxExn "atPoint rejects NaN" (fn () => R.atPoint (nan,0.0) tree)
      fun two (a, b) =
        idOf (R.nearest (0.0,0.0) (R.fromList [(R.point (a, 0.0), ()), (R.point (b, 0.0), ())]))
      val () = Harness.checkInt "nearest at 1E200 is not a false tie" (1, two (3E200, 2E200))
      val () = Harness.checkInt "nearest at 1E~200 is not a false tie" (1, two (3E~200, 2E~200))

      val () = Harness.section "nearest cross-check vs brute force (300 points)"
      val pts = queryPoints (300, 0w99887766)
      val ok =
        List.all
          (fn p => SOME (idOf (R.nearest p tree)) = bruteNearest p rects) pts
      val () = Harness.checkBool "nearest matches brute force on all" (true, ok)
    in
      ()
    end
end

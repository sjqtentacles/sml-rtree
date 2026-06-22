(* test_search.sml -- overlap, containment, and point queries.

   Known answers on the twelve-rectangle set, then cross-checks of all three
   query kinds against brute-force filters over 300 deterministic query boxes
   and points. *)

structure SearchTests =
struct
  open Support
  structure R = RTree

  val rects =
    [ R.box (0.0,0.0,2.0,2.0), R.box (3.0,3.0,5.0,5.0), R.box (6.0,6.0,8.0,8.0)
    , R.box (1.0,5.0,3.0,7.0), R.box (5.0,1.0,7.0,3.0), R.box (8.0,2.0,10.0,4.0)
    , R.box (2.0,8.0,4.0,10.0), R.box (9.0,9.0,11.0,11.0), R.box (4.0,4.0,6.0,6.0)
    , R.box (7.0,0.0,9.0,2.0), R.box (0.0,9.0,2.0,11.0), R.box (10.0,5.0,12.0,7.0) ]

  val tree = R.fromList (List.map (fn b => (b, ())) rects)

  fun run () =
    let
      val () = Harness.section "overlap search (known answers)"
      val () = Harness.checkIntList "search (4,4)-(7,7) overlaps ids 1,2,8"
                 ([1,2,8], idsOf (R.search (R.box (4.0,4.0,7.0,7.0)) tree))
      val () = Harness.checkIntList "search whole plane overlaps everything"
                 ([0,1,2,3,4,5,6,7,8,9,10,11],
                  idsOf (R.search (R.box (~5.0,~5.0,20.0,20.0)) tree))
      val () = Harness.checkIntList "search empty region -> []"
                 ([], idsOf (R.search (R.box (13.0,13.0,15.0,15.0)) tree))

      val () = Harness.section "containment query (known answers)"
      val () = Harness.checkIntList "containedIn (0,0)-(6,6) = ids 0,1,8"
                 ([0,1,8], idsOf (R.containedIn (R.box (0.0,0.0,6.0,6.0)) tree))

      val () = Harness.section "point stab query (known answers)"
      val () = Harness.checkIntList "atPoint (4.5,4.5) = ids 1,8"
                 ([1,8], idsOf (R.atPoint (4.5, 4.5) tree))
      val () = Harness.checkIntList "atPoint in a gap = []"
                 ([], idsOf (R.atPoint (2.5, 2.5) tree))

      val () = Harness.section "search cross-check vs brute force (300 boxes)"
      val boxes = queryBoxes (300, 0w20260621)
      val searchOk =
        List.all (fn q => idsOf (R.search q tree) = bruteSearch q rects) boxes
      val () = Harness.checkBool "overlap search matches brute force on all"
                 (true, searchOk)
      val containOk =
        List.all (fn q => idsOf (R.containedIn q tree) = bruteContained q rects)
                 boxes
      val () = Harness.checkBool "containment matches brute force on all"
                 (true, containOk)

      val () = Harness.section "point stab cross-check (300 points)"
      val pts = queryPoints (300, 0w13572468)
      val atOk =
        List.all (fn p => idsOf (R.atPoint p tree) = bruteAtPoint p rects) pts
      val () = Harness.checkBool "atPoint matches brute force on all"
                 (true, atOk)
    in
      ()
    end
end

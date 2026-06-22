(* test_box.sml -- box algebra and tree metadata invariants.

   Fixed dataset: twelve rectangles whose overall MBR is (0,0)-(12,11). *)

structure BoxTests =
struct
  open Support
  structure R = RTree

  val rects =
    [ R.box (0.0,0.0,2.0,2.0)     (* 0  *)
    , R.box (3.0,3.0,5.0,5.0)     (* 1  *)
    , R.box (6.0,6.0,8.0,8.0)     (* 2  *)
    , R.box (1.0,5.0,3.0,7.0)     (* 3  *)
    , R.box (5.0,1.0,7.0,3.0)     (* 4  *)
    , R.box (8.0,2.0,10.0,4.0)    (* 5  *)
    , R.box (2.0,8.0,4.0,10.0)    (* 6  *)
    , R.box (9.0,9.0,11.0,11.0)   (* 7  *)
    , R.box (4.0,4.0,6.0,6.0)     (* 8  *)
    , R.box (7.0,0.0,9.0,2.0)     (* 9  *)
    , R.box (0.0,9.0,2.0,11.0)    (* 10 *)
    , R.box (10.0,5.0,12.0,7.0) ] (* 11 *)

  val tree = R.fromList (List.map (fn b => (b, ())) rects)

  fun run () =
    let
      val () = Harness.section "box algebra"
      val () = checkApprox "area (0,0,2,3) = 6"
                 (6.0, R.area (R.box (0.0,0.0,2.0,3.0)))
      val () = checkApprox "point has zero area"
                 (0.0, R.area (R.point (4.0, 5.0)))
      val () = Harness.checkBool "overlap: touching edges count"
                 (true, R.overlaps (R.box (0.0,0.0,2.0,2.0),
                                    R.box (2.0,2.0,4.0,4.0)))
      val () = Harness.checkBool "no overlap when separated"
                 (false, R.overlaps (R.box (0.0,0.0,1.0,1.0),
                                     R.box (2.0,2.0,3.0,3.0)))
      val () = Harness.checkBool "contains: strict superset"
                 (true, R.contains (R.box (0.0,0.0,4.0,4.0),
                                    R.box (1.0,1.0,3.0,3.0)))
      val () = Harness.checkBool "not contains when poking out"
                 (false, R.contains (R.box (0.0,0.0,4.0,4.0),
                                     R.box (1.0,1.0,5.0,3.0)))
      val () = checkBox "union is the bounding box"
                 (R.box (0.0,0.0,4.0,4.0),
                  R.union (R.box (0.0,0.0,1.0,1.0), R.box (3.0,3.0,4.0,4.0)))
      val () = checkApprox "enlargement of (0,0,2,2) by (3,3,4,4) = 12"
                 (12.0, R.enlargement (R.box (0.0,0.0,2.0,2.0),
                                       R.box (3.0,3.0,4.0,4.0)))
      val () = checkApprox "pointDist inside = 0"
                 (0.0, R.pointDist ((1.0,1.0), R.box (0.0,0.0,2.0,2.0)))
      val () = checkApprox "pointDist to corner = sqrt 2"
                 (Math.sqrt 2.0,
                  R.pointDist ((3.0,3.0), R.box (0.0,0.0,2.0,2.0)))
      val () = Harness.checkRaises "malformed box raises Box"
                 (fn () => R.box (5.0,0.0,1.0,2.0))

      val () = Harness.section "tree metadata"
      val () = Harness.checkBool "empty tree isEmpty" (true, R.isEmpty R.empty)
      val () = Harness.checkBool "empty tree mbr = NONE"
                 (true, not (isSome (R.mbr R.empty)))
      val () = Harness.checkInt "size = 12" (12, R.size tree)
      val () = Harness.checkBool "non-empty" (false, R.isEmpty tree)
      val () = Harness.checkIntList "entries are ids 0..11 in order"
                 ([0,1,2,3,4,5,6,7,8,9,10,11], idsOf (R.entries tree))

      val () = Harness.section "root MBR"
      val rootMbr = valOf (R.mbr tree)
      val () = checkBox "root MBR = (0,0,12,11)"
                 (R.box (0.0,0.0,12.0,11.0), rootMbr)
      val () = Harness.checkBool "root MBR contains every entry box"
                 (true, List.all (fn e => R.contains (rootMbr, #box e))
                                 (R.entries tree))

      val () = Harness.section "level structure"
      val levels = R.levelMBRs tree
      val () = Harness.checkInt "number of levels = depth"
                 (R.depth tree, List.length levels)
      val () = Harness.checkInt "top level is a single root MBR"
                 (1, List.length (hd levels))
      val () = checkBox "top level MBR = root MBR"
                 (rootMbr, hd (hd levels))
      val () = Harness.checkBool "empty tree has no levels"
                 (true, List.null (R.levelMBRs R.empty))
    in
      ()
    end
end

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

      val () = Harness.section "non-finite and huge coordinates"
      val nan = 0.0 / 0.0
      val inf = Real.posInf
      val unit4 =
        [ R.box (1.0,0.0,2.0,1.0), R.box (2.0,0.0,3.0,1.0)
        , R.box (3.0,0.0,4.0,1.0), R.box (4.0,0.0,5.0,1.0) ]
      fun build bs = R.fromList (List.map (fn b => (b, ())) bs)
      val () = Harness.checkIntList "leaf split with an infinite box"
                 ([0,1,2,3,4],
                  (idsOf (R.entries (build (R.box (0.0,0.0,inf,1.0) :: unit4)))
                   handle _ => []))
      (* half-planes, a quadrant, the whole plane, degenerate infinite boxes *)
      val unbounded = List.tabulate (60, fn i =>
        let val r = real i
        in case i mod 6 of
             0 => R.box (r, ~inf, inf, inf)
           | 1 => R.box (~inf, r, r, inf)
           | 2 => R.box (inf, r, inf, r)
           | 3 => if i = 33 then R.box (~inf, ~inf, inf, inf) else R.box (r, r, r, inf)
           | _ => R.box (r, r, r + 1.0, r + 1.0) end)
      val unboundedTree = SOME (build unbounded) handle _ => NONE
      fun idsIn f = case unboundedTree of NONE => [~1] | SOME t => f t
      val () = List.app
        (fn (name, w) => Harness.checkIntList ("search among infinite boxes: " ^ name)
                           (bruteSearch w unbounded, idsIn (idsOf o R.search w)))
        [ ("small window", R.box (10.0,10.0,12.0,12.0)), ("left", R.box (~9.0,~9.0,~8.0,~8.0))
        , ("far right", R.box (1E300,0.0,inf,20.0)), ("all", R.box (~inf,~inf,inf,inf)) ]
      (* without the boxes that cover most queries *)
      val bounded = List.filter (fn b => #xlo b > ~inf andalso #ylo b > ~inf) unbounded
      val queries = [(~5.0,~5.0), (inf,2.0), (5.5,~7.0), (~inf,3.0), (40.0,0.0), (8.0,1E300)]
      val () = Harness.checkIntList "nearest among infinite boxes"
                 (List.map (fn p => valOf (bruteNearest p bounded)) queries,
                  case (SOME (build bounded) handle _ => NONE) of
                    NONE => []
                  | SOME t => List.map (fn p => #id (valOf (R.nearest p t))) queries)
      val () = checkBoxExn "box rejects NaN" (fn () => R.box (nan,0.0,1.0,1.0))
      val () = checkBoxExn "point rejects NaN" (fn () => R.point (0.0,nan))
      val huge = R.box (0.0,0.0,1E160,1E160)
      val () = Harness.checkIntList "leaf split with an overflowing area"
                 ([0,1,2,3,4],
                  (idsOf (R.entries (build (huge :: unit4)))
                   handle IEEEReal.Unordered => []))
      (* enough huge boxes for chooseChild and branch splits to meet NaN too *)
      val many = List.tabulate (40, fn i =>
        let val r = real i
        in if i mod 3 = 0 then R.box (r, r, 1E160 * (r + 1.0), 1E160)
           else R.box (r, r, r + 1.0, r + 1.0) end)
      val window = R.box (10.0,10.0,12.0,12.0)
      val () = Harness.checkIntList "search among overflowing areas"
                 (bruteSearch window many,
                  (idsOf (R.search window (build many))
                   handle IEEEReal.Unordered => []))
      val () = Harness.checkIntList "an infinite query window is allowed"
                 ([0,1,2,3],
                  idsOf (R.search (R.box (~inf,~inf,inf,inf)) (build unit4)))

      val () = Harness.section "pointDist range"
      val o' = (0.0, 0.0)
      val () = checkBoxExn "pointDist rejects NaN x"
                 (fn () => R.pointDist ((nan,0.0), R.box (0.0,0.0,1.0,1.0)))
      val () = checkBoxExn "pointDist rejects NaN y"
                 (fn () => R.pointDist ((0.0,nan), R.box (0.0,0.0,1.0,1.0)))
      val () = checkRel "pointDist 3E~200 along x"
                 (3E~200, R.pointDist (o', R.point (3E~200, 0.0)))
      val () = checkRel "pointDist 3-4-5 at 1E~200"
                 (5E~200, R.pointDist (o', R.point (3E~200, 4E~200)))
      val () = checkRel "pointDist 3-4-5 at 1E200"
                 (5E200, R.pointDist (o', R.point (3E200, 4E200)))
      val () = checkRel "pointDist just above the scaling limit"
                 (5E150, R.pointDist (o', R.point (3E150, 4E150)))
      val () = checkRel "pointDist just below the scaling limit"
                 (5E~141, R.pointDist (o', R.point (3E~141, 4E~141)))
    in
      ()
    end
end

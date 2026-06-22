(* demo.sml

   A deterministic tour of `sml-rtree`: build an R-tree over twelve fixed
   rectangles, print the minimum bounding rectangles per tree level and the
   results of fixed window / containment / nearest queries, then draw an ASCII
   map of the rectangles. No randomness; byte-identical under MLton and Poly/ML.
   Build with `make example`. *)

structure R = RTree

fun fmt k x = Real.fmt (StringCvt.FIX (SOME k)) x
fun fmtD k x =
  let val s = fmt k x
  in if String.isPrefix "~" s then "-" ^ String.extract (s, 1, NONE) else s end
fun line s = print (s ^ "\n")

fun boxStr (b : R.box) =
  "(" ^ fmtD 1 (#xlo b) ^ "," ^ fmtD 1 (#ylo b) ^ ")-("
      ^ fmtD 1 (#xhi b) ^ "," ^ fmtD 1 (#yhi b) ^ ")"

val rects =
  [ R.box (0.0,0.0,2.0,2.0), R.box (3.0,3.0,5.0,5.0), R.box (6.0,6.0,8.0,8.0)
  , R.box (1.0,5.0,3.0,7.0), R.box (5.0,1.0,7.0,3.0), R.box (8.0,2.0,10.0,4.0)
  , R.box (2.0,8.0,4.0,10.0), R.box (9.0,9.0,11.0,11.0), R.box (4.0,4.0,6.0,6.0)
  , R.box (7.0,0.0,9.0,2.0), R.box (0.0,9.0,2.0,11.0), R.box (10.0,5.0,12.0,7.0) ]

val tree = R.fromList (List.map (fn b => (b, ())) rects)

fun idChar i =
  if i < 10 then Char.chr (Char.ord #"0" + i)
  else Char.chr (Char.ord #"a" + i - 10)

val () = line "=== sml-rtree demo ==========================================="
val () = line ""
val () = line ("Inserted " ^ Int.toString (R.size tree)
               ^ " rectangles into a quadratic R-tree (fan-out 2..4).")
val () = line ("Tree depth = " ^ Int.toString (R.depth tree)
               ^ ",  root MBR = " ^ boxStr (valOf (R.mbr tree)) ^ ".")
val () = line ""

(* ---- MBRs per level ---- *)
val () = line "Minimum bounding rectangles per level (level 0 = root)"
val levels = R.levelMBRs tree
fun emitLevel (i, boxes) =
  line ("  level " ^ Int.toString i ^ " ("
        ^ Int.toString (List.length boxes) ^ "): "
        ^ String.concatWith "  " (List.map boxStr boxes))
val () =
  List.app (fn i => emitLevel (i, List.nth (levels, i)))
           (List.tabulate (List.length levels, fn i => i))
val () = line ""

(* ---- window / containment / nearest queries ---- *)
fun ids es = String.concatWith "," (List.map (fn e => Int.toString (#id e)) es)

val q1 = R.box (4.0,4.0,7.0,7.0)
val q2 = R.box (0.0,0.0,6.0,6.0)
val () = line "Queries"
val () = line ("  overlap   " ^ boxStr q1 ^ " -> ids ["
               ^ ids (R.search q1 tree) ^ "]")
val () = line ("  contained " ^ boxStr q2 ^ " -> ids ["
               ^ ids (R.containedIn q2 tree) ^ "]")
val np = (9.0, 5.0)
val () =
  line ("  nearest   point (" ^ fmtD 1 (#1 np) ^ "," ^ fmtD 1 (#2 np)
        ^ ") -> id "
        ^ (case R.nearest np tree of
             SOME e => Int.toString (#id e)
                       ^ " at distance " ^ fmtD 4 (R.pointDist (np, #box e))
           | NONE => "(none)"))
val () = line ""

(* ---- ASCII map of the rectangles ---- *)
val gw = 49 and gh = 23
val minX = 0.0 and maxX = 12.0
val minY = 0.0 and maxY = 11.0
val es = R.entries tree
fun cellChar (r, c) =
  let
    val x = minX + (real c + 0.5) / real gw * (maxX - minX)
    val y = maxY - (real r + 0.5) / real gh * (maxY - minY)
    val q = R.point (x, y)
    (* lowest-id rectangle covering this cell, if any *)
    fun find [] = #" "
      | find (e :: rest) =
          if R.contains (#box e, q) then idChar (#id e) else find rest
  in
    find es
  end

val () = line "ASCII map of rectangles (cell labelled by covering rect id; a=10,b=11)"
val () = line ""
fun emitRow r =
  line ("  " ^ CharVector.tabulate (gw, fn c => cellChar (r, c)))
val () = List.app emitRow (List.tabulate (gh, fn r => r))
val () = line ""
val () = line "Legend (id: box)"
val () =
  List.app
    (fn e => line ("  " ^ Char.toString (idChar (#id e)) ^ " = " ^ boxStr (#box e)))
    es
val () = line ""
val () = line "============================================================="

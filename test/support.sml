(* support.sml -- shared helpers for the sml-rtree tests.

   Coordinates and MBR corners are real (compared through an explicit epsilon);
   returned *id sets* are integers and compared exactly. The central technique
   is the brute-force cross-check: for any query box / point, an O(n) scan with
   the SAME overlap / containment / distance rules the tree uses gives the
   ground truth, which the tree must reproduce on every query of a deterministic
   stream. *)

structure Support =
struct
  structure R = RTree

  val eps = 1E~9
  fun approx (a, b) = Real.abs (a - b) <= eps
  fun checkApprox name (expected, actual) =
    Harness.check name (approx (expected, actual))

  fun boxApprox (a : R.box, b : R.box) =
    approx (#xlo a, #xlo b) andalso approx (#ylo a, #ylo b)
    andalso approx (#xhi a, #xhi b) andalso approx (#yhi a, #yhi b)

  fun checkBox name (expected, actual) =
    Harness.check name (boxApprox (expected, actual))

  (* checkRaises accepts any exception; this one must be Box itself *)
  fun checkBoxExn name thunk =
    Harness.checkBool name
      (true, (ignore (thunk ()); false) handle R.Box _ => true | _ => false)

  (* equal up to a relative error, for very large or very small magnitudes *)
  fun checkRel name (expected, actual) =
    Harness.check name (Real.abs (actual / expected - 1.0) <= 1E~12)

  (* index a box list as (id, box) pairs *)
  fun indexed boxes =
    List.rev
      (#2 (List.foldl (fn (b, (i, acc)) => (i + 1, (i, b) :: acc)) (0, []) boxes))

  fun idsOf (es : 'a R.entry list) = List.map #id es

  (* ---- brute-force ground truth over a box list ---- *)
  fun bruteSearch q boxes =
    List.map #1 (List.filter (fn (_, b) => R.overlaps (b, q)) (indexed boxes))

  fun bruteContained q boxes =
    List.map #1 (List.filter (fn (_, b) => R.contains (q, b)) (indexed boxes))

  fun bruteAtPoint (x, y) boxes =
    List.map #1
      (List.filter (fn (_, b) => R.contains (b, R.point (x, y)))
                   (indexed boxes))

  fun bruteNearest (px, py) boxes =
    let
      val cand = List.map (fn (i, b) => (R.pointDist ((px, py), b), i))
                          (indexed boxes)
      fun better ((d1, i1), (d2, i2)) =
        case Real.compare (d1, d2) of
          LESS => true | GREATER => false | EQUAL => i1 < i2
    in
      case cand of
        [] => NONE
      | c :: cs =>
          SOME (#2 (List.foldl (fn (a, b) => if better (a, b) then a else b)
                               c cs))
    end

  (* ---- deterministic Word32 LCG (modulo 2^32 on both compilers) ---- *)
  fun lcg (s : Word32.word) = Word32.+ (Word32.* (s, 0w1103515245), 0w12345)
  fun frac (s : Word32.word) =
    real (Word32.toInt (Word32.andb (Word32.>> (s, 0w9), 0wxFFFF))) / 65536.0
  fun mapTo (lo, hi) s = lo + frac s * (hi - lo)

  (* generate `count` query boxes within [0,20]^2 with side in [0.5, 5]. *)
  fun queryBoxes (count, seed0 : Word32.word) =
    let
      fun loop (0, _, acc) = List.rev acc
        | loop (m, s, acc) =
            let
              val s1 = lcg s
              val s2 = lcg s1
              val s3 = lcg s2
              val s4 = lcg s3
              val xlo = mapTo (0.0, 18.0) s1
              val ylo = mapTo (0.0, 18.0) s2
              val w = mapTo (0.5, 5.0) s3
              val h = mapTo (0.5, 5.0) s4
              val b = R.box (xlo, ylo, xlo + w, ylo + h)
            in loop (m - 1, s4, b :: acc) end
    in
      loop (count, seed0, [])
    end

  (* generate `count` query points within [0,20]^2. *)
  fun queryPoints (count, seed0 : Word32.word) =
    let
      fun loop (0, _, acc) = List.rev acc
        | loop (m, s, acc) =
            let
              val s1 = lcg s
              val s2 = lcg s1
            in loop (m - 1, s2, (mapTo (0.0, 20.0) s1, mapTo (0.0, 20.0) s2) :: acc)
            end
    in
      loop (count, seed0, [])
    end
end

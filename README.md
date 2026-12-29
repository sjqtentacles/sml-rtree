# sml-rtree

[![CI](https://github.com/sjqtentacles/sml-rtree/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-rtree/actions/workflows/ci.yml)

An **R-tree** spatial index for axis-aligned 2-D rectangles (and points) in pure
Standard ML — functional Guttman insertion with the **quadratic split**
heuristic, **window/overlap**, **containment**, **point-stab**, and
**nearest-rectangle** queries. No FFI, no external dependencies, no randomness,
and **deterministic, byte-identical** under both [MLton](http://mlton.org/) and
[Poly/ML](https://www.polyml.org/).

## Status

- 56 assertions, green on MLton and Poly/ML (byte-identical output).
- Basis-library only; dependency-free (Layout A).
- Every query is cross-checked against an O(n) brute-force scan over hundreds
  of deterministic query boxes and points.

## Install

With [`smlpkg`](https://github.com/diku-dk/smlpkg):

```
smlpkg add github.com/sjqtentacles/sml-rtree
smlpkg sync
```

Include the MLB from your own:

```
local
  $(SML_LIB)/basis/basis.mlb
  lib/github.com/sjqtentacles/sml-rtree/... (via smlpkg)
in
  ...
end
```

This brings `structure RTree` into scope.

## Quick start

```sml
(* rectangles are { xlo, ylo, xhi, yhi }; build with `box` (checks lo <= hi) *)
val rects =
  [ RTree.box (0.0,0.0,2.0,2.0), RTree.box (3.0,3.0,5.0,5.0)
  , RTree.box (4.0,4.0,6.0,6.0), RTree.box (8.0,2.0,10.0,4.0) ]
val t = RTree.fromList (List.map (fn b => (b, ())) rects)  (* id = position *)

(* window / overlap query -> entries { id, box, value }, ascending id *)
val hits = RTree.search (RTree.box (4.0,4.0,7.0,7.0)) t      (* ids [1,2] *)

(* entries fully inside a query box *)
val inside = RTree.containedIn (RTree.box (0.0,0.0,6.0,6.0)) t

(* entries covering a point, and the nearest rectangle to a point *)
val stab = RTree.atPoint (5.0, 5.0) t
val SOME e = RTree.nearest (9.0, 5.0) t

(* inspect the structure *)
val SOME root = RTree.mbr t        (* root minimum bounding rectangle *)
val levels = RTree.levelMBRs t     (* MBRs grouped by tree level *)
```

## API (`signature RTREE`)

```sml
type box = { xlo : real, ylo : real, xhi : real, yhi : real }
type 'a rtree
type 'a entry = { id : int, box : box, value : 'a }

exception Empty
exception Box of string

(* box algebra *)
val box         : real * real * real * real -> box   (* checked: lo <= hi *)
val point       : real * real -> box                 (* degenerate rectangle *)
val area        : box -> real
val union       : box * box -> box
val overlaps    : box * box -> bool                  (* inclusive boundaries *)
val contains    : box * box -> bool                  (* a contains b? *)
val enlargement : box * box -> real
val pointDist   : (real * real) * box -> real        (* 0 if inside *)

(* construction *)
val empty     : 'a rtree
val insert    : 'a rtree -> box * 'a -> 'a rtree     (* id = current size *)
val fromList  : (box * 'a) list -> 'a rtree
val bulkLoad  : (box * 'a) list -> 'a rtree
val isEmpty   : 'a rtree -> bool
val size      : 'a rtree -> int
val mbr       : 'a rtree -> box option               (* root MBR *)
val entries   : 'a rtree -> 'a entry list            (* ascending id *)
val levelMBRs : 'a rtree -> box list list            (* [0] = [rootMBR] *)
val depth     : 'a rtree -> int

(* queries (results ascending by id) *)
val search      : box -> 'a rtree -> 'a entry list         (* overlap *)
val containedIn : box -> 'a rtree -> 'a entry list         (* subset of box *)
val atPoint     : real * real -> 'a rtree -> 'a entry list (* covering a point *)
val nearest     : real * real -> 'a rtree -> 'a entry option
```

### Conventions

- **Boxes** require `xlo <= xhi` and `ylo <= yhi`; `box` enforces this and
  raises `Box` otherwise. `point (x, y)` is a degenerate box. `overlaps` and
  `contains` treat boundaries inclusively. Inserted boxes must have finite
  coordinates (`insert`, `fromList` and `bulkLoad` raise `Box`); a query window
  may be infinite. A NaN coordinate raises `Box` everywhere, including in
  `pointDist`, `atPoint` and `nearest`.
- **`id`** is each entry's insertion order (`fromList`/`bulkLoad` use the list
  position). `bulkLoad` is a convenience alias that inserts in list order, so
  ids still match positions. Query results pin to *exact* id sets.
- **Insertion** is a functional Guttman R-tree (fan-out: min 2, max 4 children)
  with the **quadratic split** heuristic. Subtree choice (least enlargement,
  then least area, then lowest index), seed selection (largest dead space), and
  PickNext (largest enlargement difference, assigned to the group with least
  enlargement, then least area, then fewest entries) all break ties
  deterministically, so the tree shape and `levelMBRs` are reproducible.
- **`nearest`** uses `pointDist` (Euclidean distance to the rectangle, 0 when
  the point is inside) with best-first pruning; distance ties break toward the
  lowest `id`, matching a brute-force scan.
- **`levelMBRs`** groups node MBRs by depth: index 0 is `[rootMBR]`, index 1
  the root's children's MBRs, and so on (leaf entry boxes are not a level).

## Build & test

```
make test        # MLton
make test-poly   # Poly/ML
make all-tests   # both
make example     # build + run examples/demo.sml
make clean
```

Both compilers run the same strict-TDD suite: box-algebra identities;
hand-computed window / containment / point-stab / nearest answers on a fixed
twelve-rectangle set (root MBR `(0,0)-(12,11)`); and a **brute-force
cross-check** — for each of 300 deterministic query boxes and points (from a
Word32 LCG), the tree's `search`, `containedIn`, `atPoint` and `nearest`
results must equal an independent O(n) scan using the identical overlap /
containment / distance rules.

## Example

`make example` builds an R-tree over twelve fixed rectangles, prints the MBRs
per level and the results of fixed window / containment / nearest queries, and
draws an ASCII map (each cell labelled by the covering rectangle's id). The
output is byte-identical under MLton and Poly/ML and is committed verbatim at
[`assets/index.txt`](assets/index.txt):

```
=== sml-rtree demo ===========================================

Inserted 12 rectangles into a quadratic R-tree (fan-out 2..4).
Tree depth = 2,  root MBR = (0.0,0.0)-(12.0,11.0).

Minimum bounding rectangles per level (level 0 = root)
  level 0 (1): (0.0,0.0)-(12.0,11.0)
  level 1 (4): (0.0,0.0)-(3.0,11.0)  (2.0,3.0)-(6.0,10.0)  (5.0,0.0)-(10.0,4.0)  (6.0,5.0)-(12.0,11.0)

Queries
  overlap   (4.0,4.0)-(7.0,7.0) -> ids [1,2,8]
  contained (0.0,0.0)-(6.0,6.0) -> ids [0,1,8]
  nearest   point (9.0,5.0) -> id 5 at distance 1.0000

ASCII map of rectangles (cell labelled by covering rect id; a=10,b=11)

  aaaaaaaa                             77777777    
  aaaaaaaa                             77777777    
  aaaaaaaa66666666                     77777777    
  aaaaaaaa66666666                     77777777    
          66666666                                 
          66666666                                 
                          222222222                
                          222222222                
      33333333            222222222        bbbbbbbb
      33333333            222222222        bbbbbbbb
      33333333    888888888                bbbbbbbb
      33333333    888888888                bbbbbbbb
      33333333    888888888                bbbbbbbb
              1111111188888                        
              1111111188888                        
              11111111             55555555        
              11111111             55555555        
                      444444444    55555555        
                      444444444    55555555        
  00000000            44444444499999999            
  00000000            44444444499999999            
  00000000                     99999999            
  00000000                     99999999            

Legend (id: box)
  0 = (0.0,0.0)-(2.0,2.0)
  1 = (3.0,3.0)-(5.0,5.0)
  2 = (6.0,6.0)-(8.0,8.0)
  3 = (1.0,5.0)-(3.0,7.0)
  4 = (5.0,1.0)-(7.0,3.0)
  5 = (8.0,2.0)-(10.0,4.0)
  6 = (2.0,8.0)-(4.0,10.0)
  7 = (9.0,9.0)-(11.0,11.0)
  8 = (4.0,4.0)-(6.0,6.0)
  9 = (7.0,0.0)-(9.0,2.0)
  a = (0.0,9.0)-(2.0,11.0)
  b = (10.0,5.0)-(12.0,7.0)

=============================================================
```

### Poly/ML note

This repository is shipped as **CI Variant B**. Although R-tree navigation is
largely comparison-driven, the heuristics and queries do real arithmetic (box
areas, enlargement, Euclidean `pointDist` on real coordinates), so — per the
project playbook — it is shipped as Variant B to be safe across compilers: CI
builds Poly/ML 5.9.1 from source rather than using the Ubuntu package
(Poly/ML 5.7.1), whose X86 code generator crashes (`asGenReg raised while
compiling`) on heavy real-arithmetic code. See `.github/workflows/ci.yml`.

## License

MIT — see [LICENSE](LICENSE).

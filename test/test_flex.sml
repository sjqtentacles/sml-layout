(* Tests for structure Flex. Expected rectangles were worked out by hand from
   the rules in CSS Flexible Box Layout Level 1 section 9 (the arithmetic is
   in the comments); those in `browser` were also checked against Chrome 157.
   The properties run over pseudo-random trees. All test data is written for
   this file. *)

structure FlexTests =
struct
  open Harness
  open Flex

  type rect = Layout.rect
  val fmtReal = Layout.fmtReal
  val rs = Layout.rectToString
  fun find (tag, results : (string option * rect) list) =
    case List.find (fn (t, _) => t = SOME tag) results of
        SOME (_, r) => rs r
      | NONE => "<missing:" ^ tag ^ ">"
  fun tags (results : (string option * rect) list) =
    List.map (fn (t, _) => getOpt (t, "?")) results
  fun sz ({ w, h } : size) = fmtReal w ^ "x" ^ fmtReal h
  val vp = { width = 300.0, height = 100.0 }
  val uniform = Layout.uniform
  val noEdges = Layout.noEdges
  fun edge (t, r, b, l) : edges = { top = t, right = r, bottom = b, left = l }
  val noAuto : sides = { top = false, right = false, bottom = false, left = false }

  (* fixed-size leaf that is never shrunk *)
  fun fx (tag, w, h) = withTag tag (withShrink 0.0 (sized (w, h)))
  (* leaf with a basis only *)
  fun bs (tag, b) = withTag tag (withBasis (SOME b) node)
  fun gr (tag, g) = withTag tag (withGrow g node)
  fun root kids = withTag "root" (row kids)
  fun rootC kids = withTag "root" (column kids)
  fun xs3 r = [find ("a", r), find ("b", r), find ("c", r)]

  (* text of natural width w0 and line height lh that wraps to any width
     (and is a thousand lines tall when given no width at all) *)
  fun para (w0, lh) =
    text (fn NONE => { w = w0, h = lh }
           | SOME w => if w >= w0 then { w = w0, h = lh }
                       else if w > 0.0 then { w = w, h = lh * Real.realCeil (w0 / w) }
                       else { w = 0.0, h = lh * 1000.0 })

  (* ---- pseudo-random numbers ---- *)
  val seed = ref (0w1 : Word32.word)
  fun reseed (n : int) = seed := Word32.fromInt n
  fun rnd (k : int) : int =
    ( seed := Word32.+ (Word32.* (!seed, 0w1103515245), 0w12345)
    ; Word32.toInt (Word32.>> (!seed, 0w17)) mod k )
  fun pick (xs : 'a list) : 'a = List.nth (xs, rnd (List.length xs))
  fun all n f =
    let fun go i = i >= n orelse (f i andalso go (i + 1)) in go 0 end

  val digest = LayoutMoreTests.digest
  val digestStr = LayoutMoreTests.digestStr
  val bits = LayoutMoreTests.bits

  fun rectEq (a : rect, b : rect) =
    Real.== (#x a, #x b) andalso Real.== (#y a, #y b)
    andalso Real.== (#w a, #w b) andalso Real.== (#h a, #h b)
  fun listEq ([], []) = true
    | listEq ((t1 : string option, r1) :: a, (t2, r2) :: b) =
        t1 = t2 andalso rectEq (r1, r2) andalso listEq (a, b)
    | listEq _ = false
  fun near (a : real, b : real) = Real.abs (a - b) <= 1E~9 * (1.0 + Real.abs a)
  fun listNear ([], []) = true
    | listNear ((t1 : string option, r1 : rect) :: a, (t2, r2 : rect) :: b) =
        t1 = t2 andalso near (#x r1, #x r2) andalso near (#y r1, #y r2)
        andalso near (#w r1, #w r2) andalso near (#h r1, #h r2)
        andalso listNear (a, b)
    | listNear _ = false

  (* ---- a description of a node that the tests can inspect, transpose and
     scale (a Flex.node itself is abstract) ---- *)
  datatype spec = S of
    { dir : dir, wrap : wrap, justify : justify, align : align
    , ac : alignContent, aself : align option
    , grow : real, shrink : real, basis : real option
    , width : real option, height : real option
    , min : size, max : { w : real option, h : real option }
    , pad : edges, mar : edges, auto : sides
    , gm : real, gc : real, order : int
    , txt : (real * real) option       (* a leaf of wrapping text *)
    , tag : string option, kids : spec list }

  fun build (S s) : string node =
    let
      val n0 = case (#txt s, #kids s) of
                   (SOME t, []) => para t
                 | _ => withChildren (List.map build (#kids s)) node
      val n1 = case #tag s of SOME t => withTag t n0 | NONE => n0
    in
      (withDir (#dir s) o withWrap (#wrap s) o withJustify (#justify s)
       o withAlign (#align s) o withAlignContent (#ac s)
       o withAlignSelf (#aself s) o withGrow (#grow s) o withShrink (#shrink s)
       o withBasis (#basis s) o withWidth (#width s) o withHeight (#height s)
       o withMin (#min s) o withMax (#max s) o withPadding (#pad s)
       o withMargin (#mar s) o withMarginAuto (#auto s)
       o withGaps { main = #gm s, cross = #gc s } o withOrder (#order s)) n1
    end

  fun specNodes (S s) = List.foldl (fn (k, n) => n + specNodes k) 1 (#kids s)
  fun specPre (sp as S s) = sp :: List.concat (List.map specPre (#kids s))

  fun mapSpec (k : real, tr : bool) (S s) =
    let
      fun sc v = k * v
      fun so v = Option.map sc v
      fun te ({ top, right, bottom, left } : edges) : edges =
        if tr then { top = sc left, right = sc bottom, bottom = sc right, left = sc top }
        else { top = sc top, right = sc right, bottom = sc bottom, left = sc left }
      fun ta ({ top, right, bottom, left } : sides) : sides =
        if tr then { top = left, right = bottom, bottom = right, left = top }
        else { top = top, right = right, bottom = bottom, left = left }
      fun td d = if not tr then d
                 else (case d of Row => Column | Column => Row
                               | RowReverse => ColumnReverse
                               | ColumnReverse => RowReverse)
      val (w, h) = if tr then (#height s, #width s) else (#width s, #height s)
      val mn = if tr then { w = sc (#h (#min s)), h = sc (#w (#min s)) }
               else { w = sc (#w (#min s)), h = sc (#h (#min s)) }
      val mx = if tr then { w = so (#h (#max s)), h = so (#w (#max s)) }
               else { w = so (#w (#max s)), h = so (#h (#max s)) }
    in
      S { dir = td (#dir s), wrap = #wrap s, justify = #justify s
        , align = #align s, ac = #ac s, aself = #aself s, grow = #grow s
        , shrink = #shrink s, basis = so (#basis s), width = so w
        , height = so h, min = mn, max = mx, pad = te (#pad s)
        , mar = te (#mar s), auto = ta (#auto s), gm = sc (#gm s)
        , gc = sc (#gc s), order = #order s
        , txt = Option.map (fn (w0, lh) => (sc w0, sc lh)) (#txt s), tag = #tag s
        , kids = List.map (mapSpec (k, tr)) (#kids s) }
    end

  (* drop every `basis` but those of the root's children *)
  fun dropBasis (S s) =
    S { dir = #dir s, wrap = #wrap s, justify = #justify s, align = #align s
      , ac = #ac s, aself = #aself s, grow = #grow s, shrink = #shrink s
      , basis = NONE, width = #width s, height = #height s, min = #min s
      , max = #max s, pad = #pad s, mar = #mar s, auto = #auto s, gm = #gm s
      , gc = #gc s, order = #order s, txt = #txt s, tag = #tag s
      , kids = List.map dropBasis (#kids s) }
  fun withSpecKids f (S s) =
    S { dir = #dir s, wrap = #wrap s, justify = #justify s, align = #align s
      , ac = #ac s, aself = #aself s, grow = #grow s, shrink = #shrink s
      , basis = #basis s, width = #width s, height = #height s, min = #min s
      , max = #max s, pad = #pad s, mar = #mar s, auto = #auto s, gm = #gm s
      , gc = #gc s, order = #order s, txt = #txt s, tag = #tag s
      , kids = List.map f (#kids s) }

  val counter = ref 0
  fun genEdges neg : edges =
    if rnd 3 = 0 then noEdges
    else
      let fun v d = real (rnd 9 - (if neg andalso rnd 6 = 0 then 4 else 0)) / d
      in { top = v 4.0, right = v 3.0, bottom = v 7.0, left = v 2.0 } end
  fun genOpt f = if rnd 3 = 0 then SOME (f ()) else NONE
  fun genSpec (wraps : bool) depth : spec =
    let
      val n = if depth = 0 then 0 else rnd 5
      val kids = List.tabulate (n, fn _ => genSpec wraps (depth - 1))
      val () = counter := !counter + 1
      fun b () = rnd 8 = 0
    in
      S { dir = pick [Row, Column, Row, Column, RowReverse, ColumnReverse]
        , wrap = if wraps then pick [NoWrap, NoWrap, Wrap, WrapReverse] else NoWrap
        , justify = pick [JStart, JCenter, JEnd, SpaceBetween, SpaceAround, SpaceEvenly]
        , align = pick [Start, Center, End, Stretch, Stretch]
        , ac = pick [CStart, CCenter, CEnd, CStretch, CSpaceBetween, CSpaceAround]
        , aself = pick [NONE, NONE, SOME Start, SOME Center, SOME End, SOME Stretch]
        , grow = pick [0.0, 0.0, 1.0, 2.0, 0.5, 0.25]
        , shrink = pick [1.0, 1.0, 0.0, 2.0, 0.5]
        , basis = genOpt (fn () => real (rnd 40) * 3.5)
        , width = genOpt (fn () => real (rnd 90) / 3.0)
        , height = genOpt (fn () => real (rnd 70) / 7.0)
        , min = { w = real (rnd 3) * real (rnd 30) / 3.0
                , h = real (rnd 3) * real (rnd 20) / 7.0 }
        , max = { w = genOpt (fn () => real (rnd 60)), h = genOpt (fn () => real (rnd 50)) }
        , pad = genEdges false, mar = genEdges true
        , auto = { top = b (), right = b (), bottom = b (), left = b () }
        , gm = real (rnd 4) * 1.7, gc = real (rnd 3) * 1.3
        , order = pick [0, 0, 0, 0, 1, ~1, 2]
        , txt = if wraps andalso n = 0 andalso rnd 3 = 0
                then SOME (real (20 + rnd 300), real (1 + rnd 12)) else NONE
        , tag = SOME ("n" ^ Int.toString (!counter)), kids = kids }
    end

  (* min <= size <= max on both axes, min winning a conflict, and never
     smaller than the padding *)
  fun within (S s, r : rect) =
    let
      fun ok (v, mn, pad, mx) =
        let val mn = if pad > mn then pad else mn
        in
          v >= mn andalso (case mx of SOME m => v <= (if m < mn then mn else m)
                                    | NONE => true)
        end
      val p = #pad s
    in
      ok (#w r, #w (#min s), #left p + #right p, #w (#max s))
      andalso ok (#h r, #h (#min s), #top p + #bottom p, #h (#max s))
    end

  fun flexing () =
    let
      (* ---- growing ---- *)
      val () = section "flex: grow"
      val r = solve vp (root [gr ("a", 1.0), gr ("b", 2.0), gr ("c", 1.0)])
      val () = checkStringList "1:2:1"
                 (["(0.0,0.0,75.0,100.0)", "(75.0,0.0,150.0,100.0)", "(225.0,0.0,75.0,100.0)"], xs3 r)
      (* free = 300 - 100 = 200: a 60 + 50, b 30 + 150 *)
      val r = solve vp (root [ withGrow 1.0 (bs ("a", 60.0)), withGrow 3.0 (bs ("b", 30.0))
                             , bs ("c", 10.0) ])
      val () = checkStringList "basis + unequal grow"
                 (["(0.0,0.0,110.0,100.0)", "(110.0,0.0,180.0,100.0)", "(290.0,0.0,10.0,100.0)"], xs3 r)
      (* a grow sum below 1 hands out only that fraction (9.7 step 4b) *)
      val r = solve vp (root [gr ("a", 0.5)])
      val () = checkString "lone grow 0.5 takes half" ("(0.0,0.0,150.0,100.0)", find ("a", r))
      val r = solve vp (withJustify JEnd (root [gr ("a", 0.25), gr ("b", 0.25)]))
      val () = checkString "two at 0.25 take a quarter each: a" ("(150.0,0.0,75.0,100.0)", find ("a", r))
      val () = checkString "justify applies to the half left over: b" ("(225.0,0.0,75.0,100.0)", find ("b", r))
      val r = solve vp (root [gr ("a", 0.5), gr ("b", 0.5)])
      val () = checkString "a sum of exactly 1 takes everything" ("(150.0,0.0,150.0,100.0)", find ("b", r))
      (* a's base 100 is above its cap 40, so it is frozen at 40 before any
         sharing (9.7 step 2); b then gets 0.25 of the 260 left, not of 200 *)
      val r = solve vp (root [ withMax { w = SOME 40.0, h = NONE } (withGrow 0.25 (bs ("a", 100.0)))
                             , withGrow 0.25 (bs ("b", 0.0)) ])
      val () = checkString "an item capped below its base is frozen first" ("(40.0,0.0,65.0,100.0)", find ("b", r))
      val r = solve vp (withGap 10.0 (withPadding (uniform 5.0) (root [gr ("a", 1.0), gr ("b", 1.0)])))
      val () = checkString "gap and padding come off first: a" ("(5.0,5.0,140.0,90.0)", find ("a", r))
      val () = checkString "gap and padding come off first: b" ("(155.0,5.0,140.0,90.0)", find ("b", r))
      val r = solve vp (rootC [gr ("a", 1.0), gr ("b", 3.0)])
      val () = checkString "column grow" ("(0.0,25.0,300.0,75.0)", find ("b", r))

      (* ---- shrinking ---- *)
      val () = section "flex: shrink"
      val v200 = { width = 200.0, height = 100.0 }
      (* overflow 200, scaled factors 300 and 100: lose 150 and 50 *)
      val r = solve v200 (root [bs ("a", 300.0), bs ("b", 100.0)])
      val () = checkString "in proportion to shrink x base: a" ("(0.0,0.0,150.0,100.0)", find ("a", r))
      val () = checkString "in proportion to shrink x base: b" ("(150.0,0.0,50.0,100.0)", find ("b", r))
      (* shrink 1 and 3: scaled 300 and 300: lose 100 each *)
      val r = solve v200 (root [bs ("a", 300.0), withShrink 3.0 (bs ("b", 100.0))])
      val () = checkString "shrink weights: a" ("(0.0,0.0,200.0,100.0)", find ("a", r))
      val () = checkString "shrink weights: b" ("(200.0,0.0,0.0,100.0)", find ("b", r))
      val r = solve v200 (root [withShrink 0.0 (bs ("a", 300.0)), withShrink 0.0 (bs ("b", 100.0))])
      val () = checkString "shrink 0 overflows" ("(300.0,0.0,100.0,100.0)", find ("b", r))
      val r = solve v200 (root [withShrink 0.0 (bs ("a", 150.0)), bs ("b", 100.0)])
      val () = checkString "only the shrinkable child gives way" ("(150.0,0.0,50.0,100.0)", find ("b", r))
      (* shrink sum 0.5: only half of the 100 overflow is removed *)
      val r = solve v200 (root [withShrink 0.5 (bs ("a", 300.0))])
      val () = checkString "a shrink sum below 1 removes only that fraction"
                 ("(0.0,0.0,250.0,100.0)", find ("a", r))
      val r = solve v200 (withGap 20.0 (root [bs ("a", 100.0), bs ("b", 100.0), bs ("c", 100.0)]))
      val () = checkString "gaps are not shrunk" ("(146.666667,0.0,53.333333,100.0)", find ("c", r))

      (* ---- min / max: freeze and share again ---- *)
      val () = section "flex: min and max"
      val v150 = { width = 150.0, height = 100.0 }
      (* round 1: b wants 100 - 150 * 100 / 300 = 50 < 90: frozen at 90;
         round 2: a alone removes 290 - 150 = 140 *)
      val r = solve v150 (root [bs ("a", 200.0), withMin { w = 90.0, h = 0.0 } (bs ("b", 100.0))])
      val () = checkString "min stops a shrink: b" ("(60.0,0.0,90.0,100.0)", find ("b", r))
      val () = checkString "the rest shrinks further: a" ("(0.0,0.0,60.0,100.0)", find ("a", r))
      (* round 1: 100 each, a capped at 50; round 2: 250 between b and c *)
      val r = solve vp (root [ withMax { w = SOME 50.0, h = NONE } (gr ("a", 1.0))
                             , gr ("b", 1.0), gr ("c", 1.0) ])
      val () = checkStringList "max stops a grow and the others take the rest"
                 (["(0.0,0.0,50.0,100.0)", "(50.0,0.0,125.0,100.0)", "(175.0,0.0,125.0,100.0)"], xs3 r)
      (* caps 50 and 80 fall in successive rounds: 100/100/100, then 125/125
         with b capped at 80, then c takes 170 *)
      val r = solve vp (root [ withMax { w = SOME 50.0, h = NONE } (gr ("a", 1.0))
                             , withMax { w = SOME 110.0, h = NONE } (gr ("b", 1.0)), gr ("c", 1.0) ])
      val () = checkStringList "two rounds of max"
                 (["(0.0,0.0,50.0,100.0)", "(50.0,0.0,110.0,100.0)", "(160.0,0.0,140.0,100.0)"], xs3 r)
      val r = solve vp (withJustify JCenter (root
                [ withMax { w = SOME 50.0, h = NONE } (gr ("a", 1.0))
                , withMax { w = SOME 50.0, h = NONE } (gr ("b", 1.0)) ]))
      val () = checkString "all capped: justify places the group" ("(100.0,0.0,50.0,100.0)", find ("a", r))
      val r = solve vp (root [withMin { w = 80.0, h = 0.0 } (withMax { w = SOME 50.0, h = NONE } (bs ("a", 10.0)))])
      val () = checkString "min wins over a smaller max" ("(0.0,0.0,80.0,100.0)", find ("a", r))
      val r = solve vp (root [withMin { w = 50.0, h = 0.0 } (bs ("a", 10.0)), bs ("b", 20.0)])
      val () = checkString "min above basis pushes the sibling" ("(50.0,0.0,20.0,100.0)", find ("b", r))
      val r = solve vp (root [withMax { w = SOME 40.0, h = NONE } (bs ("a", 100.0)), bs ("b", 20.0)])
      val () = checkString "max below basis pulls the sibling" ("(40.0,0.0,20.0,100.0)", find ("b", r))
      (* growing from min: a's base 0 but min 200; b takes what is left *)
      val r = solve vp (root [ withMin { w = 200.0, h = 0.0 } (withGrow 1.0 (bs ("a", 0.0)))
                             , withGrow 1.0 (bs ("b", 0.0)) ])
      val () = checkString "grow below min: a" ("(0.0,0.0,200.0,100.0)", find ("a", r))
      val () = checkString "grow below min: b" ("(200.0,0.0,100.0,100.0)", find ("b", r))
      val r = solve vp (root [withMax { w = NONE, h = SOME 30.0 } (gr ("a", 1.0))])
      val () = checkString "max on the cross axis limits a stretch" ("(0.0,0.0,300.0,30.0)", find ("a", r))
      val r = solve vp (withAlign Start (root [withMin { w = 0.0, h = 30.0 } (gr ("a", 1.0))]))
      val () = checkString "min on the cross axis" ("(0.0,0.0,300.0,30.0)", find ("a", r))
      val r = solve { width = 30.0, height = 100.0 }
                (root [withPadding (uniform 10.0) (bs ("a", 100.0)), bs ("b", 100.0)])
      (* shrink is weighted by the base size inside the padding, 80 and 100:
         170 too much, so a loses 170 * 80 / 180 and b 170 * 100 / 180 *)
      val () = checkString "a box is not shrunk below its padding: a" ("(0.0,0.0,24.444444,100.0)", find ("a", r))
      val () = checkString "a box is not shrunk below its padding: b" ("(24.444444,0.0,5.555556,100.0)", find ("b", r))
      val r = solve vp (root [withPadding (uniform 10.0) (withMax { w = SOME 5.0, h = SOME 5.0 } (fx ("a", 2.0, 2.0)))])
      val () = checkString "nor sized below it by width or max" ("(0.0,0.0,20.0,20.0)", find ("a", r))
      val r = solve vp (withMax { w = SOME 120.0, h = SOME 40.0 } (root []))
      val () = checkString "the root is clamped to its max" ("(0.0,0.0,120.0,40.0)", find ("root", r))
      val r = solve vp (withMin { w = 400.0, h = 0.0 } (withMargin (uniform 10.0) (root [])))
      val () = checkString "root: margin, then min" ("(10.0,10.0,400.0,80.0)", find ("root", r))
    in
      ()
    end

  fun placing () =
    let
      (* ---- justify: three 50-wide boxes, 150 to spare ---- *)
      val () = section "flex: justify"
      fun three j v = solve v (withJustify j (root [fx ("a", 50.0, 10.0), fx ("b", 50.0, 10.0), fx ("c", 50.0, 10.0)]))
      fun xs j v = List.map (fn t => case List.find (fn (u, _) => u = SOME t) (three j v) of
                                         SOME (_, r) => fmtReal (#x r) | NONE => "?") ["a", "b", "c"]
      val () = checkStringList "start" (["0.0", "50.0", "100.0"], xs JStart vp)
      val () = checkStringList "center" (["75.0", "125.0", "175.0"], xs JCenter vp)
      val () = checkStringList "end" (["150.0", "200.0", "250.0"], xs JEnd vp)
      val () = checkStringList "space-between" (["0.0", "125.0", "250.0"], xs SpaceBetween vp)
      val () = checkStringList "space-around" (["25.0", "125.0", "225.0"], xs SpaceAround vp)
      val () = checkStringList "space-evenly" (["37.5", "125.0", "212.5"], xs SpaceEvenly vp)
      (* 50 too few: centre overflows both sides, end overflows at the start,
         the space-* modes fall back to the start edge (8.2: "safe center") *)
      val v100 = { width = 100.0, height = 100.0 }
      val () = checkStringList "overflow: start" (["0.0", "50.0", "100.0"], xs JStart v100)
      val () = checkStringList "overflow: center" (["-25.0", "25.0", "75.0"], xs JCenter v100)
      val () = checkStringList "overflow: end" (["-50.0", "0.0", "50.0"], xs JEnd v100)
      val () = checkStringList "overflow: space-between is start" (["0.0", "50.0", "100.0"], xs SpaceBetween v100)
      val () = checkStringList "overflow: space-around is start" (["0.0", "50.0", "100.0"], xs SpaceAround v100)
      val () = checkStringList "overflow: space-evenly is start" (["0.0", "50.0", "100.0"], xs SpaceEvenly v100)
      fun one j = find ("a", solve vp (withJustify j (root [fx ("a", 50.0, 10.0)])))
      val () = checkString "one child: space-between" ("(0.0,0.0,50.0,10.0)", one SpaceBetween)
      val () = checkString "one child: space-around" ("(125.0,0.0,50.0,10.0)", one SpaceAround)
      val () = checkString "one child: space-evenly" ("(125.0,0.0,50.0,10.0)", one SpaceEvenly)
      val r = solve vp (withGap 10.0 (withJustify SpaceBetween
                (root [fx ("a", 50.0, 10.0), fx ("b", 50.0, 10.0), fx ("c", 50.0, 10.0)])))
      val () = checkString "gap + space-between" ("(125.0,0.0,50.0,10.0)", find ("b", r))
      val r = solve vp (withGaps { main = 10.0, cross = 99.0 } (withJustify JCenter
                (root [fx ("a", 50.0, 10.0), fx ("b", 50.0, 10.0)])))
      val () = checkString "gap + center (cross gap unused on one line)" ("(95.0,0.0,50.0,10.0)", find ("a", r))
      val r = solve vp (withJustify JEnd (rootC [fx ("a", 50.0, 10.0), fx ("b", 50.0, 20.0)]))
      val () = checkString "column end" ("(0.0,80.0,50.0,20.0)", find ("b", r))

      (* ---- align and alignSelf ---- *)
      val () = section "flex: align"
      fun al a k = find ("k", solve vp (withAlign a (root [k])))
      val k = fx ("k", 50.0, 40.0)
      val () = checkString "start" ("(0.0,0.0,50.0,40.0)", al Start k)
      val () = checkString "center" ("(0.0,30.0,50.0,40.0)", al Center k)
      val () = checkString "end" ("(0.0,60.0,50.0,40.0)", al End k)
      val () = checkString "stretch leaves a definite height alone" ("(0.0,0.0,50.0,40.0)", al Stretch k)
      val kw = withTag "k" (withWidth (SOME 50.0) node)
      val () = checkString "stretch fills when the height is not set" ("(0.0,0.0,50.0,100.0)", al Stretch kw)
      val () = checkString "center with no height: content height 0" ("(0.0,50.0,50.0,0.0)", al Center kw)
      val km = withMargin (edge (10.0, 0.0, 20.0, 0.0)) k
      val () = checkString "center with cross margins" ("(0.0,25.0,50.0,40.0)", al Center km)
      val () = checkString "end with cross margins" ("(0.0,40.0,50.0,40.0)", al End km)
      val () = checkString "stretch with cross margins" ("(0.0,10.0,50.0,70.0)",
                 al Stretch (withMargin (edge (10.0, 0.0, 20.0, 0.0)) kw))
      val () = checkString "alignSelf overrides the container" ("(0.0,0.0,50.0,40.0)",
                 al End (withAlignSelf (SOME Start) k))
      val () = checkString "alignSelf Stretch under align Start" ("(0.0,0.0,50.0,100.0)",
                 al Start (withAlignSelf (SOME Stretch) kw))
      val () = checkString "alignSelf NONE inherits" ("(0.0,60.0,50.0,40.0)",
                 al End (withAlignSelf NONE k))
      val r = solve vp (withAlign Center (rootC [fx ("k", 50.0, 40.0)]))
      val () = checkString "column: cross axis is the width" ("(125.0,0.0,50.0,40.0)", find ("k", r))
      val r = solve vp (withAlign End (rootC [withTag "k" (withHeight (SOME 10.0) node)]))
      val () = checkString "column end: content width 0" ("(300.0,0.0,0.0,10.0)", find ("k", r))

      (* ---- reversed directions ---- *)
      val () = section "flex: reverse"
      fun rev3 d j = solve vp (withJustify j (withDir d
                       (root [fx ("a", 50.0, 10.0), fx ("b", 50.0, 10.0), fx ("c", 50.0, 10.0)])))
      val () = checkStringList "row-reverse starts at the right"
                 (["(250.0,0.0,50.0,10.0)", "(200.0,0.0,50.0,10.0)", "(150.0,0.0,50.0,10.0)"],
                  xs3 (rev3 RowReverse JStart))
      val () = checkStringList "row-reverse + end packs to the left"
                 (["(100.0,0.0,50.0,10.0)", "(50.0,0.0,50.0,10.0)", "(0.0,0.0,50.0,10.0)"],
                  xs3 (rev3 RowReverse JEnd))
      val () = checkStringList "column-reverse starts at the bottom"
                 (["(0.0,90.0,50.0,10.0)", "(0.0,80.0,50.0,10.0)", "(0.0,70.0,50.0,10.0)"],
                  xs3 (rev3 ColumnReverse JStart))
      val () = checkStringList "results keep source order" (["root", "a", "b", "c"], tags (rev3 RowReverse JStart))
      (* margins stay on their physical side: a's left margin separates it
         from b, which now sits to its left *)
      val r = solve vp (withDir RowReverse (root
                [withMargin (edge (0.0, 0.0, 0.0, 10.0)) (fx ("a", 50.0, 10.0)), fx ("b", 50.0, 10.0)]))
      val () = checkString "reverse keeps physical margins: a" ("(250.0,0.0,50.0,10.0)", find ("a", r))
      val () = checkString "reverse keeps physical margins: b" ("(190.0,0.0,50.0,10.0)", find ("b", r))
      val r = solve vp (withDir RowReverse (root [gr ("a", 1.0), gr ("b", 2.0)]))
      val () = checkString "reverse + grow: a on the right" ("(200.0,0.0,100.0,100.0)", find ("a", r))
      val () = checkString "reverse + grow: b on the left" ("(0.0,0.0,200.0,100.0)", find ("b", r))
      val r = solve vp (withPadding (edge (0.0, 20.0, 0.0, 5.0)) (withDir RowReverse (root [fx ("a", 50.0, 10.0)])))
      val () = checkString "reverse inside padding" ("(230.0,0.0,50.0,10.0)", find ("a", r))

      (* ---- order ---- *)
      val () = section "flex: order"
      val r = solve vp (root [ withOrder 2 (fx ("a", 50.0, 10.0)), withOrder 1 (fx ("b", 60.0, 10.0))
                             , fx ("c", 70.0, 10.0) ])
      val () = checkStringList "laid out by order"
                 (["(130.0,0.0,50.0,10.0)", "(70.0,0.0,60.0,10.0)", "(0.0,0.0,70.0,10.0)"], xs3 r)
      val () = checkStringList "reported in source order" (["root", "a", "b", "c"], tags r)
      val r = solve vp (root [ withOrder 1 (fx ("a", 50.0, 10.0)), withOrder 1 (fx ("b", 60.0, 10.0))
                             , withOrder ~1 (fx ("c", 70.0, 10.0)) ])
      val () = checkStringList "ties keep source order; negative orders come first"
                 (["(70.0,0.0,50.0,10.0)", "(120.0,0.0,60.0,10.0)", "(0.0,0.0,70.0,10.0)"], xs3 r)
      val r = solve vp (withDir RowReverse (root [withOrder 1 (fx ("a", 50.0, 10.0)), fx ("b", 60.0, 10.0)]))
      val () = checkString "order then reverse" ("(190.0,0.0,50.0,10.0)", find ("a", r))

      (* ---- auto margins ---- *)
      val () = section "flex: auto margins"
      fun am (t, r, b, l) n = withMarginAuto { top = t, right = r, bottom = b, left = l } n
      val r = solve vp (root [fx ("a", 50.0, 10.0), am (false, false, false, true) (fx ("b", 50.0, 10.0))])
      val () = checkString "auto left pushes to the right" ("(250.0,0.0,50.0,10.0)", find ("b", r))
      val r = solve vp (root [am (false, true, false, true) (fx ("a", 50.0, 10.0))])
      val () = checkString "auto left and right centre" ("(125.0,0.0,50.0,10.0)", find ("a", r))
      val r = solve vp (withJustify JCenter (root
                [am (false, true, false, false) (fx ("a", 50.0, 10.0)), fx ("b", 50.0, 10.0)]))
      val () = checkString "auto margins are used before justify: a" ("(0.0,0.0,50.0,10.0)", find ("a", r))
      val () = checkString "auto margins are used before justify: b" ("(250.0,0.0,50.0,10.0)", find ("b", r))
      (* three auto margins share 300 - 100 = 200 *)
      val r = solve vp (root [ am (false, true, false, true) (fx ("a", 50.0, 10.0))
                             , am (false, false, false, true) (fx ("b", 50.0, 10.0)) ])
      val () = checkString "shared equally: a" ("(66.666667,0.0,50.0,10.0)", find ("a", r))
      val () = checkString "shared equally: b" ("(250.0,0.0,50.0,10.0)", find ("b", r))
      val r = solve vp (root [am (true, false, true, false) (fx ("a", 50.0, 40.0))])
      val () = checkString "auto top and bottom centre on the cross axis" ("(0.0,30.0,50.0,40.0)", find ("a", r))
      val r = solve vp (root [am (true, false, false, false) (fx ("a", 50.0, 40.0))])
      val () = checkString "auto top pushes to the bottom" ("(0.0,60.0,50.0,40.0)", find ("a", r))
      val r = solve vp (withAlign End (root [am (false, false, true, false) (fx ("a", 50.0, 40.0))]))
      val () = checkString "auto bottom beats align End" ("(0.0,0.0,50.0,40.0)", find ("a", r))
      val r = solve vp (root [am (true, false, true, false) (withTag "a" (withWidth (SOME 50.0) node))])
      val () = checkString "an auto cross margin prevents stretching" ("(0.0,50.0,50.0,0.0)", find ("a", r))
      val r = solve { width = 80.0, height = 100.0 }
                (root [am (false, false, false, true) (fx ("a", 50.0, 10.0)), fx ("b", 50.0, 10.0)])
      val () = checkString "no free space: auto margins are 0" ("(0.0,0.0,50.0,10.0)", find ("a", r))
      val r = solve vp (root [ withMargin (uniform 7.0) (am (false, false, false, true) (fx ("a", 50.0, 10.0))) ])
      val () = checkString "the value on an auto side is ignored" ("(243.0,7.0,50.0,10.0)", find ("a", r))
      val r = solve { width = 57.0, height = 100.0 }
                (root [ withMargin (uniform 7.0) (am (false, false, false, true) (fx ("a", 50.0, 10.0))) ])
      val () = checkString "and is 0 when there is nothing to absorb" ("(0.0,7.0,50.0,10.0)", find ("a", r))
      val r = solve vp (withDir RowReverse (root [am (false, false, false, true) (fx ("a", 50.0, 10.0))]))
      val () = checkString "auto left under row-reverse keeps the box right" ("(250.0,0.0,50.0,10.0)", find ("a", r))
      val r = solve vp (withDir RowReverse (root [am (false, true, false, false) (fx ("a", 50.0, 10.0))]))
      val () = checkString "auto right under row-reverse pushes it left" ("(0.0,0.0,50.0,10.0)", find ("a", r))
    in
      ()
    end

  fun wrapping () =
    let
      val () = section "flex: wrap"
      (* seven 60-wide boxes, gap 5, in 200: three fit per line (190) *)
      fun seven w =
        withWrap w (withGap 5.0 (root (List.tabulate (7, fn i =>
          fx ("w" ^ Int.toString i, 60.0, 10.0)))))
      val v = { width = 200.0, height = 100.0 }
      val r = solve v (withAlignContent CStart (seven Wrap))
      val () = checkString "first line" ("(130.0,0.0,60.0,10.0)", find ("w2", r))
      val () = checkString "second line starts at the left" ("(0.0,15.0,60.0,10.0)", find ("w3", r))
      val () = checkString "third line" ("(0.0,30.0,60.0,10.0)", find ("w6", r))
      val r = solve { width = 195.0, height = 100.0 } (withAlignContent CStart (seven Wrap))
      val () = checkString "an exact fit stays on the line" ("(130.0,0.0,60.0,10.0)", find ("w2", r))
      val r = solve { width = 189.0, height = 100.0 } (withAlignContent CStart (seven Wrap))
      val () = checkString "one unit short wraps" ("(0.0,15.0,60.0,10.0)", find ("w2", r))
      val r = solve { width = 30.0, height = 100.0 } (withAlignContent CStart (seven Wrap))
      val () = checkString "a line always takes one item" ("(0.0,90.0,60.0,10.0)", find ("w6", r))
      val r = solve v (withAlignContent CStart (seven NoWrap))
      val () = checkString "NoWrap keeps one line" ("(390.0,0.0,60.0,10.0)", find ("w6", r))

      (* two lines of height 10 in 100, no cross gap: 80 to spare *)
      fun two ac =
        let val r = solve { width = 100.0, height = 100.0 }
                      (withAlignContent ac (withWrap Wrap (root
                        [fx ("a", 60.0, 10.0), fx ("b", 60.0, 10.0)])))
        in [find ("a", r), find ("b", r)] end
      val () = checkStringList "align-content start" (["(0.0,0.0,60.0,10.0)", "(0.0,10.0,60.0,10.0)"], two CStart)
      val () = checkStringList "align-content end" (["(0.0,80.0,60.0,10.0)", "(0.0,90.0,60.0,10.0)"], two CEnd)
      val () = checkStringList "align-content center" (["(0.0,40.0,60.0,10.0)", "(0.0,50.0,60.0,10.0)"], two CCenter)
      val () = checkStringList "align-content stretch" (["(0.0,0.0,60.0,10.0)", "(0.0,50.0,60.0,10.0)"], two CStretch)
      val () = checkStringList "align-content space-between" (["(0.0,0.0,60.0,10.0)", "(0.0,90.0,60.0,10.0)"], two CSpaceBetween)
      val () = checkStringList "align-content space-around" (["(0.0,20.0,60.0,10.0)", "(0.0,70.0,60.0,10.0)"], two CSpaceAround)
      (* stretched lines stretch items that have no height *)
      val r = solve { width = 100.0, height = 100.0 }
                (withWrap Wrap (root [ withTag "a" (withWidth (SOME 60.0) node)
                                     , withTag "b" (withWidth (SOME 60.0) node) ]))
      val () = checkString "stretched line stretches its item" ("(0.0,50.0,60.0,50.0)", find ("b", r))
      (* lines taller than the container: 30 too much *)
      fun over ac =
        find ("b", solve { width = 100.0, height = 30.0 }
          (withAlignContent ac (withWrap Wrap (root [fx ("a", 60.0, 30.0), fx ("b", 60.0, 30.0)]))))
      val () = checkString "overflow: stretch adds nothing" ("(0.0,30.0,60.0,30.0)", over CStretch)
      val () = checkString "overflow: center" ("(0.0,15.0,60.0,30.0)", over CCenter)
      val () = checkString "overflow: end" ("(0.0,0.0,60.0,30.0)", over CEnd)
      val () = checkString "overflow: space-between is start" ("(0.0,30.0,60.0,30.0)", over CSpaceBetween)
      val () = checkString "overflow: space-around is start" ("(0.0,30.0,60.0,30.0)", over CSpaceAround)

      val r = solve { width = 100.0, height = 100.0 }
                (withAlignContent CStart (withWrap WrapReverse (root
                  [fx ("a", 60.0, 10.0), fx ("b", 60.0, 20.0)])))
      val () = checkString "wrap-reverse: first line at the bottom" ("(0.0,90.0,60.0,10.0)", find ("a", r))
      val () = checkString "wrap-reverse: second line above it" ("(0.0,70.0,60.0,20.0)", find ("b", r))
      val r = solve { width = 100.0, height = 100.0 }
                (withAlign Start (withWrap WrapReverse (root [fx ("a", 40.0, 10.0), fx ("b", 40.0, 30.0)])))
      val () = checkString "wrap-reverse: align Start is the bottom edge" ("(0.0,90.0,40.0,10.0)", find ("a", r))
      val r = solve v (withGaps { main = 5.0, cross = 7.0 } (withAlignContent CStart (seven Wrap)))
      val () = checkString "the cross gap separates lines" ("(0.0,34.0,60.0,10.0)", find ("w6", r))
      (* each line flexes on its own: line 1 holds a + b, line 2 holds c *)
      val r = solve { width = 100.0, height = 100.0 }
                (withWrap Wrap (root [ withGrow 1.0 (bs ("a", 40.0)), withGrow 1.0 (bs ("b", 40.0))
                                     , withGrow 1.0 (bs ("c", 40.0)) ]))
      val () = checkStringList "grow per line"
                 (["(0.0,0.0,50.0,50.0)", "(50.0,0.0,50.0,50.0)", "(0.0,50.0,100.0,50.0)"], xs3 r)
      val r = solve { width = 100.0, height = 100.0 }
                (withJustify JEnd (withAlignContent CStart (withWrap Wrap (root
                  [fx ("a", 60.0, 10.0), fx ("b", 60.0, 10.0), fx ("c", 30.0, 10.0)]))))
      val () = checkStringList "justify per line"
                 (["(40.0,0.0,60.0,10.0)", "(10.0,10.0,60.0,10.0)", "(70.0,10.0,30.0,10.0)"], xs3 r)
      val r = solve { width = 100.0, height = 100.0 }
                (withAlign End (withAlignContent CStart (withWrap Wrap (root
                  [fx ("a", 40.0, 10.0), fx ("b", 40.0, 30.0), fx ("c", 70.0, 10.0)]))))
      val () = checkString "align within the line, not the container" ("(0.0,20.0,40.0,10.0)", find ("a", r))
      val () = checkString "next line starts after the tallest item" ("(0.0,30.0,70.0,10.0)", find ("c", r))
      val r = solve { width = 100.0, height = 100.0 }
                (withAlignContent CStart (withWrap Wrap (rootC
                  [fx ("a", 10.0, 60.0), fx ("b", 20.0, 60.0), fx ("c", 10.0, 30.0)])))
      val () = checkStringList "column wrap makes columns"
                 (["(0.0,0.0,10.0,60.0)", "(10.0,0.0,20.0,60.0)", "(10.0,60.0,10.0,30.0)"], xs3 r)
      val r = solve { width = 100.0, height = 100.0 }
                (withAlignContent CStart (withWrap Wrap (root
                  [withOrder 1 (fx ("a", 60.0, 10.0)), fx ("b", 60.0, 10.0)])))
      val () = checkString "order decides the line" ("(0.0,10.0,60.0,10.0)", find ("a", r))
    in
      ()
    end

  fun content () =
    let
      val () = section "flex: content sizing"
      val bar = withTag "bar" (withPadding (uniform 2.0) (withGap 5.0
                  (row [fx ("b1", 30.0, 20.0), fx ("b2", 40.0, 16.0)])))
      val page = rootC [bar, fx ("next", 10.0, 10.0)]
      val () = checkString "measure: leaf" ("30.0x20.0", sz (measure (fx ("b", 30.0, 20.0))))
      val () = checkString "measure: row" ("79.0x24.0", sz (measure bar))
      val () = checkString "measure: column" ("79.0x34.0", sz (measure page))
      val () = checkString "measure: empty node" ("0.0x0.0", sz (measure (node : string node)))
      val () = checkString "measure: padding only" ("6.0x6.0", sz (measure (withPadding (uniform 3.0) (node : string node))))
      val () = checkString "measure: child margins count" ("36.0x30.0",
                 sz (measure (row [withMargin (edge (4.0, 1.0, 6.0, 5.0)) (fx ("b", 30.0, 20.0))])))
      val () = checkString "measure: min and max apply" ("50.0x12.0",
                 sz (measure (withMin { w = 50.0, h = 0.0 } (withMax { w = NONE, h = SOME 12.0 } (row [fx ("b", 30.0, 20.0)])))))
      val () = checkString "measure: width and height override content" ("7.0x9.0",
                 sz (measure (withWidth (SOME 7.0) (withHeight (SOME 9.0) (row [fx ("b", 30.0, 20.0)])))))
      val () = checkString "measure: basis is the main size" ("100.0x20.0",
                 sz (measure (row [withBasis (SOME 100.0) (fx ("b", 30.0, 20.0))])))
      val () = checkString "measure: a wrapping row is one line when unconstrained" ("150.0x10.0",
                 sz (measure (withWrap Wrap (row [fx ("a", 50.0, 10.0), fx ("b", 50.0, 10.0), fx ("c", 50.0, 10.0)]))))
      val r = solve vp page
      val () = checkString "a container is as tall as its content" ("(0.0,0.0,300.0,24.0)", find ("bar", r))
      val () = checkString "its children" ("(37.0,2.0,40.0,16.0)", find ("b2", r))
      val () = checkString "the next box follows it" ("(0.0,24.0,10.0,10.0)", find ("next", r))
      val r = solve vp (withAlign Start page)
      val () = checkString "align Start: as wide as its content" ("(0.0,0.0,79.0,24.0)", find ("bar", r))
      val r = solve vp (root [bar, gr ("rest", 1.0)])
      val () = checkString "in a row: content width" ("(0.0,0.0,79.0,100.0)", find ("bar", r))
      val () = checkString "in a row: the rest grows" ("(79.0,0.0,221.0,100.0)", find ("rest", r))
      (* three levels deep, nothing sized by hand *)
      val r = solve vp (withAlign Start (rootC
                [ withTag "outer" (withPadding (uniform 1.0) (column
                    [ withTag "inner" (withPadding (uniform 1.0) (row [fx ("x", 8.0, 6.0), fx ("y", 4.0, 9.0)]))
                    , fx ("z", 20.0, 5.0) ])) ]))
      val () = checkString "nested: inner" ("(1.0,1.0,20.0,11.0)", find ("inner", r))
      val () = checkString "nested: outer" ("(0.0,0.0,22.0,18.0)", find ("outer", r))
      val () = checkString "nested: z" ("(1.0,12.0,20.0,5.0)", find ("z", r))

      val () = section "flex: measure functions"
      val p400 : string node = para (400.0, 10.0)
      val () = checkString "natural size" ("400.0x10.0", sz (measure p400))
      val () = checkString "with padding" ("406.0x16.0", sz (measure (withPadding (uniform 3.0) p400)))
      val () = checkString "measureWithin wraps" ("180.0x30.0", sz (measureWithin 180.0 p400))
      val () = checkString "measureWithin: padding narrows the text" ("200.0x36.0",
                 sz (measureWithin 200.0 (withPadding (uniform 3.0) p400)))
      val () = checkString "measureWithin: room to spare" ("400.0x10.0", sz (measureWithin 1000.0 p400))
      val () = checkString "measureWithin: nothing width-dependent" ("79.0x24.0", sz (measureWithin 10.0 bar))
      val v = { width = 200.0, height = 300.0 }
      (* in a column the stretched width is 180: three lines *)
      val r = solve v (withPadding (uniform 10.0) (rootC [withTag "t" p400, fx ("after", 5.0, 5.0)]))
      val () = checkString "column: text wraps to the stretched width" ("(10.0,10.0,180.0,30.0)", find ("t", r))
      val () = checkString "column: the next box moves down" ("(10.0,40.0,5.0,5.0)", find ("after", r))
      val r = solve v (withAlign Start (rootC [withTag "t" p400]))
      val () = checkString "column, align Start: fit to the room" ("(0.0,0.0,200.0,20.0)", find ("t", r))
      val r = solve v (withAlign Start (rootC [withTag "t" (para (120.0, 10.0))]))
      val () = checkString "column, align Start: short text keeps its width" ("(0.0,0.0,120.0,10.0)", find ("t", r))
      (* in a row beside a fixed box the text shrinks to 150: three lines *)
      val line = withTag "line" (row [withTag "t" p400, fx ("icon", 50.0, 10.0)])
      val r = solve v (rootC [line, fx ("after", 5.0, 5.0)])
      val () = checkString "row: text takes what the fixed box leaves" ("(0.0,0.0,150.0,30.0)", find ("t", r))
      val () = checkString "row: the row is as tall as the wrapped text" ("(0.0,0.0,200.0,30.0)", find ("line", r))
      val () = checkString "row: the next box moves down" ("(0.0,30.0,5.0,5.0)", find ("after", r))
      val () = checkString "measureWithin of that row" ("200.0x30.0", sz (measureWithin 200.0 line))
      val r = solve v (rootC [withTag "t" (withMax { w = SOME 100.0, h = NONE } p400)])
      val () = checkString "max width wraps the text" ("(0.0,0.0,100.0,40.0)", find ("t", r))
      val r = solve v (rootC [withTag "t" (withWidth (SOME 80.0) p400)])
      val () = checkString "definite width wraps the text" ("(0.0,0.0,80.0,50.0)", find ("t", r))
      val r = solve v (rootC [withTag "t" (withHeight (SOME 12.0) p400)])
      val () = checkString "definite height wins" ("(0.0,0.0,200.0,12.0)", find ("t", r))
      (* two levels of wrapping content: the card is 100 wide, so 80 inside *)
      val card = withTag "card" (withWidth (SOME 100.0) (withPadding (uniform 10.0)
                   (column [withTag "title" (para (120.0, 10.0)), withTag "body" (para (400.0, 10.0))])))
      val r = solve v (withAlign Start (root [card]))
      val () = checkString "card: title wraps to two lines" ("(10.0,10.0,80.0,20.0)", find ("title", r))
      val () = checkString "card: body wraps to five lines" ("(10.0,30.0,80.0,50.0)", find ("body", r))
      val () = checkString "card: height follows" ("(0.0,0.0,100.0,90.0)", find ("card", r))
      (* a wrapping row of chips inside a column gets the height of its lines *)
      val chips = withTag "chips" (withWrap Wrap (withGaps { main = 5.0, cross = 3.0 }
                    (row (List.tabulate (7, fn i => fx ("c" ^ Int.toString i, 60.0, 10.0))))))
      val r = solve v (rootC [chips, fx ("after", 5.0, 5.0)])
      val () = checkString "wrapping row: three lines and two gaps high" ("(0.0,0.0,200.0,36.0)", find ("chips", r))
      val () = checkString "wrapping row: last chip" ("(0.0,26.0,60.0,10.0)", find ("c6", r))
      val () = checkString "wrapping row: the next box follows" ("(0.0,36.0,5.0,5.0)", find ("after", r))
      (* fit-content: the natural 450 is more than the 200 on offer, the widest
         chip is less, so the box takes all 200 *)
      val () = checkString "measureWithin: wrapping row" ("200.0x36.0", sz (measureWithin 200.0 chips))
      (* the same with a maximum of its own on the row, which does not bind *)
      val r = solve v (rootC [withTag "r" (withMax { w = SOME 300.0, h = NONE }
                                (row [withTag "t" (para (500.0, 10.0))]))])
      val () = checkString "a max above the room: the row" ("(0.0,0.0,200.0,30.0)", find ("r", r))
      val () = checkString "a max above the room: the text" ("(0.0,0.0,200.0,30.0)", find ("t", r))
      val calls = ref 0
      val counted = text (fn a => (calls := !calls + 1; { w = 10.0, h = 10.0 }))
      val _ = solve v (rootC [withTag "t" counted])
      val () = checkBool "the measure function is called, and not for widths above its natural size"
                 (true, !calls >= 1 andalso !calls <= 2)
      val r = solve v (rootC [withTag "t" (withChildren [fx ("k", 5.0, 5.0)] p400)])
      val () = checkString "a measure function is ignored on a node with children" ("(0.0,0.0,200.0,5.0)", find ("t", r))

      (* the example in the README *)
      val () = section "flex: README example"
      fun label chars =
        text (fn NONE => { w = 6.0 * real chars, h = 14.0 }
               | SOME w => if w >= 6.0 * real chars
                           then { w = 6.0 * real chars, h = 14.0 }
                           else { w = w, h = 14.0 * Real.realCeil (6.0 * real chars / w) })
      val page =
        withPadding (uniform 10.0) (withGap 8.0 (column
          [ withTag "text" (label 100)
          , withJustify JEnd (row [withTag "ok" (withShrink 0.0 (sized (48.0, 24.0)))]) ]))
      val r = solve { width = 220.0, height = 300.0 } page
      val () = checkString "text: three lines" ("(10.0,10.0,200.0,42.0)", find ("text", r))
      val () = checkString "ok: below, at the right edge" ("(162.0,60.0,48.0,24.0)", find ("ok", r))
      val () = checkString "measureWithin" ("220.0x94.0", sz (measureWithin 220.0 page))
      val () = checkString "measure" ("620.0x66.0", sz (measure page))

      val () = section "flex: fromBox"
      val lbox =
        Layout.withTag "root" (Layout.withPadding (uniform 8.0) (Layout.withGap 8.0 (Layout.column
          [ Layout.withBasis (SOME 32.0) (Layout.leaf ("header", { w = 0.0, h = 0.0 }))
          , Layout.withTag "body" (Layout.withGrow 1.0 (Layout.withBasis (SOME 0.0) (Layout.withGap 8.0 (Layout.row
              [ Layout.withBasis (SOME 80.0) (Layout.leaf ("sidebar", { w = 0.0, h = 0.0 }))
              , Layout.withGrow 1.0 (Layout.leaf ("content", { w = 0.0, h = 0.0 })) ]))))
          , Layout.withBasis (SOME 24.0) (Layout.leaf ("footer", { w = 0.0, h = 0.0 })) ])))
      val dvp = { width = 320.0, height = 200.0 }
      val () = checkBool "dashboard: same rects as Layout.solve" (true,
                 listEq (Layout.solve dvp lbox, solve dvp (fromBox lbox)))
      val () = checkString "dashboard: content" ("(96.0,48.0,216.0,112.0)", find ("content", solve dvp (fromBox lbox)))
      (* leaves with a minimum and no basis: Layout starts them at that
         minimum, 100 and 20, and shares the other 180 *)
      fun lgrow (tag, w) = Layout.withGrow 1.0 (Layout.leaf (tag, { w = w, h = w }))
      val mins = [lgrow ("a", 100.0), lgrow ("b", 20.0)]
      fun same v b = listEq (Layout.solve v b, solve v (fromBox b))
      val () = checkString "a leaf's min is its base: as in Layout" ("(0.0,0.0,190.0,100.0)",
                 find ("a", solve vp (fromBox (Layout.withTag "root" (Layout.row mins)))))
      val () = checkBool "in a row and in a column" (true,
                 same vp (Layout.row mins) andalso same { width = 50.0, height = 300.0 } (Layout.column mins))
      val over = Layout.withTag "root" (Layout.row
                   [ Layout.withBasis (SOME 200.0) (Layout.leaf ("a", { w = 0.0, h = 0.0 }))
                   , Layout.withBasis (SOME 200.0) (Layout.leaf ("b", { w = 0.0, h = 0.0 })) ])
      val () = checkString "fromBox never shrinks" ("(200.0,0.0,200.0,100.0)", find ("b", solve vp (fromBox over)))
      val () = checkString "withShrink turns shrinking on" ("(150.0,0.0,150.0,100.0)",
                 find ("b", solve vp (withChildren
                   (List.map (fn t => withShrink 1.0 (bs (t, 200.0))) ["a", "b"]) (fromBox over))))
    in
      ()
    end

  (* Cases where an earlier version of this module departed from the
     specification. Each was also laid out by Chrome 157 (box-sizing:
     border-box, min-width and min-height 0), which gives the same numbers. *)
  fun browser () =
    let
      (* text of n glyphs of 10 x 10 that wrap; never narrower than a glyph *)
      fun glyphs n =
        text (fn NONE => { w = 10.0 * real n, h = 10.0 }
               | SOME w =>
                   let val per = Int.max (1, Real.floor ((w + 1E~6) / 10.0))
                   in if per >= n then { w = 10.0 * real n, h = 10.0 }
                      else { w = w, h = 10.0 * real ((n + per - 1) div per) }
                   end)
      fun t name n = withTag name n
      fun at (w, h) = { width = w, height = h }
      fun minw w = withMin { w = w, h = 0.0 }
      fun maxw w = withMax { w = SOME w, h = NONE }
      fun flex1 n = withGrow 1.0 (withBasis (SOME 0.0) n)
      fun rects names r = List.map (fn k => find (k, r)) names

      val () = section "flex: base size is not clamped (9.2 step 3)"
      (* bases 0 and 0 share 300: 150 each; a is held at 200, b has the rest *)
      val r = solve (at (300.0, 20.0)) (root [minw 200.0 (gr ("a", 1.0)), gr ("b", 1.0)])
      val () = checkStringList "min is not a base"
                 (["(0.0,0.0,200.0,20.0)", "(200.0,0.0,100.0,20.0)"], rects ["a", "b"] r)
      val r = solve (at (300.0, 20.0)) (root [minw 60.0 (gr ("a", 1.0)), gr ("b", 1.0), gr ("c", 1.0)])
      val () = checkStringList "a min below the share changes nothing"
                 (["(0.0,0.0,100.0,20.0)", "(100.0,0.0,100.0,20.0)", "(200.0,0.0,100.0,20.0)"], xs3 r)
      (* 200 + 100 in 150 (the hypothetical 100 + 100 is too much as well):
         a wants 200 - 100, b 100 - 50 *)
      val r = solve (at (150.0, 20.0))
                (root [maxw 100.0 (t "a" (withWidth (SOME 200.0) node)), t "b" (withWidth (SOME 100.0) node)])
      val () = checkStringList "max is not a base"
                 (["(0.0,0.0,100.0,20.0)", "(100.0,0.0,50.0,20.0)"], rects ["a", "b"] r)
      val r = solve (at (20.0, 300.0))
                (rootC [withMin { w = 0.0, h = 200.0 } (gr ("a", 1.0)), gr ("b", 1.0)])
      val () = checkStringList "the same in a column"
                 (["(0.0,0.0,20.0,200.0)", "(0.0,200.0,20.0,100.0)"], rects ["a", "b"] r)

      val () = section "flex: shrink is weighted by the inner size (9.7 step 4c)"
      (* weights 60 and 100, 50 too much: a loses 18.75, b 31.25 *)
      val r = solve (at (150.0, 20.0))
                (root [ withPadding (edge (0.0, 20.0, 0.0, 20.0)) (t "a" (withWidth (SOME 100.0) node))
                      , t "b" (withWidth (SOME 100.0) node) ])
      val () = checkStringList "padding does not shrink"
                 (["(0.0,0.0,81.25,20.0)", "(81.25,0.0,68.75,20.0)"], rects ["a", "b"] r)
      (* a's basis 5 is below its padding 30, which is then its base: 130 in
         100, and only b has anything to give *)
      val r = solve (at (100.0, 20.0))
                (root [ withPadding (edge (0.0, 15.0, 0.0, 15.0)) (bs ("a", 5.0)), bs ("b", 100.0) ])
      val () = checkStringList "a basis below the padding"
                 (["(0.0,0.0,30.0,20.0)", "(30.0,0.0,70.0,20.0)"], rects ["a", "b"] r)
      (* and when growing: bases 30 and 0, 70 shared by weight 1 : 1 *)
      val r = solve (at (100.0, 20.0))
                (root [ withPadding (edge (0.0, 15.0, 0.0, 15.0)) (withGrow 1.0 (bs ("a", 5.0)))
                      , withGrow 1.0 (bs ("b", 0.0)) ])
      val () = checkString "a basis below the padding, growing" ("(0.0,0.0,65.0,20.0)", find ("a", r))

      val () = section "flex: content is measured at the used width (9.4 step 7)"
      (* the text has 200 - 32 - 8 = 160: 16 glyphs a line, two lines *)
      val r = solve (at (200.0, 300.0))
                (rootC [ t "row" (withGap 8.0 (row [ withShrink 0.0 (sized (32.0, 32.0)), t "text" (flex1 (glyphs 30)) ]))
                       , fx ("foot", 20.0, 20.0) ])
      val () = checkStringList "icon and flex-1 text, then a footer"
                 (["(0.0,0.0,200.0,32.0)", "(40.0,0.0,160.0,32.0)", "(0.0,32.0,20.0,20.0)"],
                  rects ["row", "text", "foot"] r)
      val r = solve (at (200.0, 300.0))
                (rootC [t "row" (row [t "text" (flex1 (glyphs 3))]), fx ("foot", 20.0, 20.0)])
      val () = checkStringList "flex-1 text on its own is one line"
                 (["(0.0,0.0,200.0,10.0)", "(0.0,10.0,20.0,20.0)"], rects ["row", "foot"] r)
      val r = solve (at (100.0, 300.0)) (withAlign Start (root [t "text" (withWidth (SOME 200.0) (glyphs 20))]))
      val () = checkString "text of width 200 shrunk to 100" ("(0.0,0.0,100.0,20.0)", find ("text", r))
      val r = solve (at (200.0, 300.0))
                (withAlign Start (root [t "text" (withGrow 1.0 (withWidth (SOME 50.0) (glyphs 20)))]))
      val () = checkString "text of width 50 grown to 200" ("(0.0,0.0,200.0,10.0)", find ("text", r))
      val r = solve (at (200.0, 300.0))
                (withAlign Start (root [t "panel" (withGrow 1.0 (withWidth (SOME 50.0) (column [glyphs 20])))]))
      val () = checkString "the same one level down" ("(0.0,0.0,200.0,10.0)", find ("panel", r))
      (* stretched to 200, 100 for each: one line; at the row's natural width,
         60, the first would have 30 and need two *)
      val r = solve (at (200.0, 300.0))
                (rootC [t "row" (row [flex1 (glyphs 5), flex1 (glyphs 1)]), fx ("foot", 20.0, 20.0)])
      val () = checkString "a stretched child is measured stretched" ("(0.0,0.0,200.0,10.0)", find ("row", r))
      (* two columns of half the room each: 10 and 5 glyphs to a line *)
      val r = solve (at (200.0, 300.0))
                (rootC [ t "row" (row [ flex1 (column [glyphs 20]), flex1 (column [row [flex1 (glyphs 12), flex1 node]]) ])
                       , fx ("foot", 20.0, 20.0) ])
      val () = checkString "columns inside flex-1 children" ("(0.0,0.0,200.0,30.0)", find ("row", r))

      val () = section "flex: intrinsic widths (9.9)"
      fun cell w = withWidth (SOME w) (withHeight (SOME 10.0) node)
      val next = fx ("next", 20.0, 10.0)
      fun inner n = solve (at (500.0, 100.0)) (withAlign Start (root [t "in" n, next]))
      val () = checkStringList "basis 0 on growing children does not hide their width"
                 (["(0.0,0.0,80.0,10.0)", "(80.0,0.0,20.0,10.0)"],
                  rects ["in", "next"] (inner (row [flex1 (cell 50.0), flex1 (cell 30.0)])))
      (* 50 is capped by basis 40 (it cannot grow); 30 is raised to basis 45
         (it cannot shrink) *)
      val () = checkString "an inflexible basis counts" ("(0.0,0.0,85.0,10.0)",
                 find ("in", inner (row [ withBasis (SOME 40.0) (cell 50.0)
                                        , withGrow 1.0 (withShrink 0.0 (withBasis (SOME 45.0) (cell 30.0))) ])))
      val () = checkStringList "max on a row of text does not inflate it"
                 (["(0.0,0.0,50.0,10.0)", "(50.0,0.0,20.0,10.0)"],
                  rects ["in", "next"] (inner (maxw 300.0 (row [withGrow 1.0 (glyphs 5)]))))
      val () = checkStringList "a wrapping column is as wide as its lines"
                 (["(0.0,0.0,40.0,20.0)", "(40.0,0.0,20.0,10.0)"],
                  rects ["in", "next"] (inner (withHeight (SOME 20.0) (withWrap Wrap (column
                    [cell 20.0, cell 20.0, cell 20.0, cell 20.0])))))
      (* no height of its own, but stretched to 20: definite all the same
         (9.8 rule 1), also through a row in between *)
      val cols = withWrap Wrap (column [cell 20.0, cell 20.0, cell 15.0])
      val r = solve (at (500.0, 20.0)) (root [t "in" cols, next])
      val () = checkString "also when stretched to its height" ("(0.0,0.0,35.0,20.0)", find ("in", r))
      val r = solve (at (500.0, 20.0)) (root [t "in" (row [cols]), next])
      val () = checkString "and one level down" ("(0.0,0.0,35.0,20.0)", find ("in", r))
      (* as a column's child, squeezed from 30 to 20 high: two lines now *)
      val r = solve (at (500.0, 20.0)) (withAlign Start (rootC [t "in" cols]))
      val () = checkString "and when its parent shrinks it" ("(0.0,0.0,35.0,20.0)", find ("in", r))
      val () = checkString "one line when nothing limits it" ("20.0x30.0", sz (measure cols))
      val () = checkString "a height on the row around it" ("(0.0,0.0,35.0,20.0)",
                 find ("in", inner (withHeight (SOME 20.0) (row [cols]))))
      val low = withMax { w = NONE, h = SOME 20.0 }
      val () = checkString "a maximum height of its own" ("(0.0,0.0,35.0,20.0)", find ("in", inner (low cols)))
      (* here the box around it has no definite height, so neither has the
         child it holds to 20 (9.8): it keeps the width of one line *)
      fun held n = find ("deep", inner (withWidth (SOME 100.0) (low n)))
      val () = checkStringList "but not a height that is not definite"
                 (["(0.0,0.0,20.0,20.0)", "(0.0,0.0,20.0,20.0)"],
                  [held (withAlign Start (column [t "deep" cols])), held (row [t "deep" cols])])
      (* p is 60 wide and two lines high when its column's natural width is
         sought, 40 wide and three lines high in the end *)
      val r = solve (at (40.0, 100.0))
                (withAlign Start (root [withWrap Wrap (column [t "p" (maxw 60.0 (glyphs 12))])]))
      val () = checkString "text measured at two widths" ("(0.0,0.0,40.0,30.0)", find ("p", r))
      (* fit-content: the min-content widths are 60 and one chip of 10, so the
         row is 70 wide; 60 + 90 shrink to 28 + 42, four chips to a line *)
      val chips = withWrap Wrap (row (List.tabulate (9, fn _ => withShrink 0.0 (sized (10.0, 10.0)))))
      val r = solve (at (40.0, 100.0)) (withAlign Start (rootC [t "in" (row [cell 60.0, t "chips" chips])]))
      val () = checkStringList "not narrower than its min-content width"
                 (["(0.0,0.0,70.0,30.0)", "(28.0,0.0,42.0,30.0)"], rects ["in", "chips"] r)

      val () = section "flex: safe overflow fallback (8.2)"
      fun over (d, j) = find ("a", solve (at (100.0, 20.0)) (withJustify j (withDir d (root [fx ("a", 150.0, 10.0)]))))
      val () = checkStringList "space-around, space-evenly: the start edge"
                 (["(0.0,0.0,150.0,10.0)", "(0.0,0.0,150.0,10.0)"], [over (Row, SpaceAround), over (Row, SpaceEvenly)])
      (* "safe" is about the physical edge: nothing is cut off at the left *)
      val () = checkStringList "and in a reversed row the same edge"
                 (["(0.0,0.0,150.0,10.0)", "(0.0,0.0,150.0,10.0)", "(-50.0,0.0,150.0,10.0)"],
                  List.map (fn j => over (RowReverse, j)) [SpaceAround, SpaceEvenly, SpaceBetween])
      fun lines w = solve (at (100.0, 30.0)) (withAlignContent CSpaceAround (withWrap w
                      (root [fx ("a", 60.0, 30.0), fx ("b", 60.0, 30.0)])))
      val () = checkStringList "align-content space-around"
                 (["(0.0,0.0,60.0,30.0)", "(0.0,30.0,60.0,30.0)"], rects ["a", "b"] (lines Wrap))
      val () = checkStringList "and with wrap-reverse"
                 (["(0.0,30.0,60.0,30.0)", "(0.0,0.0,60.0,30.0)"], rects ["a", "b"] (lines WrapReverse))

      val () = section "flex: rounding never wraps"
      (* each box is content-sized, so its content fits exactly; padding in
         tenths makes (a + b) - b differ from a in the last bit *)
      val () = reseed 99
      val () = checkBool "500 content-sized boxes keep their text and chips on one line"
        (true, all 500 (fn _ =>
           let
             fun tenth () = real (1 + rnd 99) / 10.0
             fun pad n = withPadding (edge (tenth (), tenth (), tenth (), tenth ())) n
             fun word () = let val w = tenth () in para (w, 1.0) end
             val line = withTag "l" (pad (withAlign Start (withGap (tenth ()) (row [pad (word ()), word (), pad (word ())]))))
             val chips = withTag "c" (pad (withWrap Wrap (withGap (tenth ()) (row
                           (List.tabulate (4, fn _ => withShrink 0.0 (sized (tenth (), 1.0))))))))
             val Layout.Laid t = solveTree { width = 500.0, height = 500.0 }
                                   (pad (withAlign Start (column [line, chips])))
             fun flat (Layout.Laid k) =
               case #children k of
                   [] => #h (#content k) < 1.5
                 | ks => List.all flat ks
             fun oneLine (Layout.Laid k) = #h (#content k) < 1.5
           in
             List.all flat (#children t) andalso oneLine (List.last (#children t))
           end))
    in
      ()
    end

  (* Layout boxes on which Layout.solve and Flex.solve o fromBox agree: every
     child has a basis, nothing overflows, containers stretch, and grow
     weights sum to 0 or at least 1. *)
  fun genAgree depth : string Layout.box =
    let
      val () = counter := !counter + 1
      val tag = "n" ^ Int.toString (!counter)
      fun small () : edges =
        { top = real (rnd 5) / 4.0, right = real (rnd 5) / 4.0
        , bottom = real (rnd 5) / 4.0, left = real (rnd 5) / 4.0 }
      val basis = case depth of 0 => real (rnd 33) / 4.0 | 1 => 50.0 | _ => 220.0
      val n = if depth = 0 then 0 else 1 + rnd 4
      val growing = rnd 2 = 0
      val kids =
        List.tabulate (n, fn i =>
          Layout.withGrow (if not growing then 0.0 else if i = 0 then 1.0
                           else pick [0.0, 1.0, 2.0, 0.5])
            (genAgree (depth - 1)))
      val leavesOnly = depth = 1
    in
      Layout.Box
        { dir = pick [Layout.Row, Layout.Column]
        , justify = pick [Layout.JStart, Layout.JCenter, Layout.JEnd, Layout.SpaceBetween, Layout.SpaceAround]
        , align = if leavesOnly then pick [Start, Center, End, Stretch] else Stretch
        , grow = 0.0, basis = SOME basis
        , padding = if depth = 0 then noEdges else small (), margin = small ()
        , gap = real (rnd 5) / 4.0
        , min = if depth = 0 then { w = real (rnd 33) / 4.0, h = real (rnd 33) / 4.0 }
                else { w = 0.0, h = 0.0 }
        , tag = SOME tag, children = kids }
    end

  fun properties () =
    let
      val () = section "flex: properties"
      val () = reseed 31337
      val () = counter := 0
      val dg = ref (0w0 : Word32.word)
      val () = checkBool "1500 random trees: one rect per node, source pre-order, finite, within min and max"
        (true, all 1500 (fn _ =>
           let
             val sp = genSpec true 3
             val v = { width = real (rnd 400), height = real (rnd 300) / 3.0 }
             val r = solve v (build sp)
             val pre = specPre sp
             val m = measure (build sp)
             val mw = measureWithin (#width v) (build sp)
             val () = dg := Word32.xorb (Word32.* (!dg, 0w31), digest r)
             val () = dg := digestStr (bits (#w m) ^ bits (#h m) ^ bits (#w mw) ^ bits (#h mw), !dg)
           in
             List.length r = specNodes sp
             andalso ListPair.allEq (fn ((t, rc : rect), sp as S s) =>
                       t = #tag s andalso Real.isFinite (#x rc) andalso Real.isFinite (#y rc)
                       andalso Real.isFinite (#w rc) andalso Real.isFinite (#h rc)
                       andalso within (sp, rc)) (r, pre)
             andalso listEq (r, Layout.flatten (solveTree v (build sp)))
           end))
      val () = checkString "exact-bit digest of those layouts and their measures" ("FBE79F16", Word32.toString (!dg))

      val () = reseed 777
      val () = checkBool "1000 random trees: doubling every length doubles every rect exactly"
        (true, all 1000 (fn _ =>
           let
             val sp = genSpec true 3
             val w = real (rnd 400) and h = real (rnd 300)
             val a = solve { width = w, height = h } (build sp)
             val b = solve { width = 2.0 * w, height = 2.0 * h } (build (mapSpec (2.0, false) sp))
           in
             listEq (List.map (fn (t, { x, y, w, h }) =>
                       (t, { x = 2.0 * x, y = 2.0 * y, w = 2.0 * w, h = 2.0 * h })) a, b)
           end))
      val () = reseed 4711
      (* `basis` is kept on the root's children only. The axes are not alike
         for a container sized by its content: a row's width is the sum of its
         children's width contributions (9.9.1), a column's height is that of
         its laid-out children, each at its flex base size (9.2 step 4). *)
      val () = checkBool "1000 random trees without wrapping: transposing the tree transposes every rect exactly"
        (true, all 1000 (fn _ =>
           let
             val sp = withSpecKids (withSpecKids dropBasis) (genSpec false 3)
             val w = real (rnd 400) and h = real (rnd 300)
             val a = solve { width = w, height = h } (build sp)
             val b = solve { width = h, height = w } (build (mapSpec (1.0, true) sp))
           in
             listEq (List.map (fn (t, { x, y, w, h }) => (t, { x = y, y = x, w = h, h = w })) a, b)
           end))
      val () = reseed 55
      val () = checkBool "1000 random boxes: fromBox agrees with Layout.solve where the two models coincide"
        (true, all 1000 (fn _ =>
           let
             val b = Layout.withGrow 1.0 (genAgree 3)
             val v = { width = 1000.0 + real (rnd 50), height = 1000.0 + real (rnd 50) }
           in
             listNear (Layout.solve v b, solve v (fromBox b))
           end))
      (* children that grow (sum >= 1) with no max exactly fill the line *)
      val () = reseed 8
      val () = checkBool "500 random rows: growing children fill the content box"
        (true, all 500 (fn _ =>
           let
             val n = 1 + rnd 6
             val gap = real (rnd 5)
             val ms = List.tabulate (n, fn _ => real (rnd 4))
             val kids =
               List.tabulate (n, fn i =>
                 withMargin (Layout.symmetric { horizontal = List.nth (ms, i), vertical = 0.0 })
                   (withGrow (if i = 0 then 1.0 else pick [0.0, 1.0, 3.0, 0.5])
                      (withMin { w = real (rnd 3) * 40.0, h = 0.0 } (bs ("k", real (rnd 30))))))
             val Layout.Laid t = solveTree { width = 1000.0, height = 50.0 }
                                   (withPadding (uniform 3.0) (withGap gap (root kids)))
             val used =
               ListPair.foldl (fn (Layout.Laid k, m, acc) => acc + #w (#rect k) + 2.0 * m)
                              0.0 (#children t, ms)
               + gap * real (n - 1)
           in
             Real.abs (used - 994.0) < 1E~9
           end))
      (* shrinkable children with no min exactly fill an overfull line *)
      val () = checkBool "500 random rows: shrinking children fill the content box"
        (true, all 500 (fn _ =>
           let
             val n = 1 + rnd 6
             val kids = List.tabulate (n, fn i =>
                          withShrink (if i = 0 then 1.0 else pick [0.0, 1.0, 2.0])
                            (bs ("k", 100.0 + real (rnd 100))))
             val Layout.Laid t = solveTree { width = 90.0, height = 50.0 } (root kids)
             val used = List.foldl (fn (Layout.Laid k, acc) => acc + #w (#rect k)) 0.0 (#children t)
             val fixed = List.foldl (fn (Layout.Laid k, acc) =>
                           if #w (#rect k) >= 100.0 then acc + #w (#rect k) else acc) 0.0 (#children t)
           in
             (* unless the unshrinkable ones alone overflow *)
             Real.abs (used - 90.0) < 1E~9 orelse fixed > 90.0
           end))
      (* wrapped fixed boxes: every line fits unless it holds a single box *)
      val () = checkBool "500 random wrapping rows: no line overflows unless it holds one box"
        (true, all 500 (fn _ =>
           let
             val n = 1 + rnd 30
             val w = 50.0 + real (rnd 200)
             val gap = real (rnd 6)
             val Layout.Laid t =
               solveTree { width = w, height = 500.0 }
                 (withAlignContent CStart (withGap gap (withWrap Wrap (root
                   (List.tabulate (n, fn _ => fx ("k", 10.0 + real (rnd 90), 10.0)))))))
             val rects = List.map (fn Layout.Laid k => #rect k) (#children t)
             fun alone (r : rect) =
               List.length (List.filter (fn (q : rect) => Real.== (#y q, #y r)) rects) = 1
           in
             List.all (fn r => #x r + #w r <= w + 1E~9 orelse alone r) rects
             andalso List.all (fn r => #x r >= 0.0) rects
           end))

      val () = section "flex: hostile input"
      val nan = 0.0 / 0.0
      val inf = 1.0 / 0.0
      fun h () = pick [nan, inf, ~inf, ~5.0, 0.0, 3.0, 40.0, 1E308, ~1E308, 5E~324, 1E~300]
      fun he () : edges = { top = h (), right = h (), bottom = h (), left = h () }
      fun ho () = if rnd 2 = 0 then SOME (h ()) else NONE
      fun hostile depth : string node =
        let
          val n = if depth = 0 then 0 else rnd 4
          val kids = List.tabulate (n, fn _ => hostile (depth - 1))
          val base = if n = 0 andalso rnd 2 = 0
                     then text (fn _ => { w = h (), h = h () })
                     else withChildren kids node
          fun b () = rnd 4 = 0
        in
          (withTag "h" o withDir (pick [Row, Column, RowReverse, ColumnReverse])
           o withWrap (pick [NoWrap, Wrap, WrapReverse])
           o withJustify (pick [JStart, JCenter, JEnd, SpaceBetween, SpaceAround, SpaceEvenly])
           o withAlign (pick [Start, Center, End, Stretch])
           o withAlignContent (pick [CStart, CCenter, CEnd, CStretch, CSpaceBetween, CSpaceAround])
           o withGrow (h ()) o withShrink (h ()) o withBasis (ho ())
           o withWidth (ho ()) o withHeight (ho ())
           o withMin { w = h (), h = h () } o withMax { w = ho (), h = ho () }
           o withPadding (he ()) o withMargin (he ())
           o withMarginAuto { top = b (), right = b (), bottom = b (), left = b () }
           o withGaps { main = h (), cross = h () }) base
        end
      val () = reseed 666
      val () = checkBool "2000 trees of NaN, infinities, negatives and extreme magnitudes: no exception, every rect finite"
        (true, all 2000 (fn _ =>
           let
             val nd = hostile 3
             val v = { width = h (), height = h () }
             val r = solve v nd
             val m = measure nd
             val mw = measureWithin (h ()) nd
           in
             List.all (fn (_, rc : rect) =>
               Real.isFinite (#x rc) andalso Real.isFinite (#y rc)
               andalso Real.isFinite (#w rc) andalso Real.isFinite (#h rc)
               andalso #w rc >= 0.0 andalso #h rc >= 0.0) r
             andalso Real.isFinite (#w m) andalso Real.isFinite (#h m)
             andalso Real.isFinite (#w mw) andalso Real.isFinite (#h mw)
           end handle _ => false))
      val r = solve vp (root [withGrow nan (bs ("a", 10.0)), withGrow (~1.0) (bs ("b", 20.0)), gr ("c", inf)])
      val () = checkStringList "NaN, negative and infinite grow count as 0"
                 (["(0.0,0.0,10.0,100.0)", "(10.0,0.0,20.0,100.0)", "(30.0,0.0,0.0,100.0)"], xs3 r)
      val r = solve vp (root [withMargin (edge (0.0, 0.0, 0.0, ~30.0)) (bs ("a", 50.0)), bs ("b", 50.0)])
      val () = checkString "negative margins stay legal" ("(-30.0,0.0,50.0,100.0)", find ("a", r))
      val () = checkString "and pull the next box along" ("(20.0,0.0,50.0,100.0)", find ("b", r))
      val r = solve vp (withPadding (uniform (~10.0)) (withGap (~10.0) (root [bs ("a", 50.0), bs ("b", 50.0)])))
      val () = checkString "negative padding and gap count as 0" ("(50.0,0.0,50.0,100.0)", find ("b", r))
      val r = solve vp (root [withBasis (SOME nan) (withWidth (SOME inf) (withMax { w = SOME nan, h = NONE } (gr ("a", 1.0))))])
      val () = checkString "non-finite basis, width and max count as unset" ("(0.0,0.0,300.0,100.0)", find ("a", r))
      val r = solve { width = ~10.0, height = nan } (root [fx ("a", 5.0, 5.0)])
      val () = checkString "a hostile viewport is empty" ("(0.0,0.0,0.0,0.0)", find ("root", r))
      fun allFinite r =
        List.all (fn (_, { x, y, w, h } : rect) =>
                    List.all Real.isFinite [x, y, w, h]) r
      val v100 = { width = 100.0, height = 100.0 }
      val () = checkBool "two children 1E308 wide" (true,
                 allFinite (solve v100 (row [sized (1E308, 1.0), sized (1E308, 1.0)])))
      val () = checkBool "two children of grow 1E308" (true,
                 allFinite (solve v100 (row [withGrow 1E308 node, withGrow 1E308 node])))
      val () = checkStringList "and they share equally"
                 (["(0.0,0.0,150.0,100.0)", "(150.0,0.0,150.0,100.0)"],
                  let val r = solve vp (root [gr ("a", 1E308), gr ("b", 1E308)])
                  in [find ("a", r), find ("b", r)] end)
      val () = checkBool "shrink 1E300 on a base of 1E10" (true,
                 allFinite (solve v100 (row [ withShrink 1E300 (withBasis (SOME 1E10) node)
                                            , withShrink 1E300 (withBasis (SOME 1E10) node) ])))
      val () = checkBool "margins of both signs at 1E308" (true,
                 allFinite (solve v100 (row [ withMargin (uniform 1E308) (sized (1.0, 1.0))
                                            , withMargin (uniform (~1E308)) (sized (1.0, 1.0)) ])))
      val () = checkRaises "an exception from a measure function propagates"
                 (fn () => solve vp (rootC [text (fn _ => raise Fail "boom")]))
    in
      ()
    end

  fun big () =
    let
      val () = section "flex: large inputs"
      (* 98000 growing children whose caps cycle through 1..7 share 245000:
         per group of seven, 1 + 2 + 5 s = 17.5 gives s = 2.9 *)
      val n = 98000
      val kids = List.tabulate (n, fn i =>
                   withMax { w = SOME (real (i mod 7 + 1)), h = NONE } (gr ("k", 1.0)))
      val Layout.Laid t = solveTree { width = 245000.0, height = 10.0 } (root kids)
      val rects = List.map (fn Layout.Laid k => #rect k) (#children t)
      val () = checkInt "98000 capped growers: one rect each" (n, List.length rects)
      val () = checkString "98000 capped growers: a capped child" ("2.0", fmtReal (#w (List.nth (rects, 1))))
      val () = checkString "98000 capped growers: an uncapped child" ("2.9", fmtReal (#w (List.nth (rects, 6))))
      val last = List.last rects
      val () = checkBool "98000 capped growers: the line is filled" (true,
                 Real.abs (#x last + #w last - 245000.0) < 1E~3)
      (* 100000 boxes of 10 wrapped into lines of 100 *)
      val n = 100000
      val r = solve { width = 1000.0, height = 10.0 }
                (withAlignContent CStart (withWrap Wrap (root
                  (List.tabulate (n, fn i => fx ("k", 10.0, 10.0))))))
      val () = checkInt "100000 wrapped boxes: one rect each" (n + 1, List.length r)
      val () = checkString "100000 wrapped boxes: the last one" ("(990.0,9990.0,10.0,10.0)", rs (#2 (List.last r)))
      (* 100000 boxes ordered by (7919 i) mod 1000: every order value occurs
         100 times, so box 1 (order 919) is preceded by 91900 others, and box
         99999 (order 7919 * 999 mod 1000 = 81, last of its 100) by 8199 *)
      val r = solve { width = 10.0, height = 10.0 }
                (root (List.tabulate (n, fn i =>
                   withOrder ((7919 * (i mod 1000)) mod 1000) (fx (if i = 1 then "one" else "k", 1.0, 1.0)))))
      val () = checkString "100000 ordered boxes: stable sort" ("(91900.0,0.0,1.0,1.0)", find ("one", r))
      val () = checkString "100000 ordered boxes: the last in source order"
                 ("(8199.0,0.0,1.0,1.0)", rs (#2 (List.last r)))
      val () = checkString "100000 boxes: measure" ("100000.0x1.0",
                 sz (measure (row (List.tabulate (n, fn _ => fx ("k", 1.0, 1.0))))))
      (* a chain 100000 deep, each level padded by 1/8, sized by its content *)
      val depth = 100000
      fun chain (0, acc) = acc
        | chain (k, acc) = chain (k - 1, withPadding (uniform 0.125) (row [acc]))
      val deep = chain (depth, fx ("leaf", 5.0, 3.0))
      val () = checkString "chain of 100000: measure" ("25005.0x25003.0", sz (measure deep))
      val r = solve { width = 30000.0, height = 25003.0 } deep
      val () = checkInt "chain of 100000: one rect per node" (depth + 1, List.length r)
      val () = checkString "chain of 100000: innermost" ("(12500.0,12500.0,5.0,3.0)", rs (#2 (List.last r)))
      (* wrapping text under 20480 levels, each padded by 5/1024: 800 of the
         1000 are left, so the 1500-wide text takes two lines *)
      fun chainC (0, acc) = acc
        | chainC (k, acc) = chainC (k - 1, withPadding (uniform (5.0 / 1024.0)) (column [acc]))
      val calls = ref 0
      fun counted (w0, lh) =
        text (fn NONE => (calls := !calls + 1; { w = w0, h = lh })
               | SOME w => (calls := !calls + 1; { w = w, h = lh * Real.realCeil (w0 / w) }))
      val r = solve { width = 1000.0, height = 2000.0 } (chainC (20480, withTag "t" (counted (1500.0, 10.0))))
      val () = checkString "text under 20480 levels" ("(100.0,100.0,800.0,20.0)", find ("t", r))
      (* once for its natural size, once for the width it gets: every other
         request is answered from the natural size or the one-entry memo *)
      val () = checkInt "text under 20480 levels: the measure function ran twice" (2, !calls)
    in
      ()
    end

  fun runAll () =
    (flexing (); placing (); wrapping (); content (); browser (); properties ();
     big ())
end

(* More tests for structure Layout: the paths the original vectors in
   test.sml never reach, the builders, measure/fit, the result tree, and
   properties over pseudo-random trees. All test data is written for this
   file. *)

structure LayoutMoreTests =
struct
  open Harness
  open Layout

  (* ---- deterministic pseudo-random numbers (a 32-bit LCG; only the high
     bits are used) ---- *)
  val seed = ref (0w12345 : Word32.word)
  fun reseed (n : int) = seed := Word32.fromInt n
  fun rnd (k : int) : int =
    ( seed := Word32.+ (Word32.* (!seed, 0w1103515245), 0w12345)
    ; Word32.toInt (Word32.>> (!seed, 0w17)) mod k )
  fun pick (xs : 'a list) : 'a = List.nth (xs, rnd (List.length xs))

  (* ---- helpers ---- *)
  val rs = rectToString
  fun find (tag, results : (string option * rect) list) =
    case List.find (fn (t, _) => t = SOME tag) results of
        SOME (_, r) => rs r
      | NONE => "<missing:" ^ tag ^ ">"
  val vp = { width = 300.0, height = 100.0 }

  (* tagged leaf with a basis *)
  fun lb (tag, basis) = withBasis (SOME basis) (leaf (tag, { w = 0.0, h = 0.0 }))
  fun lg (tag, grow) = withGrow grow (leaf (tag, { w = 0.0, h = 0.0 }))
  fun root kids = withTag "root" (row kids)
  fun rootC kids = withTag "root" (column kids)

  fun dirS Row = "Row" | dirS Column = "Column"
  fun justS JStart = "JStart" | justS JCenter = "JCenter" | justS JEnd = "JEnd"
    | justS SpaceBetween = "SpaceBetween" | justS SpaceAround = "SpaceAround"
  fun alignS Start = "Start" | alignS Center = "Center" | alignS End = "End"
    | alignS Stretch = "Stretch"
  fun edgeS ({ top, right, bottom, left } : edges) =
    fmtReal top ^ "/" ^ fmtReal right ^ "/" ^ fmtReal bottom ^ "/" ^ fmtReal left
  (* every field of a box tree, as text *)
  fun ser (Box b) =
    "{" ^ dirS (#dir b) ^ "," ^ justS (#justify b) ^ "," ^ alignS (#align b)
    ^ ",g=" ^ fmtReal (#grow b)
    ^ ",b=" ^ (case #basis b of SOME v => fmtReal v | NONE => "-")
    ^ ",p=" ^ edgeS (#padding b) ^ ",m=" ^ edgeS (#margin b)
    ^ ",gap=" ^ fmtReal (#gap b)
    ^ ",min=" ^ fmtReal (#w (#min b)) ^ "x" ^ fmtReal (#h (#min b))
    ^ ",tag=" ^ (case #tag b of SOME t => t | NONE => "-")
    ^ ",[" ^ String.concatWith ";" (List.map ser (#children b)) ^ "]}"

  fun rectEq (a : rect, b : rect) =
    Real.== (#x a, #x b) andalso Real.== (#y a, #y b)
    andalso Real.== (#w a, #w b) andalso Real.== (#h a, #h b)
  fun listEq ([], []) = true
    | listEq ((t1 : string option, r1) :: a, (t2, r2) :: b) =
        t1 = t2 andalso rectEq (r1, r2) andalso listEq (a, b)
    | listEq _ = false

  (* ---- random box trees ---- *)
  val counter = ref 0
  fun genEdges () : edges =
    if rnd 3 = 0 then noEdges
    else { top = real (rnd 9) / 4.0, right = real (rnd 9) / 3.0
         , bottom = real (rnd 9) / 7.0, left = real (rnd 9) / 2.0 }
  fun genBox depth : string box =
    let
      val n = if depth = 0 then 0 else rnd 5
      val kids = List.tabulate (n, fn _ => genBox (depth - 1))
      val () = counter := !counter + 1
      val tag = if rnd 5 = 0 then NONE else SOME ("n" ^ Int.toString (!counter))
    in
      Box { dir = pick [Row, Column]
          , justify = pick [JStart, JCenter, JEnd, SpaceBetween, SpaceAround]
          , align = pick [Start, Center, End, Stretch]
          , grow = pick [0.0, 0.0, 1.0, 2.0, 0.5]
          , basis = if rnd 2 = 0 then NONE else SOME (real (rnd 40) * 3.5)
          , padding = genEdges (), margin = genEdges ()
          , gap = real (rnd 4) * 1.7
          , min = { w = real (rnd 3) * real (rnd 30) / 3.0
                  , h = real (rnd 3) * real (rnd 20) / 7.0 }
          , tag = tag, children = kids }
    end
  fun nodes (Box b) = List.foldl (fn (c, n) => n + nodes c) 1 (#children b)

  fun transpose (Box b) =
    let
      fun te ({ top, right, bottom, left } : edges) : edges =
        { top = left, right = bottom, bottom = right, left = top }
    in
      Box { dir = (case #dir b of Row => Column | Column => Row)
          , justify = #justify b, align = #align b, grow = #grow b
          , basis = #basis b, padding = te (#padding b), margin = te (#margin b)
          , gap = #gap b, min = { w = #h (#min b), h = #w (#min b) }
          , tag = #tag b, children = List.map transpose (#children b) }
    end
  fun scale k (Box b) =
    let
      fun se ({ top, right, bottom, left } : edges) : edges =
        { top = k * top, right = k * right, bottom = k * bottom, left = k * left }
    in
      Box { dir = #dir b, justify = #justify b, align = #align b
          , grow = #grow b, basis = Option.map (fn v => k * v) (#basis b)
          , padding = se (#padding b), margin = se (#margin b)
          , gap = k * #gap b, min = { w = k * #w (#min b), h = k * #h (#min b) }
          , tag = #tag b, children = List.map (scale k) (#children b) }
    end

  (* The exact binary expansion of a real, using only exact operations, so
     that two compilers print the same text exactly when they hold the same
     bits. *)
  fun bits (r : real) : string =
    if Real.isNan r then "nan"
    else if not (Real.isFinite r) then (if r > 0.0 then "+inf" else "-inf")
    else if Real.== (r, 0.0) then (if Real.signBit r then "-0" else "+0")
    else
      let
        fun up (x, e) = if x < 1.0 then up (x * 2.0, e - 1) else (x, e)
        fun down (x, e) = if x >= 2.0 then down (x / 2.0, e + 1) else (x, e)
        val (x, e) = down (up (Real.abs r, 0))
        fun digs (_, 0, acc) = String.implode (List.rev acc)
          | digs (x, k, acc) =
              let val y = (x - Real.realFloor x) * 16.0
              in digs (y, k - 1, String.sub ("0123456789abcdef", Real.floor y) :: acc) end
      in
        (if r < 0.0 then "-" else "+") ^ "1." ^ digs (x, 13, []) ^ "p" ^ Int.toString e
      end

  (* FNV-1a over the exact bits of every rect: printed in a check name so
     that `make verify-identical` compares the numbers across compilers to
     the last bit, not just to the six decimals of fmtReal *)
  fun digestStr (s, h) =
    CharVector.foldl
      (fn (c, h) => Word32.* (Word32.xorb (h, Word32.fromInt (Char.ord c)), 0w16777619))
      h s
  fun digest (results : (string option * rect) list) =
    List.foldl
      (fn ((t, { x, y, w, h }), acc) =>
         digestStr (getOpt (t, "?") ^ bits x ^ bits y ^ bits w ^ bits h, acc))
      (0wx811C9DC5 : Word32.word) results

  fun all n f =
    let fun go i = i >= n orelse (f i andalso go (i + 1)) in go 0 end

  fun vectors () =
    let
      (* ---- Column with each justify: heights 20 and 30 in 100 ---- *)
      val () = section "column justify"
      fun colJ j = solve vp (withJustify j (rootC [lb ("a", 20.0), lb ("b", 30.0)]))
      val r = colJ JStart
      val () = checkString "start a" ("(0.0,0.0,300.0,20.0)", find ("a", r))
      val () = checkString "start b" ("(0.0,20.0,300.0,30.0)", find ("b", r))
      val r = colJ JCenter
      val () = checkString "center a" ("(0.0,25.0,300.0,20.0)", find ("a", r))
      val () = checkString "center b" ("(0.0,45.0,300.0,30.0)", find ("b", r))
      val r = colJ JEnd
      val () = checkString "end a" ("(0.0,50.0,300.0,20.0)", find ("a", r))
      val () = checkString "end b" ("(0.0,70.0,300.0,30.0)", find ("b", r))
      val r = colJ SpaceBetween
      val () = checkString "between a" ("(0.0,0.0,300.0,20.0)", find ("a", r))
      val () = checkString "between b" ("(0.0,70.0,300.0,30.0)", find ("b", r))
      val r = colJ SpaceAround
      val () = checkString "around a" ("(0.0,12.5,300.0,20.0)", find ("a", r))
      val () = checkString "around b" ("(0.0,57.5,300.0,30.0)", find ("b", r))

      (* ---- Column with each align: the cross axis is the width ---- *)
      val () = section "column align"
      fun colA a =
        solve vp (withAlign a (rootC
          [withBasis (SOME 20.0) (leaf ("k", { w = 40.0, h = 0.0 }))]))
      val () = checkString "start" ("(0.0,0.0,40.0,20.0)", find ("k", colA Start))
      val () = checkString "center" ("(130.0,0.0,40.0,20.0)", find ("k", colA Center))
      val () = checkString "end" ("(260.0,0.0,40.0,20.0)", find ("k", colA End))
      val () = checkString "stretch" ("(0.0,0.0,300.0,20.0)", find ("k", colA Stretch))

      (* ---- result order and untagged boxes ---- *)
      val () = section "pre-order"
      val tree =
        rootC [ withTag "top" (row [lg ("t1", 1.0), lg ("t2", 1.0)])
              , withGrow 1.0 (row [lg ("m1", 1.0)])           (* no tag *)
              , withTag "bot" (withGrow 1.0
                  (row [ withTag "deep" (withGrow 1.0 (column [lg ("d1", 1.0)]))
                       , lg ("b2", 1.0) ])) ]
      val r = solve vp tree
      val () = checkStringList "tags in pre-order"
                 (["root", "top", "t1", "t2", "?", "m1", "bot", "deep", "d1", "b2"],
                  List.map (fn (t, _) => getOpt (t, "?")) r)
      val () = checkInt "one entry per box" (10, List.length r)
      val () = checkString "untagged box still has a rect"
                 ("(0.0,0.0,300.0,50.0)", rs (#2 (List.nth (r, 4))))
      val () = checkString "child of untagged box" ("(0.0,0.0,300.0,50.0)", find ("m1", r))
      val () = checkString "deep child" ("(0.0,50.0,150.0,50.0)", find ("d1", r))

      (* ---- asymmetric padding and margin ---- *)
      val () = section "asymmetric edges"
      val r = solve vp (withPadding { top = 1.0, right = 2.0, bottom = 3.0, left = 4.0 }
                          (root [lg ("c", 1.0)]))
      val () = checkString "padding 1/2/3/4" ("(4.0,1.0,294.0,96.0)", find ("c", r))
      val r = solve vp (root [withMargin { top = 5.0, right = 6.0, bottom = 7.0, left = 8.0 }
                                (lg ("c", 1.0))])
      val () = checkString "margin 5/6/7/8" ("(8.0,5.0,286.0,88.0)", find ("c", r))
      val r = solve vp (withMargin { top = 5.0, right = 6.0, bottom = 7.0, left = 8.0 }
                          (root []))
      val () = checkString "root margin" ("(8.0,5.0,286.0,88.0)", find ("root", r))

      (* ---- margins on several siblings ---- *)
      val () = section "sibling margins"
      val r = solve vp (root
        [ withMargin (uniform 5.0) (lb ("a", 50.0))
        , withMargin { top = 0.0, right = 0.0, bottom = 0.0, left = 10.0 } (lb ("b", 50.0))
        , withMargin (uniform 2.0) (lg ("c", 1.0)) ])
      val () = checkString "a" ("(5.0,5.0,50.0,90.0)", find ("a", r))
      val () = checkString "b" ("(70.0,0.0,50.0,100.0)", find ("b", r))
      val () = checkString "c takes the rest" ("(122.0,2.0,176.0,96.0)", find ("c", r))

      (* ---- justify together with a gap ---- *)
      val () = section "justify + gap"
      fun jg j = solve vp (withGap 10.0 (withJustify j
                   (root [lb ("a", 50.0), lb ("b", 50.0), lb ("c", 50.0)])))
      val r = jg JCenter
      val () = checkString "center a" ("(65.0,0.0,50.0,100.0)", find ("a", r))
      val () = checkString "center c" ("(185.0,0.0,50.0,100.0)", find ("c", r))
      val r = jg JEnd
      val () = checkString "end a" ("(130.0,0.0,50.0,100.0)", find ("a", r))
      val r = jg SpaceBetween
      val () = checkString "between b" ("(125.0,0.0,50.0,100.0)", find ("b", r))
      val () = checkString "between c" ("(250.0,0.0,50.0,100.0)", find ("c", r))
      val r = jg SpaceAround
      val () = checkString "around a" ("(21.666667,0.0,50.0,100.0)", find ("a", r))
      val () = checkString "around b" ("(125.0,0.0,50.0,100.0)", find ("b", r))
      val () = checkString "around c" ("(228.333333,0.0,50.0,100.0)", find ("c", r))

      (* ---- a single child ---- *)
      val () = section "single child"
      fun one j = find ("a", solve vp (withJustify j (root [lb ("a", 50.0)])))
      val () = checkString "space-between" ("(0.0,0.0,50.0,100.0)", one SpaceBetween)
      val () = checkString "space-around" ("(125.0,0.0,50.0,100.0)", one SpaceAround)

      (* ---- overflow: three 150-wide children in 300; nothing is shrunk and
         every justify mode starts at 0 ---- *)
      val () = section "overflow"
      val () =
        List.app
          (fn j =>
             let val r = solve vp (withJustify j
                           (root [lb ("a", 150.0), lb ("b", 150.0), lb ("c", 150.0)]))
             in
               checkString (justS j ^ ": a") ("(0.0,0.0,150.0,100.0)", find ("a", r));
               checkString (justS j ^ ": c runs past the end")
                 ("(300.0,0.0,150.0,100.0)", find ("c", r))
             end)
          [JStart, JCenter, JEnd, SpaceBetween, SpaceAround]

      (* ---- mixed basis and unequal grow: free = 300 - 100 = 200 ---- *)
      val () = section "basis + unequal grow"
      val r = solve vp (root [ withGrow 1.0 (lb ("a", 60.0))
                             , withGrow 3.0 (lb ("b", 30.0)), lb ("c", 10.0) ])
      val () = checkString "a" ("(0.0,0.0,110.0,100.0)", find ("a", r))
      val () = checkString "b" ("(110.0,0.0,180.0,100.0)", find ("b", r))
      val () = checkString "c" ("(290.0,0.0,10.0,100.0)", find ("c", r))

      (* ---- Center / End with margins on the cross axis ---- *)
      val () = section "cross-axis margins"
      fun cm a =
        find ("k", solve vp (withAlign a (root
          [ withMargin { top = 10.0, right = 0.0, bottom = 20.0, left = 0.0 }
              (withBasis (SOME 50.0) (leaf ("k", { w = 0.0, h = 40.0 }))) ])))
      val () = checkString "start" ("(0.0,10.0,50.0,40.0)", cm Start)
      val () = checkString "center" ("(0.0,25.0,50.0,40.0)", cm Center)
      val () = checkString "end" ("(0.0,40.0,50.0,40.0)", cm End)
      val () = checkString "stretch" ("(0.0,10.0,50.0,70.0)", cm Stretch)

      (* ---- an empty container ---- *)
      val () = section "empty container"
      val r = solve vp (withPadding (uniform 10.0) (root []))
      val () = checkInt "only itself" (1, List.length r)
      val () = checkString "fills the viewport" ("(0.0,0.0,300.0,100.0)", find ("root", r))

      (* ---- fmtReal ---- *)
      val () = section "fmtReal more"
      val () = checkString "tiny positive" ("0.0", fmtReal 0.0000004)
      val () = checkString "tiny negative has no sign" ("0.0", fmtReal (~0.0000004))
      val () = checkString "negative zero" ("0.0", fmtReal (~0.0))
      val () = checkString "one third" ("0.333333", fmtReal (1.0 / 3.0))
      val () = checkString "minus two thirds" ("-0.666667", fmtReal (~2.0 / 3.0))
      val () = checkString "large with fraction" ("1234567.125", fmtReal 1234567.125)
      val () = checkString "1e15" ("1000000000000000.0", fmtReal 1.0E15)
      (* 0.0078125 = 2^-7 is an exact tie at six decimals; both compilers
         round it to even *)
      val () = checkString "exact tie" ("0.007812", fmtReal 0.0078125)
      val () = checkString "trailing zeros trimmed" ("2.5", fmtReal 2.500000)
      val () = checkString "rounds up into the integer part" ("1.0", fmtReal 0.9999996)
    in
      ()
    end

  fun builders () =
    let
      val () = section "builders"
      val d = "{Row,JStart,Stretch,g=0.0,b=-,p=0.0/0.0/0.0/0.0,m=0.0/0.0/0.0/0.0,gap=0.0,min=0.0x0.0,tag=-,[]}"
      fun sub (a, b) =           (* d with the first a replaced by b *)
        let
          val (pre, rest) = Substring.position a (Substring.full d)
        in
          Substring.string pre ^ b
          ^ Substring.string (Substring.triml (String.size a) rest)
        end
      val b0 : string box = box
      val () = checkString "box" (d, ser b0)
      val () = checkString "box at another type" ("1", Int.toString (List.length (solve vp (box : int box))))
      val () = checkString "row" (sub ("[]", "[" ^ d ^ "]"), ser (row [b0]))
      val () = checkString "column"
                 (sub ("Row", "Column") , ser (column ([] : string box list)))
      val () = checkString "leaf"
                 (sub ("min=0.0x0.0,tag=-", "min=3.0x4.0,tag=x"),
                  ser (leaf ("x", { w = 3.0, h = 4.0 })))
      val () = checkString "withTag" (sub ("tag=-", "tag=t"), ser (withTag "t" b0))
      val () = checkString "withoutTag" (d, ser (withoutTag (withTag "t" b0)))
      val () = checkString "withDir" (sub ("Row", "Column"), ser (withDir Column b0))
      val () = checkString "withJustify" (sub ("JStart", "SpaceAround"), ser (withJustify SpaceAround b0))
      val () = checkString "withAlign" (sub ("Stretch", "End"), ser (withAlign End b0))
      val () = checkString "withGrow" (sub ("g=0.0", "g=2.5"), ser (withGrow 2.5 b0))
      val () = checkString "withBasis" (sub ("b=-", "b=7.0"), ser (withBasis (SOME 7.0) b0))
      val () = checkString "withBasis NONE" (d, ser (withBasis NONE (withBasis (SOME 7.0) b0)))
      val () = checkString "withPadding"
                 (sub ("p=0.0/0.0/0.0/0.0", "p=1.0/2.0/3.0/4.0"),
                  ser (withPadding { top = 1.0, right = 2.0, bottom = 3.0, left = 4.0 } b0))
      val () = checkString "withMargin"
                 (sub ("m=0.0/0.0/0.0/0.0", "m=1.0/2.0/3.0/4.0"),
                  ser (withMargin { top = 1.0, right = 2.0, bottom = 3.0, left = 4.0 } b0))
      val () = checkString "withGap" (sub ("gap=0.0", "gap=6.0"), ser (withGap 6.0 b0))
      val () = checkString "withMin" (sub ("min=0.0x0.0", "min=8.0x9.0"),
                                      ser (withMin { w = 8.0, h = 9.0 } b0))
      val () = checkString "withChildren" (sub ("[]", "[" ^ d ^ ";" ^ d ^ "]"),
                                           ser (withChildren [b0, b0] b0))
      val () = checkString "withChildren replaces" (d, ser (withChildren [] (row [b0])))
      val () = checkString "uniform" ("2.0/2.0/2.0/2.0", edgeS (uniform 2.0))
      val () = checkString "symmetric" ("3.0/5.0/3.0/5.0",
                 edgeS (symmetric { horizontal = 5.0, vertical = 3.0 }))
      val () = checkString "noEdges" ("0.0/0.0/0.0/0.0", edgeS noEdges)
      (* builders leave every other field alone *)
      val full =
        Box { dir = Column, justify = JEnd, align = Center, grow = 2.0
            , basis = SOME 3.0, padding = uniform 1.0, margin = uniform 2.0
            , gap = 4.0, min = { w = 5.0, h = 6.0 }, tag = SOME "f"
            , children = [b0] }
      val fs = ser full
      val () = checkBool "each builder changes only its own field" (true,
        List.all (fn b => ser b = fs)
          [ withTag "f" full, withDir Column full, withJustify JEnd full
          , withAlign Center full, withGrow 2.0 full, withBasis (SOME 3.0) full
          , withPadding (uniform 1.0) full, withMargin (uniform 2.0) full
          , withGap 4.0 full, withMin { w = 5.0, h = 6.0 } full
          , withChildren [b0] full ])
      (* the builder form of an original vector gives the original answer *)
      val r = solve vp (root [lg ("a", 1.0), lg ("b", 2.0), lg ("c", 1.0)])
      val () = checkString "1:2:1 via builders" ("(75.0,0.0,150.0,100.0)", find ("b", r))
    in
      ()
    end

  fun measuring () =
    let
      val () = section "measure"
      fun sz ({ w, h } : size) = fmtReal w ^ "x" ^ fmtReal h
      val toolbar =
        withTag "bar" (withPadding (uniform 2.0) (withGap 5.0
          (row [ leaf ("b1", { w = 30.0, h = 20.0 })
               , leaf ("b2", { w = 40.0, h = 16.0 }) ])))
      val page = rootC [toolbar, leaf ("next", { w = 10.0, h = 10.0 })]
      val () = checkString "leaf measures as its min" ("30.0x20.0",
                 sz (measure (leaf ("b", { w = 30.0, h = 20.0 }))))
      val () = checkString "row: sum + gap + padding, tallest + padding"
                 ("79.0x24.0", sz (measure toolbar))
      val () = checkString "column: widest, sum" ("79.0x34.0", sz (measure page))
      val () = checkString "empty box" ("0.0x0.0", sz (measure (box : string box)))
      val () = checkString "padding only" ("6.0x6.0",
                 sz (measure (withPadding (uniform 3.0) (box : string box))))
      val () = checkString "basis larger than content counts" ("100.0x20.0",
                 sz (measure (row [withBasis (SOME 100.0) (leaf ("b", { w = 30.0, h = 20.0 }))])))
      val () = checkString "basis smaller than content does not" ("30.0x20.0",
                 sz (measure (row [withBasis (SOME 5.0) (leaf ("b", { w = 30.0, h = 20.0 }))])))
      val () = checkString "basis is on the parent's main axis" ("30.0x100.0",
                 sz (measure (column [withBasis (SOME 100.0) (leaf ("b", { w = 30.0, h = 20.0 }))])))
      val () = checkString "child margins count" ("36.0x30.0",
                 sz (measure (row [withMargin { top = 4.0, right = 1.0, bottom = 6.0, left = 5.0 }
                                     (leaf ("b", { w = 30.0, h = 20.0 }))])))
      val () = checkString "own margin does not" ("30.0x20.0",
                 sz (measure (withMargin (uniform 9.0) (leaf ("b", { w = 30.0, h = 20.0 })))))
      val () = checkString "never below min" ("200.0x24.0",
                 sz (measure (withMin { w = 200.0, h = 1.0 } toolbar)))
      val () = checkString "grow plays no part" ("79.0x24.0",
                 sz (measure (withChildren
                   [ withGrow 5.0 (leaf ("b1", { w = 30.0, h = 20.0 }))
                   , leaf ("b2", { w = 40.0, h = 16.0 }) ] toolbar)))
      val () = checkString "one gap per pair" ("40.0x0.0",
                 sz (measure (withGap 10.0 (row (List.tabulate (5, fn _ => (box : string box)))))))

      val () = section "fit"
      val r = solve vp page
      val () = checkString "without fit the toolbar has height 0"
                 ("(0.0,0.0,300.0,0.0)", find ("bar", r))
      val () = checkString "without fit the next box starts at the same y"
                 ("(0.0,0.0,300.0,10.0)", find ("next", r))
      val r = solve vp (fit page)
      val () = checkString "fit: toolbar is as tall as its content"
                 ("(0.0,0.0,300.0,24.0)", find ("bar", r))
      val () = checkString "fit: buttons" ("(37.0,2.0,40.0,20.0)", find ("b2", r))
      val () = checkString "fit: next box follows" ("(0.0,24.0,300.0,10.0)", find ("next", r))
      val Box fp = fit page
      val () = checkString "fit sets min to the measured size" ("79.0x34.0", sz (#min fp))
      val () = checkString "fit changes nothing else"
                 (ser (withMin { w = 0.0, h = 0.0 } page),
                  ser (withMin { w = 0.0, h = 0.0 }
                        (withChildren (#children (case page of Box p => p)) (fit page))))
      val r = solve vp (withAlign Start (withTag "root" (row [fit toolbar])))
      val () = checkString "fit + align Start gives the content size"
                 ("(0.0,0.0,79.0,24.0)", find ("bar", r))

      (* properties over random trees *)
      val () = reseed 2024
      val () = checkBool "400 random trees: measure (fit b) = measure b, and fit keeps the shape"
        (true, all 400 (fn _ =>
           let
             val b = genBox 3
             val m = measure b
             val f = fit b
             val m2 = measure f
             val Box fr = f
           in
             Real.== (#w m, #w m2) andalso Real.== (#h m, #h m2)
             andalso Real.== (#w (#min fr), #w m) andalso Real.== (#h (#min fr), #h m)
             andalso nodes f = nodes b
           end))
      (* solved at its measured size with nothing growing and no margins
         going negative, a fitted tree's children stay inside their parent *)
      fun contained (Laid l) =
        let
          val c = #content l
          val eps = 1E~6
          fun inC (Laid k) =
            let val r = #rect k
            in #x r >= #x c - eps andalso #y r >= #y c - eps
               andalso #x r + #w r <= #x c + #w c + eps
               andalso #y r + #h r <= #y c + #h c + eps
            end
        in
          List.all inC (#children l) andalso List.all contained (#children l)
        end
      val () = reseed 77
      val () = checkBool "400 random trees: a fitted tree solved at its measured size holds its children"
        (true, all 400 (fn _ =>
           let
             val b = withMargin noEdges (fit (genBox 3))
             val m = measure b
           in
             contained (solveTree { width = #w m, height = #h m } b)
           end))
    in
      ()
    end

  fun trees () =
    let
      val () = section "solveTree"
      val dash =
        withTag "root" (withPadding (uniform 8.0) (withGap 8.0 (column
          [ lb ("header", 32.0)
          , withTag "body" (withGrow 1.0 (withGap 8.0
              (row [lb ("sidebar", 80.0), lg ("content", 1.0)])))
          , lb ("footer", 24.0) ])))
      val dvp = { width = 320.0, height = 200.0 }
      val t = solveTree dvp dash
      val Laid tr = t
      val () = checkString "root rect" ("(0.0,0.0,320.0,200.0)", rs (#rect tr))
      val () = checkString "root content rect" ("(8.0,8.0,304.0,184.0)", rs (#content tr))
      val () = checkInt "root has three children" (3, List.length (#children tr))
      val () = checkInt "count" (6, count t)
      val () = checkBool "flatten (solveTree) = solve" (true, listEq (flatten t, solve dvp dash))
      val () = checkString "content via flatten" ("(96.0,48.0,216.0,112.0)", find ("content", flatten t))
      val Laid small =
        solveTree { width = 10.0, height = 10.0 } (withPadding (uniform 8.0) (root []))
      val () = checkString "content size is never negative" ("(8.0,8.0,0.0,0.0)", rs (#content small))

      val () = reseed 99
      val () = counter := 0
      val dg = ref (0w0 : Word32.word)
      val () = checkBool "1500 random trees: flatten o solveTree = solve bit for bit, one entry per box"
        (true, all 1500 (fn i =>
           let
             val b = genBox 4
             val v = { width = real (rnd 500), height = real (rnd 400) / 3.0 }
             val a = solve v b
             val t = solveTree v b
             val m = measure b
             val sn = flatten (snap (solveTree v (fit b)))
             val () = dg := Word32.xorb (Word32.* (!dg, 0w31), digest a)
             val () = dg := digestStr (bits (#w m) ^ bits (#h m), !dg)
             val () = dg := Word32.xorb (Word32.* (!dg, 0w31), digest sn)
           in
             listEq (a, flatten t) andalso List.length a = nodes b
             andalso count t = nodes b
           end))
      val () = checkString "exact-bit digest of those layouts, their measures and their snapped fits" ("816391CF", Word32.toString (!dg))

      val () = reseed 4242
      val () = checkBool "800 random trees: transposing the tree transposes every rect exactly"
        (true, all 800 (fn _ =>
           let
             val b = genBox 3
             val w = real (rnd 500) and h = real (rnd 300)
             val a = solve { width = w, height = h } b
             val tt = solve { width = h, height = w } (transpose b)
           in
             listEq (List.map (fn (t, { x, y, w, h }) => (t, { x = y, y = x, w = h, h = w })) a, tt)
           end))
      val () = checkBool "800 random trees: doubling every length doubles every rect exactly"
        (true, all 800 (fn _ =>
           let
             val b = genBox 3
             val w = real (rnd 500) and h = real (rnd 300)
             val a = solve { width = w, height = h } b
             val s = solve { width = 2.0 * w, height = 2.0 * h } (scale 2.0 b)
           in
             listEq (List.map (fn (t, { x, y, w, h }) =>
                       (t, { x = 2.0 * x, y = 2.0 * y, w = 2.0 * w, h = 2.0 * h })) a, s)
           end))
      (* a growing child and room to grow: the children fill the main axis *)
      val () = checkBool "500 random rows: with a growing child the outer sizes and gaps fill the content box"
        (true, all 500 (fn _ =>
           let
             val n = 1 + rnd 6
             val gap = real (rnd 5)
             val ms = List.tabulate (n, fn _ => real (rnd 4))
             val kids =
               List.tabulate (n, fn i =>
                 withMargin (symmetric { horizontal = List.nth (ms, i), vertical = 0.0 })
                   (withGrow (if i = 0 then 1.0 else pick [0.0, 1.0, 3.0])
                      (lb ("k", real (rnd 30)))))
             val Laid t = solveTree { width = 1000.0, height = 50.0 }
                            (withPadding (uniform 3.0) (withGap gap (root kids)))
             val used =
               ListPair.foldl (fn (Laid k, m, acc) => acc + #w (#rect k) + 2.0 * m)
                              0.0 (#children t, ms)
               + gap * real (n - 1)
           in
             Real.abs (used - 994.0) < 1E~9
           end))

      (* the example in the README *)
      val readme = solveTree vp (root [lg ("a", 1.0), lg ("b", 2.0), lg ("c", 1.0)])
      val () = checkStringList "README example: hitTest" (["b", "root"], hitTest readme (100.0, 50.0))

      val () = section "hitTest"
      fun hit p = hitTest t p
      val () = checkStringList "inside content" (["content", "body", "root"], hit (100.0, 100.0))
      val () = checkStringList "inside sidebar" (["sidebar", "body", "root"], hit (50.0, 100.0))
      val () = checkStringList "padding belongs to the root" (["root"], hit (5.0, 5.0))
      val () = checkStringList "gap inside body" (["body", "root"], hit (90.0, 100.0))
      val () = checkStringList "outside" ([], hit (500.0, 5.0))
      val () = checkStringList "negative" ([], hit (~1.0, 5.0))
      val () = checkStringList "left and top edges are inside" (["header", "root"], hit (8.0, 8.0))
      val () = checkStringList "right edge is outside" (["root"], hit (312.0, 20.0))
      val () = checkStringList "bottom edge is outside" (["root"], hit (20.0, 40.0))
      val () = checkStringList "far corner of the root is outside" ([], hit (320.0, 200.0))
      val () = checkStringList "NaN hits nothing" ([], hit (0.0 / 0.0, 5.0))
      (* overlapping siblings: b is pulled 30 to the left over a *)
      val over = solveTree vp (root
        [ lb ("a", 100.0)
        , withMargin { top = 0.0, right = 0.0, bottom = 0.0, left = ~30.0 } (lb ("b", 100.0)) ])
      val () = checkStringList "later sibling wins where they overlap" (["b", "root"], hitTest over (80.0, 5.0))
      val () = checkStringList "earlier sibling elsewhere" (["a", "root"], hitTest over (60.0, 5.0))
      (* untagged boxes are passed through *)
      val un = solveTree vp (row [withGrow 1.0 (row [lg ("inner", 1.0)])])
      val () = checkStringList "untagged ancestors add nothing" (["inner"], hitTest un (5.0, 5.0))
      val un2 = solveTree vp (root [withGrow 1.0 (row [lg ("inner", 1.0)])])
      val () = checkStringList "an untagged box between two tagged ones" (["inner", "root"], hitTest un2 (5.0, 5.0))

      val () = section "findTag / overflow / snap"
      val () = checkString "findTag" ("(8.0,168.0,304.0,24.0)",
                 case findTag (fn s => s = "footer") t of SOME r => rs r | NONE => "none")
      val () = checkBool "findTag: first in pre-order" (true,
                 case findTag (fn s => String.size s = 4) t of
                     SOME r => rs r = "(0.0,0.0,320.0,200.0)" | NONE => false)
      val () = checkBool "findTag: absent" (true, not (Option.isSome (findTag (fn s => s = "zz") t)))
      val () = checkString "overflow of a tree that fits is the root rect"
                 ("(0.0,0.0,320.0,200.0)", rs (overflow t))
      val wide = solveTree vp (root [lb ("a", 150.0), lb ("b", 150.0), lb ("c", 150.0)])
      val () = checkString "overflow covers children past the end"
                 ("(0.0,0.0,450.0,100.0)", rs (overflow wide))
      val () = checkString "overflow covers children before the start"
                 ("(-30.0,0.0,330.0,100.0)",
                  rs (overflow (solveTree vp (root
                    [withMargin { top = 0.0, right = 0.0, bottom = 0.0, left = ~30.0 } (lb ("a", 10.0))]))))
      val () = checkString "overflow of a subtree"
                 ("(0.0,0.0,150.0,100.0)",
                  rs (overflow (case wide of Laid w => List.hd (#children w))))

      val thirds = solveTree { width = 100.0, height = 10.0 }
                     (root [lg ("a", 1.0), lg ("b", 1.0), lg ("c", 1.0)])
      val () = checkString "unsnapped thirds" ("(33.333333,0.0,33.333333,10.0)", find ("b", flatten thirds))
      val sn = flatten (snap thirds)
      val () = checkString "snap a" ("(0.0,0.0,33.0,10.0)", find ("a", sn))
      val () = checkString "snap b" ("(33.0,0.0,34.0,10.0)", find ("b", sn))
      val () = checkString "snap c" ("(67.0,0.0,33.0,10.0)", find ("c", sn))
      val () = checkString "snap rounds halves up" ("(3.0,-2.0,1.0,1.0)",
                 rs (#2 (List.hd (flatten (snap (Laid
                   { tag = SOME "h", rect = { x = 2.5, y = ~2.5, w = 1.0, h = 1.0 }
                   , content = { x = 2.5, y = ~2.5, w = 1.0, h = 1.0 }, children = [] }))))))
      val Laid sroot = snap (solveTree { width = 100.5, height = 10.0 }
                               (withPadding (uniform 0.75) (root [lg ("a", 1.0)])))
      val () = checkString "snap also snaps the content rect" ("(1.0,1.0,99.0,8.0)", rs (#content sroot))
      (* shared edges stay shared: each child starts where the previous ends *)
      val () = reseed 5
      val () = checkBool "300 random rows: after snap the children tile with whole-number edges"
        (true, all 300 (fn _ =>
           let
             val n = 1 + rnd 9
             val Laid s =
               snap (solveTree { width = real (50 + rnd 500) + 0.37, height = 20.0 }
                       (root (List.tabulate (n, fn _ => lg ("k", real (1 + rnd 5))))))
             fun whole v = Real.== (v, Real.realFloor v)
             fun go (_, []) = true
               | go (edge, Laid k :: rest) =
                   let val r = #rect k
                   in Real.== (#x r, edge) andalso whole (#x r) andalso whole (#w r)
                      andalso go (#x r + #w r, rest)
                   end
           in
             go (0.0, #children s)
           end))
      val () = checkStringList "the bit printer used for the digests"
                 (["+1.0000000000000p0", "-1.8000000000000p1", "+1.999999999999ap~4", "+0", "-0"],
                  List.map bits [1.0, ~3.0, 0.1, 0.0, ~0.0])
      val () = checkString "rectToString" ("(1.5,-2.0,0.333333,4.0)",
                 rectToString { x = 1.5, y = ~2.0, w = 1.0 / 3.0, h = 4.0 })
    in
      ()
    end

  fun big () =
    let
      val () = section "large inputs"
      val n = 100000
      val wideRow = root (List.tabulate (n, fn i =>
                      withBasis (SOME 1.0) (leaf ("k", { w = 0.0, h = 0.0 }))))
      val t = solveTree { width = 10.0, height = 10.0 } wideRow
      val () = checkInt "100000 children: count" (n + 1, count t)
      val fl = flatten t
      val () = checkInt "100000 children: flatten length" (n + 1, List.length fl)
      val () = checkString "100000 children: last child"
                 ("(99999.0,0.0,1.0,10.0)", rs (#2 (List.last fl)))
      val () = checkString "100000 children: overflow" ("(0.0,0.0,100000.0,10.0)", rs (overflow t))
      val () = checkStringList "100000 children: hitTest" (["k", "root"], hitTest t (9.5, 5.0))
      val () = checkString "100000 children: measure" ("100000.0",
                 fmtReal (#w (measure wideRow)))
      val () = checkInt "100000 children: snap" (n + 1, count (snap t))
      val () = checkInt "100000 children: fit" (n + 1, nodes (fit wideRow))
      (* a chain 100000 deep, each box padded by 1/8 *)
      val depth = 100000
      fun chain (0, acc) = acc
        | chain (k, acc) =
            chain (k - 1, withPadding (uniform 0.125) (withGrow 1.0 (row [acc])))
      val deep = chain (depth, lg ("leaf", 1.0))
      val t = solveTree { width = 30000.0, height = 30000.0 } deep
      val () = checkInt "chain of 100000: count" (depth + 1, count t)
      val () = checkString "chain of 100000: innermost rect"
                 ("(12500.0,12500.0,5000.0,5000.0)", rs (#2 (List.last (flatten t))))
      val () = checkStringList "chain of 100000: hitTest" (["leaf"], hitTest t (15000.0, 15000.0))
      val () = checkString "chain of 100000: measure" ("25000.0",
                 fmtReal (#w (measure deep)))
      val () = checkString "chain of 100000: fit then measure" ("25000.0",
                 fmtReal (#h (measure (fit deep))))
      val () = checkString "chain of 100000: overflow" ("(0.0,0.0,30000.0,30000.0)", rs (overflow (snap t)))
    in
      ()
    end

  fun runAll () = (vectors (); builders (); measuring (); trees (); big ())
end

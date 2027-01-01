(* Tests for sml-layout: exact resolved rectangles asserted via fmtReal, so the
   geometry is checked byte-for-byte and identically on both compilers. *)

structure Tests =
struct
  open Harness
  open Layout

  (* ---- builders ---- *)
  val z : edges = { top = 0.0, right = 0.0, bottom = 0.0, left = 0.0 }
  fun edges t : edges = { top = t, right = t, bottom = t, left = t }

  (* leaf: grow, optional basis, min size *)
  fun leaf (tag, grow, basis, mw, mh) =
    Box { dir = Row, justify = JStart, align = Stretch
        , grow = grow, basis = basis, padding = z, margin = z, gap = 0.0
        , min = { w = mw, h = mh }, tag = SOME tag, children = [] }

  (* leaf with a margin *)
  fun leafM (tag, grow, basis, mw, mh, margin) =
    Box { dir = Row, justify = JStart, align = Stretch
        , grow = grow, basis = basis, padding = z, margin = margin, gap = 0.0
        , min = { w = mw, h = mh }, tag = SOME tag, children = [] }

  (* container *)
  fun cont (tag, dir, justify, align, gap, kids) =
    Box { dir = dir, justify = justify, align = align
        , grow = 1.0, basis = NONE, padding = z, margin = z, gap = gap
        , min = { w = 0.0, h = 0.0 }, tag = SOME tag, children = kids }

  (* container with padding *)
  fun contP (tag, dir, padding, kids) =
    Box { dir = dir, justify = JStart, align = Stretch
        , grow = 1.0, basis = NONE, padding = padding, margin = z, gap = 0.0
        , min = { w = 0.0, h = 0.0 }, tag = SOME tag, children = kids }

  (* ---- rect formatting + lookup ---- *)
  fun rs ({ x, y, w, h } : rect) =
    "(" ^ fmtReal x ^ "," ^ fmtReal y ^ "," ^ fmtReal w ^ "," ^ fmtReal h ^ ")"

  fun find (tag, results : (string option * rect) list) =
    case List.find (fn (t, _) => t = SOME tag) results of
        SOME (_, r) => rs r
      | NONE => "<missing:" ^ tag ^ ">"

  val vp = { width = 300.0, height = 100.0 }

  fun runAll () =
    let
      (* ---- single full-bleed box fills the viewport ---- *)
      val () = section "full-bleed"
      val one = leaf ("root", 1.0, NONE, 0.0, 0.0)
      val r1 = solve vp one
      val () = checkInt "single box: one result" (1, List.length r1)
      val () = checkString "single box fills viewport"
                 ("(0.0,0.0,300.0,100.0)", find ("root", r1))

      (* ---- Row of three equal grow=1.0 children ---- *)
      val () = section "equal flex row"
      val row3 = cont ("root", Row, JStart, Stretch, 0.0,
                       [ leaf ("a", 1.0, NONE, 0.0, 0.0)
                       , leaf ("b", 1.0, NONE, 0.0, 0.0)
                       , leaf ("c", 1.0, NONE, 0.0, 0.0) ])
      val r = solve vp row3
      val () = checkString "a" ("(0.0,0.0,100.0,100.0)",   find ("a", r))
      val () = checkString "b" ("(100.0,0.0,100.0,100.0)", find ("b", r))
      val () = checkString "c" ("(200.0,0.0,100.0,100.0)", find ("c", r))

      (* ---- grow weights 1:2:1 ---- *)
      val () = section "weighted flex"
      val rowW = cont ("root", Row, JStart, Stretch, 0.0,
                       [ leaf ("a", 1.0, NONE, 0.0, 0.0)
                       , leaf ("b", 2.0, NONE, 0.0, 0.0)
                       , leaf ("c", 1.0, NONE, 0.0, 0.0) ])
      val r = solve vp rowW
      val () = checkString "1:2:1 a" ("(0.0,0.0,75.0,100.0)",    find ("a", r))
      val () = checkString "1:2:1 b" ("(75.0,0.0,150.0,100.0)",  find ("b", r))
      val () = checkString "1:2:1 c" ("(225.0,0.0,75.0,100.0)",  find ("c", r))

      (* ---- fixed basis subtracts before distributing remaining ---- *)
      val () = section "basis + grow"
      val rowB = cont ("root", Row, JStart, Stretch, 0.0,
                       [ leaf ("fixed", 0.0, SOME 100.0, 0.0, 0.0)
                       , leaf ("g1", 1.0, NONE, 0.0, 0.0)
                       , leaf ("g2", 1.0, NONE, 0.0, 0.0) ])
      val r = solve vp rowB
      val () = checkString "fixed basis" ("(0.0,0.0,100.0,100.0)",   find ("fixed", r))
      val () = checkString "grow g1"     ("(100.0,0.0,100.0,100.0)", find ("g1", r))
      val () = checkString "grow g2"     ("(200.0,0.0,100.0,100.0)", find ("g2", r))

      (* ---- padding insets children ---- *)
      val () = section "padding"
      val pad = contP ("root", Row, edges 10.0,
                       [ leaf ("child", 1.0, NONE, 0.0, 0.0) ])
      val r = solve vp pad
      val () = checkString "padding 10 -> {10,10,280,80}"
                 ("(10.0,10.0,280.0,80.0)", find ("child", r))

      (* ---- margin reserves outer space ---- *)
      val () = section "margin"
      val mar = cont ("root", Row, JStart, Stretch, 0.0,
                      [ leafM ("child", 1.0, NONE, 0.0, 0.0, edges 5.0) ])
      val r = solve vp mar
      val () = checkString "margin 5 -> {5,5,290,90}"
                 ("(5.0,5.0,290.0,90.0)", find ("child", r))

      (* ---- gap between children ---- *)
      val () = section "gap"
      val gp = cont ("root", Row, JStart, Stretch, 20.0,
                     [ leaf ("a", 1.0, NONE, 0.0, 0.0)
                     , leaf ("b", 1.0, NONE, 0.0, 0.0) ])
      val r = solve vp gp
      (* 300 - 20 gap = 280, split 140/140 *)
      val () = checkString "gap a" ("(0.0,0.0,140.0,100.0)",   find ("a", r))
      val () = checkString "gap b" ("(160.0,0.0,140.0,100.0)", find ("b", r))

      (* ---- nested Row inside Column composes absolute coords ---- *)
      val () = section "nested"
      val nested =
        cont ("root", Column, JStart, Stretch, 0.0,
              [ leaf ("top", 1.0, NONE, 0.0, 0.0)
              , cont ("bottomRow", Row, JStart, Stretch, 0.0,
                      [ leaf ("bl", 1.0, NONE, 0.0, 0.0)
                      , leaf ("br", 1.0, NONE, 0.0, 0.0) ]) ])
      val r = solve vp nested
      val () = checkString "top half"   ("(0.0,0.0,300.0,50.0)",    find ("top", r))
      val () = checkString "bottom row" ("(0.0,50.0,300.0,50.0)",   find ("bottomRow", r))
      val () = checkString "bottom-left"  ("(0.0,50.0,150.0,50.0)",   find ("bl", r))
      val () = checkString "bottom-right" ("(150.0,50.0,150.0,50.0)", find ("br", r))

      (* ---- justify (no grow): Center / End / SpaceBetween / SpaceAround ---- *)
      val () = section "justify"
      fun threeFixed (j) =
        cont ("root", Row, j, Stretch, 0.0,
              [ leaf ("a", 0.0, SOME 50.0, 50.0, 0.0)
              , leaf ("b", 0.0, SOME 50.0, 50.0, 0.0)
              , leaf ("c", 0.0, SOME 50.0, 50.0, 0.0) ])
      (* leftover = 300 - 150 = 150 *)
      val rJC = solve vp (threeFixed JCenter)
      val () = checkString "center a" ("(75.0,0.0,50.0,100.0)",  find ("a", rJC))
      val () = checkString "center c" ("(175.0,0.0,50.0,100.0)", find ("c", rJC))
      val rJE = solve vp (threeFixed JEnd)
      val () = checkString "end a" ("(150.0,0.0,50.0,100.0)", find ("a", rJE))
      val () = checkString "end c" ("(250.0,0.0,50.0,100.0)", find ("c", rJE))
      val rSB = solve vp (threeFixed SpaceBetween)
      val () = checkString "between a" ("(0.0,0.0,50.0,100.0)",   find ("a", rSB))
      val () = checkString "between b" ("(125.0,0.0,50.0,100.0)", find ("b", rSB))
      val () = checkString "between c" ("(250.0,0.0,50.0,100.0)", find ("c", rSB))
      val rSA = solve vp (threeFixed SpaceAround)
      (* unit = 150/3 = 50; lead 25; gap +50 *)
      val () = checkString "around a" ("(25.0,0.0,50.0,100.0)",  find ("a", rSA))
      val () = checkString "around b" ("(125.0,0.0,50.0,100.0)", find ("b", rSA))
      val () = checkString "around c" ("(225.0,0.0,50.0,100.0)", find ("c", rSA))

      (* ---- align (cross axis) with a natural-height child ---- *)
      val () = section "align"
      fun oneTall (al) =
        cont ("root", Row, JStart, al, 0.0,
              [ leaf ("k", 0.0, SOME 100.0, 100.0, 40.0) ])
      val rAS = solve vp (oneTall Start)
      val () = checkString "align start"  ("(0.0,0.0,100.0,40.0)",  find ("k", rAS))
      val rAC = solve vp (oneTall Center)
      val () = checkString "align center" ("(0.0,30.0,100.0,40.0)", find ("k", rAC))
      val rAE = solve vp (oneTall End)
      val () = checkString "align end"    ("(0.0,60.0,100.0,40.0)", find ("k", rAE))

      (* ---- min-size clamping prevents over-shrink ---- *)
      val () = section "min clamp"
      (* basis 10 but min 80: resolved width clamps up to 80 *)
      val clamp =
        cont ("root", Row, JStart, Stretch, 0.0,
              [ leaf ("small", 0.0, SOME 10.0, 80.0, 0.0) ])
      val r = solve vp clamp
      val () = checkString "min clamps width up"
                 ("(0.0,0.0,80.0,100.0)", find ("small", r))

      (* a clamped child pushes its siblings along instead of overlapping them *)
      fun kids2 (dir, justify, kids) =
        solve vp (cont ("root", dir, justify, Stretch, 0.0, kids))
      val r = kids2 (Row, JStart,
                     [ leaf ("a", 0.0, SOME 10.0, 50.0, 0.0)
                     , leaf ("b", 0.0, SOME 20.0, 0.0, 0.0) ])
      val () = checkString "min > basis: a" ("(0.0,0.0,50.0,100.0)",  find ("a", r))
      val () = checkString "min > basis: b follows a" ("(50.0,0.0,20.0,100.0)", find ("b", r))
      val r = kids2 (Column, JStart,
                     [ leaf ("a", 0.0, SOME 10.0, 0.0, 50.0)
                     , leaf ("b", 0.0, SOME 20.0, 0.0, 0.0) ])
      val () = checkString "column: b follows a" ("(0.0,50.0,300.0,20.0)", find ("b", r))
      val r = kids2 (Row, JEnd,
                     [ leaf ("a", 0.0, SOME 10.0, 50.0, 0.0)
                     , leaf ("b", 0.0, SOME 20.0, 0.0, 0.0) ])
      val () = checkString "justify end uses clamped size: a"
                 ("(230.0,0.0,50.0,100.0)", find ("a", r))
      val () = checkString "justify end uses clamped size: b"
                 ("(280.0,0.0,20.0,100.0)", find ("b", r))
      (* growing children: free space left by the clamped one is re-shared *)
      val r = kids2 (Row, JStart,
                     [ leaf ("a", 1.0, SOME 0.0, 200.0, 0.0)
                     , leaf ("b", 1.0, SOME 0.0, 0.0, 0.0) ])
      val () = checkString "grow below min: a" ("(0.0,0.0,200.0,100.0)", find ("a", r))
      val () = checkString "grow below min: b gets the rest"
                 ("(200.0,0.0,100.0,100.0)", find ("b", r))
      (* re-sharing 160 between b and c takes b below its own min: two rounds *)
      val r = kids2 (Row, JStart,
                     [ leaf ("a", 1.0, SOME 0.0, 140.0, 0.0)
                     , leaf ("b", 1.0, SOME 0.0, 90.0, 0.0)
                     , leaf ("c", 1.0, SOME 0.0, 0.0, 0.0) ])
      val () = checkString "cascade: b" ("(140.0,0.0,90.0,100.0)", find ("b", r))
      val () = checkString "cascade: c" ("(230.0,0.0,70.0,100.0)", find ("c", r))
      (* a min that the grow share already covers changes nothing *)
      val r = kids2 (Row, JStart,
                     [ leaf ("a", 1.0, SOME 0.0, 80.0, 0.0)
                     , leaf ("b", 1.0, SOME 0.0, 0.0, 0.0) ])
      val () = checkString "grow above min: b" ("(150.0,0.0,150.0,100.0)", find ("b", r))

      (* ---- fmtReal spot checks ---- *)
      val () = section "fmtReal"
      val () = checkString "fmtReal 10.0"  ("10.0", fmtReal 10.0)
      val () = checkString "fmtReal neg"   ("-2.5", fmtReal (~2.5))
      val () = checkString "fmtReal zero"  ("0.0",  fmtReal 0.0)
      val () = checkString "fmtReal trim"  ("3.14", fmtReal 3.14)
    in
      ()
    end

  fun run () =
    ( reset (); runAll (); LayoutMoreTests.runAll (); FlexTests.runAll ()
    ; Harness.run () )
end

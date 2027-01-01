(* demo.sml - two layouts.

   1. `Layout`: a small dashboard (header / sidebar + content / footer) in a
      320x200 viewport, printed as text and written as an SVG overlay to
      assets/dashboard.svg; then the result tree is hit-tested and snapped.
   2. `Flex`: a message card whose sizes all come from its content - wrapped
      text measured by a callback, a wrapping row of chips, a button pushed
      to the right by an auto margin - printed and written to assets/card.svg.

   Deterministic and byte-identical across compilers: all coordinates go
   through Layout.fmtReal and the SVG is built directly (sml-layout stays
   dependency-free). *)

open Layout

(* The boxes are written with the builders: start from `box`, `row`, `column`
   or `leaf` and change the fields that differ from the defaults. *)
fun fixed (tag, size) = withBasis (SOME size) (leaf (tag, { w = 0.0, h = 0.0 }))
fun filler tag = withGrow 1.0 (leaf (tag, { w = 0.0, h = 0.0 }))

val dashboard =
  withTag "root" (withPadding (uniform 8.0) (withGap 8.0 (column
    [ fixed ("header", 32.0)
    , withTag "body" (withGrow 1.0 (withGap 8.0
        (row [fixed ("sidebar", 80.0), filler "content"])))
    , fixed ("footer", 24.0) ])))

val W = 320 and H = 200
val results = solve { width = real W, height = real H } dashboard

(* ---- text dump ---- *)
fun rectStr ({ x, y, w, h } : rect) =
  "x=" ^ fmtReal x ^ " y=" ^ fmtReal y ^ " w=" ^ fmtReal w ^ " h=" ^ fmtReal h

fun pad (n, s) =
  if String.size s >= n then s
  else s ^ String.implode (List.tabulate (n - String.size s, fn _ => #" "))

val lines =
  List.map
    (fn (SOME t, r) => "  " ^ pad (10, t) ^ rectStr r
      | (NONE, r) => "  " ^ pad (10, "?") ^ rectStr r)
    results

val report =
  String.concatWith "\n" ("sml-layout demo - dashboard (320x200)" :: "" :: lines)
  ^ "\n"

(* ---- SVG overlay ---- *)
fun fill tag =
  case tag of
      SOME "root"    => "#1e293b"
    | SOME "header"  => "#3b82f6"
    | SOME "body"    => "#334155"
    | SOME "sidebar" => "#22c55e"
    | SOME "content" => "#f59e0b"
    | SOME "footer"  => "#a855f7"
    | _              => "#888888"

fun textEl (tag, { x, y, ... } : rect) =
  case tag of
      SOME t =>
        "  <text x=\"" ^ fmtReal (x + 4.0) ^ "\" y=\"" ^ fmtReal (y + 14.0)
        ^ "\" font-family=\"monospace\" font-size=\"11\" fill=\"#f8fafc\">" ^ t ^ "</text>"
    | NONE => ""

fun svgOf (w, h, fillOf, rs) =
  String.concatWith "\n"
    ([ "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"" ^ Int.toString w
       ^ "\" height=\"" ^ Int.toString h ^ "\" viewBox=\"0 0 "
       ^ Int.toString w ^ " " ^ Int.toString h ^ "\">" ]
     @ List.map (fn (tag, { x, y, w, h } : rect) =>
         "  <rect x=\"" ^ fmtReal x ^ "\" y=\"" ^ fmtReal y
         ^ "\" width=\"" ^ fmtReal w ^ "\" height=\"" ^ fmtReal h
         ^ "\" fill=\"" ^ fillOf tag ^ "\" stroke=\"#0f172a\" stroke-width=\"1\"/>") rs
     @ List.filter (fn s => s <> "") (List.map textEl rs)
     @ [ "</svg>" ])
  ^ "\n"

fun save (path, text) =
  let val os = TextIO.openOut path
  in TextIO.output (os, text); TextIO.closeOut os end

val () = save ("assets/dashboard.svg", svgOf (W, H, fill, results))
val () = print report

(* ---- the same layout as a tree: hit-testing and pixel snapping ---- *)
val tree = solveTree { width = real W, height = real H } dashboard
fun under (x, y) =
  "  (" ^ fmtReal x ^ ", " ^ fmtReal y ^ ") is over: "
  ^ (case hitTest tree (x, y) of
         [] => "nothing"
       | ts => String.concatWith " < " ts)
val thirds =
  solveTree { width = 100.0, height = 10.0 }
    (row [filler "a", filler "b", filler "c"])
fun widths t =
  String.concatWith " " (List.map (fn (_, r : rect) => fmtReal (#w r)) (List.tl (flatten t)))
val () =
  print (String.concatWith "\n"
    [ "", "hit-testing the dashboard", under (150.0, 100.0), under (40.0, 100.0)
    , under (4.0, 4.0), under (400.0, 4.0)
    , "", "three equal columns in 100 units"
    , "  exact widths:   " ^ widths thirds
    , "  snapped widths: " ^ widths (snap thirds), "" ])

(* ---- Flex: a card sized by its content ---- *)
structure F = Flex

(* A stand-in for real text measurement (sml-text-layout would do this):
   every character is 6 wide, every line 14 tall, and the text wraps at any
   width. *)
fun label (tag, chars) =
  let
    val natural = 6.0 * real chars
    fun measure NONE = { w = natural, h = 14.0 }
      | measure (SOME w) =
          if w >= natural then { w = natural, h = 14.0 }
          else if w < 6.0 then { w = 6.0, h = 14.0 * real chars }
          else { w = w, h = 14.0 * Real.realCeil (natural / (6.0 * Real.realFloor (w / 6.0))) }
  in
    F.withTag tag (F.text measure)
  end

fun chip (tag, chars) =
  F.withTag tag (F.withShrink 0.0 (F.withPadding (symmetric { horizontal = 6.0, vertical = 2.0 })
    (F.row [label (tag ^ ".text", chars)])))

val card =
  F.withTag "card" (F.withPadding (uniform 10.0) (F.withGap 8.0 (F.column
    [ F.withTag "head" (F.withGap 8.0 (F.withAlign Center (F.row
        [ F.withTag "avatar" (F.withShrink 0.0 (F.sized (32.0, 32.0)))
        , label ("title", 18)
        , F.withTag "menu" (F.withMarginAuto { top = false, right = false, bottom = false, left = true }
            (F.withShrink 0.0 (F.sized (16.0, 16.0)))) ])))
    , label ("body", 120)
    , F.withTag "chips" (F.withWrap F.Wrap (F.withGaps { main = 6.0, cross = 4.0 }
        (F.row [chip ("c1", 6), chip ("c2", 9), chip ("c3", 4), chip ("c4", 11), chip ("c5", 7)])))
    , F.withTag "actions" (F.withJustify F.JEnd (F.withGap 8.0 (F.row
        [ F.withTag "cancel" (F.withShrink 0.0 (F.sized (64.0, 24.0)))
        , F.withTag "ok" (F.withShrink 0.0 (F.sized (48.0, 24.0))) ]))) ])))

val CW = 260
val natural = F.measure card
val needed = F.measureWithin (real CW) card
val CH = Real.ceil (#h needed)
val cardRects = F.solve { width = real CW, height = real CH } card

fun cardFill tag =
  case tag of
      SOME "card"   => "#1e293b"
    | SOME "avatar" => "#3b82f6"
    | SOME "menu"   => "#64748b"
    | SOME "title"  => "#334155"
    | SOME "body"   => "#334155"
    | SOME "cancel" => "#a855f7"
    | SOME "ok"     => "#22c55e"
    | SOME "chips"  => "none"
    | SOME t => if String.isSuffix ".text" t then "none"
                else if String.isPrefix "c" t then "#f59e0b" else "none"
    | NONE => "none"

val visible =
  List.filter (fn (SOME t, _) => not (String.isSuffix ".text" t) | (NONE, _) => false) cardRects

val () = save ("assets/card.svg", svgOf (CW, CH, cardFill, visible))
val () =
  print (String.concatWith "\n"
    ([ "", "Flex demo - a card sized by its content (written to assets/card.svg)"
     , ""
     , "  natural size:       " ^ fmtReal (#w natural) ^ " x " ^ fmtReal (#h natural)
     , "  at width " ^ Int.toString CW ^ ":       " ^ fmtReal (#w needed) ^ " x " ^ fmtReal (#h needed)
     , "" ]
     @ List.map (fn (t, r) => "  " ^ pad (10, getOpt (t, "?")) ^ rectStr r) visible)
    ^ "\n")

(* demo.sml - solve a small dashboard layout (header / sidebar + content /
   footer) inside a 320x200 viewport, print the resolved rects as text, and
   write an SVG overlay to assets/dashboard.svg. Deterministic and byte-
   identical across compilers: all coordinates go through Layout.fmtReal and the
   SVG is built directly (sml-layout stays dependency-free). *)

open Layout

val z : edges = { top = 0.0, right = 0.0, bottom = 0.0, left = 0.0 }
fun edges t : edges = { top = t, right = t, bottom = t, left = t }

fun leaf (tag, grow, basis) =
  Box { dir = Row, justify = JStart, align = Stretch
      , grow = grow, basis = basis, padding = z, margin = z, gap = 0.0
      , min = { w = 0.0, h = 0.0 }, tag = SOME tag, children = [] }

val dashboard =
  Box { dir = Column, justify = JStart, align = Stretch
      , grow = 1.0, basis = NONE, padding = edges 8.0, margin = z, gap = 8.0
      , min = { w = 0.0, h = 0.0 }, tag = SOME "root"
      , children =
          [ leaf ("header", 0.0, SOME 32.0)
          , Box { dir = Row, justify = JStart, align = Stretch
                , grow = 1.0, basis = NONE, padding = z, margin = z, gap = 8.0
                , min = { w = 0.0, h = 0.0 }, tag = SOME "body"
                , children =
                    [ leaf ("sidebar", 0.0, SOME 80.0)
                    , leaf ("content", 1.0, NONE) ] }
          , leaf ("footer", 0.0, SOME 24.0) ] }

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

fun rectEl (tag, { x, y, w, h } : rect) =
  "  <rect x=\"" ^ fmtReal x ^ "\" y=\"" ^ fmtReal y
  ^ "\" width=\"" ^ fmtReal w ^ "\" height=\"" ^ fmtReal h
  ^ "\" fill=\"" ^ fill tag ^ "\" stroke=\"#0f172a\" stroke-width=\"1\"/>"

fun textEl (tag, { x, y, ... } : rect) =
  case tag of
      SOME t =>
        "  <text x=\"" ^ fmtReal (x + 4.0) ^ "\" y=\"" ^ fmtReal (y + 14.0)
        ^ "\" font-family=\"monospace\" font-size=\"11\" fill=\"#f8fafc\">" ^ t ^ "</text>"
    | NONE => ""

val svg =
  String.concatWith "\n"
    ([ "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"" ^ Int.toString W
       ^ "\" height=\"" ^ Int.toString H ^ "\" viewBox=\"0 0 "
       ^ Int.toString W ^ " " ^ Int.toString H ^ "\">" ]
     @ List.map rectEl results
     @ List.filter (fn s => s <> "") (List.map textEl results)
     @ [ "</svg>" ])
  ^ "\n"

val () =
  let val os = TextIO.openOut "assets/dashboard.svg"
  in TextIO.output (os, svg); TextIO.closeOut os end

val () = print report

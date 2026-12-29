# sml-layout

[![CI](https://github.com/sjqtentacles/sml-layout/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-layout/actions/workflows/ci.yml)

A pure **constraint / flexbox-style box-layout solver** in Standard ML: give it
a tree of boxes and a viewport, get back the resolved absolute rectangle of
every box.

This is the geometric backbone of the pure-SML GUI stack — both the native
immediate-mode widget toolkit (`sml-ui`) and the web front-end (`sml-tea`) sit
on it — so it is deliberately **dependency-free**. Layout is a pure function:
no FFI, no clock, no mutation. Reals are emitted through `fmtReal` (decimal
point always, leading `-` never `~`), so the geometry is **byte-identical on
MLton and Poly/ML**.

The model is a familiar CSS-flexbox subset: each box lays its children along a
main axis (`Row`/`Column`) with `flex-grow` weights, a `flex-basis`, padding,
margins, a between-children `gap`, `min` sizes, plus `justify` (main-axis
distribution) and `align` (cross-axis placement).

## API

```sml
structure Layout : sig
  datatype dir = Row | Column
  datatype align = Start | Center | End | Stretch
  datatype justify = JStart | JCenter | JEnd | SpaceBetween | SpaceAround

  type edges = { top : real, right : real, bottom : real, left : real }
  type size  = { w : real, h : real }
  type rect  = { x : real, y : real, w : real, h : real }

  datatype 'a box = Box of
    { dir : dir, justify : justify, align : align
    , grow : real, basis : real option
    , padding : edges, margin : edges, gap : real
    , min : size, tag : 'a option
    , children : 'a box list }

  (* Solve within a viewport; each box's tag paired with its absolute resolved
     rect, in pre-order (root first). *)
  val solve : { width : real, height : real } -> 'a box -> ('a option * rect) list

  val fmtReal : real -> string
end
```

### How a box resolves

1. A box is allocated an **outer** (margin-box) rectangle. Subtracting its
   `margin` gives the **border rect** reported for its `tag` (never smaller than
   `min`); subtracting `padding` gives the **content rect** its children fill.
2. Along the main axis, each child's base size is its `basis` (or its `min` on
   that axis when `basis = NONE`). Leftover space after bases, margins, and gaps
   is shared among children by `grow` weight. A child that would end up below
   its `min` is held at `min` and the remaining space is shared again among the
   others, so siblings never overlap it.
3. When **nothing grows**, `justify` distributes the leftover
   (`JCenter`/`JEnd`/`SpaceBetween`/`SpaceAround`); on the cross axis `align`
   places each child (`Stretch` fills, otherwise `Start`/`Center`/`End`).

### Example

```sml
open Layout
val z : edges = { top = 0.0, right = 0.0, bottom = 0.0, left = 0.0 }
fun leaf (tag, grow) =
  Box { dir = Row, justify = JStart, align = Stretch, grow = grow, basis = NONE
      , padding = z, margin = z, gap = 0.0, min = { w = 0.0, h = 0.0 }
      , tag = SOME tag, children = [] }

val row = Box { dir = Row, justify = JStart, align = Stretch, grow = 1.0
              , basis = NONE, padding = z, margin = z, gap = 0.0
              , min = { w = 0.0, h = 0.0 }, tag = SOME "root"
              , children = [ leaf ("a", 1.0), leaf ("b", 2.0), leaf ("c", 1.0) ] }

(* three children share 300px by weight 1:2:1 -> 75 / 150 / 75 *)
val rects = solve { width = 300.0, height = 100.0 } row
```

### Demo

`make example` solves a small dashboard (header / sidebar + content / footer)
in a 320×200 viewport, prints the resolved rects, and writes
[`assets/dashboard.svg`](assets/dashboard.svg):

![dashboard layout](assets/dashboard.svg)

```
sml-layout demo - dashboard (320x200)

  root      x=0.0 y=0.0 w=320.0 h=200.0
  header    x=8.0 y=8.0 w=304.0 h=32.0
  body      x=8.0 y=48.0 w=304.0 h=112.0
  sidebar   x=8.0 y=48.0 w=80.0 h=112.0
  content   x=96.0 y=48.0 w=216.0 h=112.0
  footer    x=8.0 y=168.0 w=304.0 h=24.0
```

## Build & test

Requires [MLton](http://mlton.org/) and/or [Poly/ML](https://polyml.org/).

```sh
make test        # build + run the suite under MLton
make test-poly   # run the suite under Poly/ML
make all-tests   # both
make example     # build + run the demo (writes assets/dashboard.svg)
make clean
```

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-layout
smlpkg sync
```

Reference `lib/github.com/sjqtentacles/sml-layout/layout.mlb` from your own
`.mlb` (MLton / MLKit), or feed `sources.mlb` to `tools/polybuild` (Poly/ML).

## Layout

```
sml.pkg                                       smlpkg manifest
Makefile                                      MLton + Poly/ML targets
.github/workflows/ci.yml                      CI: MLton + Poly/ML (Variant B)
lib/github.com/sjqtentacles/sml-layout/
  layout.sig     LAYOUT signature
  layout.sml     flexbox solver
  sources.mlb    ordered source list
  layout.mlb     public basis
examples/
  demo.sml       dashboard solve -> assets/dashboard.svg
test/
  harness.sml    shared assertion harness
  test.sml       exact-rect vectors (47 checks)
  entry.sml / main.sml
tools/polybuild  Poly/ML build wrapper
```

CI uses **Variant B** (Poly/ML 5.9.1 built from source) because the solver does
real-valued ratio arithmetic; the 5.7.1 apt package's X86 code generator can
crash on such code.

## Tests

47 deterministic checks asserting **exact resolved rectangles** (formatted via
`fmtReal`): full-bleed fill; equal and weighted (`1:2:1`) flex rows; fixed
`basis` subtracted before distributing the remainder; `padding`/`margin`/`gap`
offsets; nested Row-in-Column composing absolute coordinates;
`JCenter`/`JEnd`/`SpaceBetween`/`SpaceAround` placement; `Start`/`Center`/`End`
cross-axis alignment; and `min`-size clamping. Run `make all-tests` to verify
identical output under both compilers.

## License

MIT. See [LICENSE](LICENSE).

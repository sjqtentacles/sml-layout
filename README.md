# sml-layout

[![CI](https://github.com/sjqtentacles/sml-layout/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-layout/actions/workflows/ci.yml)

A pure **flexbox-style box-layout solver** in Standard ML: give it a tree of
boxes and a viewport, get back the resolved absolute rectangle of every box.
(It was first described as a "constraint" solver; it solves no constraint
system, it lays boxes out in flexbox fashion.)

It is the geometry layer of the pure-SML GUI stack (the widget toolkit
`sml-ui` is built on it), so it is deliberately **dependency-free**. Layout is a pure
function: no FFI, no clock, no state a caller can see. Reals are emitted
through `fmtReal` (decimal point always, leading `-` never `~`), so the
geometry is **byte-identical on MLton and Poly/ML**.

There are two solvers:

- **`Layout`**, the original: each box lays its children along a main axis
  (`Row`/`Column`) with `flex-grow` weights, a `flex-basis`, padding, margins,
  a between-children `gap`, `min` sizes, plus `justify` (main-axis
  distribution) and `align` (cross-axis placement). One top-down pass; nothing
  is measured and nothing shrinks. It now also has builders, `measure`/`fit`,
  and a result tree with hit-testing and pixel snapping.
- **`Flex`**, a fuller solver following the layout algorithm of
  [CSS Flexible Box Layout Level 1](https://www.w3.org/TR/css-flexbox-1/#layout-algorithm):
  content-sized boxes (including caller-measured text that wraps), `shrink`,
  `max` sizes, definite `width`/`height`, the freeze-and-redistribute loop,
  fractional grow sums, reversed directions, `order`, `alignSelf`, auto
  margins, and wrapping into lines with `alignContent`.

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

  (* --- added later; `solve` and `fmtReal` are unchanged --- *)

  (* builders: start from a default and change what differs *)
  val noEdges   : edges
  val uniform   : real -> edges
  val symmetric : { horizontal : real, vertical : real } -> edges
  val box    : 'a box                    (* Row, JStart, Stretch, all zeros *)
  val row    : 'a box list -> 'a box
  val column : 'a box list -> 'a box
  val leaf   : 'a * size -> 'a box       (* tag and min size *)
  val withTag : 'a -> 'a box -> 'a box   (* and withoutTag, withDir, withJustify,
       withAlign, withGrow, withBasis, withPadding, withMargin, withGap,
       withMin, withChildren: each replaces one field *)

  (* size a box needs for its content; `fit` raises every `min` to it *)
  val measure : 'a box -> size
  val fit     : 'a box -> 'a box

  (* the same rectangles as `solve`, as a tree *)
  datatype 'a laid = Laid of
    { tag : 'a option, rect : rect, content : rect, children : 'a laid list }
  val solveTree : { width : real, height : real } -> 'a box -> 'a laid
  val flatten   : 'a laid -> ('a option * rect) list   (* = solve *)
  val count     : 'a laid -> int
  val hitTest   : 'a laid -> real * real -> 'a list    (* innermost first *)
  val findTag   : ('a -> bool) -> 'a laid -> rect option
  val overflow  : 'a laid -> rect                      (* bounding rect *)
  val snap      : 'a laid -> 'a laid                   (* whole-unit edges *)
  val rectToString : rect -> string                    (* "(x,y,w,h)" *)
end

structure Flex : sig
  datatype dir = Row | Column | RowReverse | ColumnReverse
  datatype wrap = NoWrap | Wrap | WrapReverse
  datatype justify = JStart | JCenter | JEnd | SpaceBetween | SpaceAround | SpaceEvenly
  datatype align = datatype Layout.align
  datatype alignContent = CStart | CCenter | CEnd | CStretch | CSpaceBetween | CSpaceAround
  type sides = { top : bool, right : bool, bottom : bool, left : bool }

  type 'a node                            (* abstract: use the builders *)
  val node   : 'a node                    (* CSS defaults: grow 0, shrink 1 *)
  val row    : 'a node list -> 'a node
  val column : 'a node list -> 'a node
  val sized  : real * real -> 'a node     (* leaf with width and height *)
  val text   : (real option -> size) -> 'a node   (* leaf measured by a callback *)

  val withTag : 'a -> 'a node -> 'a node  (* and withChildren, withDir, withWrap,
       withJustify, withAlign, withAlignContent, withPadding, withGap, withGaps,
       withGrow, withShrink, withBasis, withAlignSelf, withOrder, withMargin,
       withMarginAuto, withWidth, withHeight, withMin, withMax, withMeasure *)

  val fromBox       : 'a Layout.box -> 'a node
  val measure       : 'a node -> size            (* natural size *)
  val measureWithin : real -> 'a node -> size    (* size at a given width *)
  val solve     : { width : real, height : real } -> 'a node -> ('a option * rect) list
  val solveTree : { width : real, height : real } -> 'a node -> 'a Layout.laid
end
```

The full signatures, with the rules for each function, are in
[`layout.sig`](lib/github.com/sjqtentacles/sml-layout/layout.sig) and
[`flex.sig`](lib/github.com/sjqtentacles/sml-layout/flex.sig).

### How a box resolves (`Layout.solve`)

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

Limits: the root fills the viewport, so its own `grow` and `basis` are ignored;
children that overflow are not shrunk; and a container with no `basis` and a
zero `min` has main size 0 unless it grows, because nothing is measured. For
the last one use `fit`, which sets every box's `min` to the size of its
content (`measure`) so that `solve vp (fit tree)` sizes containers to their
children; or use `Flex`.

### What `Flex` adds

- A node with no `basis`, `width` or `height` is as large as its content.
  Leaves can carry a `measure` function (`Flex.text`) that is told the
  available width and answers with the content size, so text measured by the
  caller wraps and its container grows taller to fit.
- Overflow is removed in proportion to `shrink` x base size (less padding);
  `min` and `max` are honoured by freezing the children that hit them and
  sharing the space again among the rest (CSS Flexbox section 9.7). They do not
  alter the base size itself.
- A grow sum below 1 hands out only that fraction of the free space.
- `justify` applies to whatever space is left (also `SpaceEvenly`); with
  overflow, `JCenter` overflows on both sides, `JEnd` at the start, and the
  `Space...` modes keep the start edge in view.
- `RowReverse`/`ColumnReverse`, `order`, `alignSelf`, and auto margins that
  absorb free space.
- `Wrap`/`WrapReverse` break children into lines, each flexed on its own,
  stacked with `alignContent` and a separate cross-axis gap.
- Hostile input (NaN, infinities, negative sizes, magnitudes above 1e60) is
  sanitised: never an exception, never a NaN or infinite coordinate.

Not implemented: baseline alignment, percentages, aspect ratio, absolutely
positioned children, and CSS's automatic content-based minimum (`min` defaults
to 0, so give a `min` or `shrink = 0` to anything that must not be squeezed).
The min-content width of measured text is taken as 0, because a `measure`
function cannot report its longest word. `flex.sig` lists the few cases where
nested trees come out differently in a browser.
`Flex.solve` is a different model from `Layout.solve`, not a drop-in
replacement; `flex.sig` says where `fromBox` agrees with `Layout.solve`.

### Example

```sml
open Layout
fun cell (tag, grow) = withGrow grow (leaf (tag, { w = 0.0, h = 0.0 }))

(* three children share 300px by weight 1:2:1 -> 75 / 150 / 75 *)
val rects =
  solve { width = 300.0, height = 100.0 }
        (withTag "root" (row [cell ("a", 1.0), cell ("b", 2.0), cell ("c", 1.0)]))

(* as a tree: which boxes are under a point, innermost first *)
val tree = solveTree { width = 300.0, height = 100.0 }
             (withTag "root" (row [cell ("a", 1.0), cell ("b", 2.0), cell ("c", 1.0)]))
val hit = hitTest tree (100.0, 50.0)            (* ["b", "root"] *)
```

The eleven-field `Box { ... }` record still works and means the same.

With `Flex` nothing has to be sized by hand:

```sml
structure F = Flex

(* the caller measures text; here every character is 6 wide and 14 tall *)
fun label chars =
  F.text (fn NONE   => { w = 6.0 * real chars, h = 14.0 }
           | SOME w => if w >= 6.0 * real chars
                       then { w = 6.0 * real chars, h = 14.0 }
                       else { w = w, h = 14.0 * Real.realCeil (6.0 * real chars / w) })

val page =
  F.withPadding (Layout.uniform 10.0) (F.withGap 8.0 (F.column
    [ F.withTag "text" (label 100)                         (* 600 wide unwrapped *)
    , F.withJustify F.JEnd (F.row
        [F.withTag "ok" (F.withShrink 0.0 (F.sized (48.0, 24.0)))]) ]))

(* 220 wide, so the text has 200: three lines, 42 high; "ok" sits below it
   at the right edge: (162, 60, 48, 24) *)
val rects = F.solve { width = 220.0, height = 300.0 } page
val size  = F.measureWithin 220.0 page                     (* 220 x 94 *)
```

### Demo

`make example` solves a small dashboard (header / sidebar + content / footer)
in a 320×200 viewport with `Layout`, prints the resolved rects, and writes
[`assets/dashboard.svg`](assets/dashboard.svg); it then hit-tests and snaps
the result tree, and lays out a content-sized card with `Flex`
([`assets/card.svg`](assets/card.svg)):

![dashboard layout](assets/dashboard.svg)
![card layout](assets/card.svg)

```
sml-layout demo - dashboard (320x200)

  root      x=0.0 y=0.0 w=320.0 h=200.0
  header    x=8.0 y=8.0 w=304.0 h=32.0
  body      x=8.0 y=48.0 w=304.0 h=112.0
  sidebar   x=8.0 y=48.0 w=80.0 h=112.0
  content   x=96.0 y=48.0 w=216.0 h=112.0
  footer    x=8.0 y=168.0 w=304.0 h=24.0

hit-testing the dashboard
  (150.0, 100.0) is over: content < body < root
  (40.0, 100.0) is over: sidebar < body < root
  (4.0, 4.0) is over: root
  (400.0, 4.0) is over: nothing

three equal columns in 100 units
  exact widths:   33.333333 33.333333 33.333333
  snapped widths: 33.0 34.0 33.0

Flex demo - a card sized by its content (written to assets/card.svg)

  natural size:       740.0 x 132.0
  at width 260:       260.0 x 182.0

  card      x=0.0 y=0.0 w=260.0 h=182.0
  head      x=10.0 y=10.0 w=240.0 h=32.0
  avatar    x=10.0 y=10.0 w=32.0 h=32.0
  title     x=50.0 y=19.0 w=108.0 h=14.0
  menu      x=234.0 y=18.0 w=16.0 h=16.0
  body      x=10.0 y=50.0 w=240.0 h=42.0
  chips     x=10.0 y=100.0 w=240.0 h=40.0
  c1        x=10.0 y=100.0 w=48.0 h=18.0
  c2        x=64.0 y=100.0 w=66.0 h=18.0
  c3        x=136.0 y=100.0 w=36.0 h=18.0
  c4        x=10.0 y=122.0 w=78.0 h=18.0
  c5        x=94.0 y=122.0 w=54.0 h=18.0
  actions   x=10.0 y=148.0 w=240.0 h=24.0
  cancel    x=130.0 y=148.0 w=64.0 h=24.0
  ok        x=202.0 y=148.0 w=48.0 h=24.0
```

## Build & test

Requires [MLton](http://mlton.org/) and/or [Poly/ML](https://polyml.org/).

```sh
make test             # build + run the suite under MLton
make test-poly        # run the suite under Poly/ML
make verify-identical # byte-compare the two compilers' test output
make all-tests        # all three
make example          # build + run the demo (writes assets/*.svg)
make example-poly     # the demo under Poly/ML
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
  layout.sml     the original solver, builders, measure/fit, result tree
  flex.sig       FLEX signature
  flex.sml       the CSS-flexbox solver (uses Layout's types)
  sources.mlb    ordered source list
  layout.mlb     public basis
examples/
  demo.sml       dashboard and card -> assets/dashboard.svg, assets/card.svg
test/
  harness.sml       shared assertion harness
  test.sml          the original exact-rect vectors (47 checks)
  test_layout2.sml  more Layout vectors, builders, measure/fit, result tree
  test_flex.sml     Flex vectors and properties
  entry.sml / main.sml
tools/polybuild  Poly/ML build wrapper
```

CI uses **Variant B** (Poly/ML 5.9.2 built from source) because the solver does
real-valued ratio arithmetic; the 5.7.1 apt package's X86 code generator can
crash on such code. (Poly/ML 5.9.2 on Arm64 also failed, with
`InternalError: asGenReg`, on an earlier version of `flex.sml`, which is why its
functions are kept small. The present file compiles there at every inlining
limit tried, `PolyML.Compiler.maxInlineSize` from 0 to 100,000; the default is
80.)

## Tests

464 deterministic checks; `make all-tests` runs them under both compilers and
compares the output byte for byte.

- **Original vectors (47)**: exact resolved rectangles (formatted via
  `fmtReal`) for full-bleed fill; equal and weighted (`1:2:1`) flex rows; fixed
  `basis` subtracted before distributing the remainder;
  `padding`/`margin`/`gap` offsets; nested Row-in-Column composing absolute
  coordinates; `JCenter`/`JEnd`/`SpaceBetween`/`SpaceAround` placement;
  `Start`/`Center`/`End` cross-axis alignment; and `min`-size clamping.
- **More `Layout` vectors**: `Column` under every `justify` and `align`,
  result order, untagged boxes, asymmetric padding and margin, margins on
  several siblings, `justify` with a gap, a single child, overflow, mixed
  basis and grow, cross-axis margins, an empty container, and `fmtReal` edge
  cases (tiny values, an exact rounding tie, 1e15).
- **New `Layout` functions**: every builder against a field-by-field dump;
  `measure` and `fit`; `solveTree`, `flatten`, `count`, `hitTest`, `findTag`,
  `overflow`, `snap`, `rectToString`.
- **`Flex` vectors**, worked out by hand from the CSS algorithm (a group of
  them also checked against Chrome 157): grow, shrink,
  `min`/`max` freezing over several rounds, all six `justify` modes with room
  and with overflow, `align`/`alignSelf`, reversed directions, `order`, auto
  margins on both axes, wrapping with every `alignContent`, content sizing,
  and text measured by a callback in columns, rows and nested cards.
- **Properties over pseudo-random trees** (a 32-bit LCG, fixed seeds):
  `flatten o solveTree` equals `solve` bit for bit; one result per box in
  pre-order; transposing a tree transposes every rectangle exactly; doubling
  every length doubles every rectangle exactly; growing children fill the line;
  every `Flex` rectangle is finite and within its `min`/`max`; `Flex.fromBox`
  agrees with `Layout.solve` on the family of trees where the two models
  coincide; NaN, infinite and negative inputs never raise.
- **Exact-bit digests**: two checks compare a hash of the exact binary digits of
  every rectangle of 1,500 random layouts each with a recorded value, so a
  change in the last bit of any of them fails on either compiler. (They say
  that something changed, not which result is right.)
- **Large inputs**: 100,000 children, 100,000 wrapped boxes, 100,000 ordered
  boxes, and chains 100,000 boxes deep.

## License

MIT. See [LICENSE](LICENSE).

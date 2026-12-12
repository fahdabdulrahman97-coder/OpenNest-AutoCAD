# OpenNest for AutoCAD

`opennest.lsp` adds the **OPENNEST** command to AutoCAD for Windows. It sends the selected outlines to the
OpenNest solver (`opennest_job.exe`, the same `nest_physics` engine as the Grasshopper plugin), then
copies, rotates and moves each part onto its sheet.

## 1. Build `opennest_job.exe` (once)

You need Visual Studio 2022 (with "Desktop development with C++") and CMake. From the repository root:

```bat
cmake -S src/opennest_job -B build/opennest_job -A x64
cmake --build build/opennest_job --config Release
```

The program is written to `build\opennest_job\Release\opennest_job.exe`. It is a single file with no
DLLs, so you can copy it anywhere.

## Which `opennest_job.exe`

- `opennest_job.exe` is built for Intel 13th-generation (and AMD Zen 2) and newer processors: it uses AVX2
  and is tuned for them. It does not start on processors without AVX2.
- `opennest_job_any_cpu.exe` has the same features for any 64-bit PC. To use it, rename it to
  `opennest_job.exe`, or run `OPENNESTEXE` and select it.

Both prepare the parts on all CPU cores and use every core for the gap-filling search that runs after the main nesting (the step that took most of
the time on detailed outlines). On a 4-core test machine a 47-part job went from 30.6 s to 7.7 s with an
identical layout; machines with more cores gain more.

On processors with 16 or more hardware threads, the `Freeform` engine also runs several independent nesting
attempts at once (one per 8 threads, at most 4), each with a different random start, and keeps the best:
fewest unplaced parts, then fewest sheets. This costs no extra time on such machines and can give a better
layout. With fewer threads, one attempt runs as before. To choose the number yourself, set the environment
variable `OPENNEST_STARTS` (for example `OPENNEST_STARTS=1` to switch it off).

## 2. Load the LISP

Run `APPLOAD` and load `autocad\opennest.lsp`. To load it automatically, add it to the Startup Suite
(Contents...). The first time you run `OPENNEST` it asks where `opennest_job.exe` is and remembers the
answer. To choose a different file later, run `OPENNESTEXE`.

## 3. Use it

1. Draw each part's outer edge as one closed outline: an LWPOLYLINE (arcs are fine), CIRCLE, ELLIPSE or
   closed SPLINE, flat in the WCS. If an outer edge is made of separate lines and arcs, join them first
   with `JOIN`. Everything inside the outer edge belongs to that part and moves with it: holes, engraving,
   text, lines and blocks.
2. Draw the sheet as a closed outline. Closed outlines drawn inside the sheet are keep-out areas. You can
   select several sheet outlines, for example offcuts.
3. Run `OPENNEST`, then select the parts, then the sheets, and answer the prompts:
   - **Copies of each part.** Type `Each` to give every part its own quantity; each part is highlighted
     while you enter it.
   - **Copies of each sheet available.**
   - **Spacing between parts** and **Margin from sheet edges.**
   - **Layout style.** `Freeform` (the default) slides parts apart until they fit, at any angle allowed by
     Rotation. `Rows` places each part as far to the bottom-left as it fits, which gives tidy rows like
     DeepNest-style nesters and is usually much faster. With `Rows`, a `Free` rotation means 90° steps.
     `Mixed` nests the rectangular parts first with `Rows` (tidy rows), then every other part with `Freeform`
     into the space that is left, keeping the normal spacing, and then onto empty sheets.
   - **Rotation.** `Free` (any angle), `Quarter` (90° steps), `Half` (180°) or `None`.
   - **Quality.** `Fast`, `Normal` or `Best` (`Best` is slower).
   - **Nest small parts inside the holes of larger parts?** The default is `No`. With `Yes`, a closed
     outline directly inside a part becomes a hole that other parts can be placed in, but only when it is
     on the same layer and colour as the part's outer outline (so engraving on another layer or colour is
     never filled) and nothing else of the part lies inside it.
   - **Time limit in seconds.** The solver stops when it finishes or this limit is reached.
   - **Keep the last sheet's free space in one block?** The default is `Yes`. The parts on the last,
     partly filled sheet are nested again into the first quarter, half or three quarters of the sheet,
     along its long side. The smallest one that holds them all is kept, so the rest of the sheet stays
     free as one offcut. If none of the smaller areas fits, or the sheet is not a rectangle, the last sheet
     stays as first nested. Each attempt is limited to half the time limit, and at least 10 seconds.
   - **Delete the original parts afterwards?**

The last sheet's clear piece is outlined on the layer `OPENNEST-FREE`. This is the whole strip from the
far edge of the parts to the end of the sheet, along its long side. The outline is labelled with its share
of the sheet, rounded down to sixteenths, and its size, for example `FREE 5/16 OF SHEET` and
`762.5 x 1220.0`. Gaps between parts are not counted. Nothing is drawn when the clear piece is under 1/16
of the sheet.

While the solver runs, a live preview shows its current best layout, updated several times a second. The
solver keeps the latest layout in a small file (its `--live` option). Up to twice a second, AutoCAD renames
that file and reads the renamed copy. It never opens the solver's file directly, because the solver's next
update would fail while the file was open. Only the outlines that moved are redrawn. The status bar shows the
elapsed time, so you can see the run is still going while the best layout stays the same. The preview
uses outlines of the parts on the layer `OPENNEST-PREVIEW`, and extra sheets are outlined as they start
being used. A part is cyan when it lies inside its sheet and red while it still sticks out. The `Freeform`
solver parks parts it has not fitted yet partly outside the sheet, so red parts between sheets are normal
during a run. The final result never has them. Press `Esc` to stop early: the solver keeps the best layout it has found and the command
places it, but only if that layout has no overlaps. The preview is removed when the run ends. The re-runs
that keep the last sheet's free space in one block are previewed in the same way.

If the first run leaves parts unplaced, the command nests just those parts again, straight away, with the
live preview. They go first into the space left on the sheets already used, and only then onto the empty
sheet copies. The parts already placed stay where they are; the solver gets their outlines as occupied
areas and keeps the normal spacing to them.
Anything that still does not fit, for example because no empty sheet copy is left, is copied to the left of
the first sheet, stacked from its top edge down under a red `UNPLACED (n)` label on the layer
`OPENNEST-UNPLACED`.

Press `Esc` at any time during a run to stop it. The solver stops within about 3 seconds and checks its
current layout: any part that overlaps another or sticks out of its sheet is set unplaced, and the rest is
placed as usual. Unplaced parts appear on the left. After `Esc`, no second attempt or last-sheet re-nest is
started.

The nested parts are placed on the original sheet. Each extra sheet copy that is used is drawn again to
the right, at 110 % of the sheet's width. Each copied part keeps the layer and properties of its
original. A single `U` undoes the whole nest.

## Re-optimizing sheets that are already nested: `OPENNESTREOPT`

Run `OPENNESTREOPT` to nest again the parts that are already on sheets, for example after you have
deleted, moved or added parts by hand, or to try another layout style or a longer time limit.

1. Select the sheet outlines. You can drag a window over all of them: an outline inside another selected
   outline is a part, so only the outermost outlines count as sheets. The command finds every object
   inside these sheets (parts, holes, engraving, names, text) by itself. Objects on the `OPENNEST-*` layers
   (FREE outlines and labels, and the `OPENNEST-TAGS` letters left by older versions) are not parts: the
   command deletes them, and draws a new FREE outline.
2. Optionally select extra parts to add, for example the ones in the `UNPLACED` column. Press Enter for
   none. If you include the `UNPLACED` label, it is removed.
3. Answer the usual prompts: spacing, margin, layout style, rotation, quality, holes, time limit and last
   sheet free space. There are no copy counts: each part is nested once and each selected outline is one
   sheet. The sheets are filled from left to right.

The new layout is compared with the current one. It counts as better if it leaves fewer parts unplaced, or
uses fewer sheets, or uses the same number of sheets with at least 1 % less load on the last one (more free
space). A better layout replaces the old one. Otherwise the command shows both and asks whether to use the
new one anyway; the default `No` leaves the sheets unchanged. The command reports how many sheets are now
empty; it does not delete their outlines. `Esc` works as in `OPENNEST`: the best layout found so far
replaces the old one, with no comparison. A single `U` undoes the whole command.

A closed outline inside a sheet is always taken as a part here, so keep-out areas are not supported in
`OPENNESTREOPT`.

## Notes

- Arcs and curves are converted to straight segments at most 2.5° apart before nesting. With spacing 0,
  a curved edge can overlap its neighbour by a hair's width, so use a small spacing for curved parts.
- Closed outlines that cross each other, such as a flower drawn as overlapping circles, are joined into one
  part. Its outline is their union, built with AutoCAD regions on temporary copies. If the union cannot
  be built, their convex hull is used instead.
- Circles are sent to the solver as 32-sided polygons drawn just outside the circle, so a nested circle
  never sticks out. A circular hole or a round sheet uses a polygon just inside instead.
- If the solver reaches the time limit before it has a layout without overlaps, nothing is placed and the
  command says so. Raise the time limit or choose `Fast`. The solver stops at most 10 seconds after the
  time limit.
- An entity is counted as part of whichever part's outline contains the centre of its bounding box.
  Entities outside every part outline are ignored, and the command tells you how many there were.
- If you select the sheet outline together with the parts, it is removed from the parts automatically.
- Temporary files are written to AutoCAD's `TEMPPREFIX` folder: `opennest_job.json`,
  `opennest_result.json` and `opennest_log.txt`. If a run fails, the command prints the solver's log.
- Parts are not named by the command. Give each part its name as text inside its outline, for example in a
  group with the outline: the text moves and turns with the part like any other object inside it. Text
  outside the outline is not part of it (see above).

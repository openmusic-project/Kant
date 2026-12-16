# Kant

By Carlos Agon

Port to OpenMusic 8 of the PatchWork library **KANT** (c) 1994 IRCAM, Representations Musicales.


KANT turns a sequence of durations into a rhythmic notation. The sequence is cut into
*archi-measures* (one tempo each), and the archi-measures into *measures*; the tempo and
the time signatures are deduced from the positions of the markers, then each measure is
quantified with `omquantify`.

## Installation

Copy the folder `Kant` into the folder of your OM libraries (or add it with
*Add Remote User Library*) and load it. Do not install it together with the older library
which is also named `Kant`: OM needs distinct names. `OMKant` is not concerned.

This library was first named `PWKant`. The patches made with it still work, with the former
names of the boxes and classes (see `sources/old-names.lisp`): load `Kant` before opening them.

| Former name | New name |
|---|---|
| `pw-kant` | `kant-quantify` |
| `set-pwkant` | `set-kant` |
| `pwkant-markers` | `kant-markers` |
| `pwkant-voice` | `kant-voice` |
| `pwkant-analysis` | `kant-analysis` |

## With boxes

    durations ---- kant-seq --+------------------------------ kant-quantify --> voice / poly
                              +-- kant-rests ---- archi ------/   /
                              +-- kant-peaks-max - markers ------/

| Box | |
|---|---|
| `kant-seq` | chord-seq (or multi-seq) from durations, pitches and velocities: the three inputs of the PatchWork module |
| `kant-peaks-max` `kant-peaks-min` `kant-chords` `kant-rests` `kant-standard` `kant-patterns` | the segmentation methods; the result is a list of markers, in ms |
| `kant-method` | any method by name, including your own ones |
| `kant-tempi` | the possible tempi of each archi-measure |
| `kant-measures` | aligned durations, measures and tempi, for `omquantify` |
| `kant-quantify` | the whole quantification |
| `kant-align` | aligns the attacks of different voices |
| `kant-profile` | BPF of the durations, pitches or velocities |

All the boxes accept a chord-seq, multi-seq, voice, poly, or a list of durations.
To combine several methods, append their markers.

## With the editor

Instead of the PatchWork editor, KANT is an analysis for the mode **Segmentation** of the
chord-seq and multi-seq editors.

1. Connect `set-kant` to a chord-seq box, or open any chord-seq, choose *Mode >
   Segmentation* and *Add New Analysis > KANT-ANALYSIS* in the contextual menu.
2. Place the archi-measures: ctrl+click (cmd+click on Mac), or the submenu *Archi-measures*.
3. Place the markers of the measures: ctrl+shift+click, or the submenu *Measures*. When
   some archi-measures are selected, the methods only apply to them.
4. `a` finds the tempo and the measures. `t` shows the list of the possible tempi, `i` the
   parameters. The results are in red, or in grey when something was changed afterwards.
5. In the patch, `kant-voice` gives the quantified voice (or poly), and `kant-markers`
   the markers.

Each method has its line of markers: `*` peaks max, `v` peaks min, `o` chords, `@` rests,
`+` standard, `#` patterns. The line of dots contains the markers which you choose: **as
soon as there is one, only the dots are used**; otherwise all the markers are used. Double
click on a marker to select its line, then `+` or `*` for the union or the intersection of
the selected markers with the dots. (The first dot which is added with the mouse copies the
markers which were used until then.)

`h` shows all the keys. The analysis is saved with the object.

## Your own segmentation methods

See `sources/users-kant.lisp`. A method receives a list of events and returns the indices
of those where a marker must be placed. It appears in the menus and in `kant-method`.

## Differences with PatchWork

- All times are in **milliseconds** (1/100 s in PatchWork).
- The dialog which asked for a tempo is replaced by the input `tempo`: nil takes the most
  precise candidate, a number takes the nearest one. `kant-tempi`, or `t` in the editor,
  shows the list.
- When there is no tempo between 40 and 300, PatchWork stopped with an error. Here a message
  is printed in the Listener and the given tempo (or 60) is used.
- A rest which is held over an archi-measure marker remains a rest; it became a note.
- An archi-measure marker placed on a chord between several voices could shift the measure
  markers by one event; this is corrected.
- In `_/8`, the measures are always counted with the tempo which is written.
- `kant-patterns`: `min-notes` is inclusive, and a pattern which matches nothing (such as
  `(< *)` repeated 0 times) gives no marker.
- With several voices, the pitch and the velocity of simultaneous events are the highest ones.
- The parameters `max/`, `forbid` and `precision`, which had their own dialogs for each measure,
  accept a list with one item for each measure (for `forbid`, a list of lists).
- The grace notes are kept if the version of OM has `omg-quantify`; otherwise `omquantify` is used.
- The quantified result is not drawn in the editor: use `kant-voice`.
- The experimental functions which no menu used are not ported (`find-peaks`, `transitions`,
  `smooth`, `fold`, `tolerant-gcd3`...).

## Files

    Kant.lisp                      loader
    sources/events.lisp            events, cutting into archi-measures  (kant-before)
    sources/measures.lisp          tolerant gcd, tempo, measures        (kant-before, kant)
    sources/segmentation.lisp      methods                              (segmentation, archi-method, list-method)
    sources/patterns.lisp          patterns                             (pattern-system)
    sources/quantify.lisp          OM objects, quantification           (kant)
    sources/boxes.lisp             boxes
    sources/analysis*.lisp         editor                               (C-kant, kant-editor, kant-menu, marcas)
    sources/users-kant.lisp        how to add a method                  (users-kant)
    sources/old-names.lisp         former names, for the patches made with PWKant
    examples/kant-example.lisp     the durations of ExKant.pw
    tests/tests.lisp               regression tests

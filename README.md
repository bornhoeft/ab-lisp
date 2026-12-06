# ab-lisp

<img src="logo.png" alt="ab-lisp" width="110" align="right">

**Common Lisp functions for algorithmic composition in PWGL and Opusmodus**

![Common Lisp](https://img.shields.io/badge/Common%20Lisp-ANSI-3a6ea5)
![PWGL](https://img.shields.io/badge/PWGL-library-8a2be2)
![Opusmodus](https://img.shields.io/badge/Opusmodus-workspace-2ea44f)
![Functions](https://img.shields.io/badge/functions-~180-orange)
![License: GPL v2](https://img.shields.io/badge/License-GPL%20v2-blue.svg)

A collection of Common Lisp functions written by Achim Bornhoeft. The
oldest date from 2009. They came out of composition and teaching work,
first as a library for [PWGL](http://www2.siba.fi/PWGL/), later also in
[Opusmodus](https://opusmodus.com). The collection covers list
processing, means and proportions, rounding and quantisation, pitch
classes, random processes and Brownian motion, breakpoint envelopes,
measure and duration conversions, and frequency/MIDI conversions.

Most functions are plain ANSI Common Lisp. Only the box and menu
definitions need PWGL.

---

## Contents

- [Features](#features)
- [Requirements](#requirements)
- [Installation](#installation)
- [Usage](#usage)
- [Repository structure](#repository-structure)
- [Functions by category](#functions-by-category)
- [PWGL boxes and menu](#pwgl-boxes-and-menu)
- [Tutorial](#tutorial)
- [Credits and third-party code](#credits-and-third-party-code)
- [License](#license)
- [Author](#author)

---

## Features

- **About 180 functions** in 8 source files, sorted by topic
- **Plain Common Lisp** in a package of its own (`ab-lisp`). The
  functions run in PWGL, in Opusmodus and in any other Common Lisp
  implementation
- **Examples in the source**: almost every definition is followed by
  commented example calls with their results
- **PWGL library** with an ASDF system definition, boxes, a user menu
  *ABLib* and tutorial pages for PWGL's help browser
- **Opusmodus workspace** (`ab-lisp.opmows`) for browsing and
  evaluating the sources

## Requirements

One of these:

- [PWGL](http://www2.siba.fi/PWGL/). The tutorial patches were saved
  with PWGL 1.0 beta RC 18 and RC 19.
- [Opusmodus](https://opusmodus.com)
- Any ANSI Common Lisp implementation, for example
  [SBCL](https://www.sbcl.org), Clozure CL or LispWorks

No other libraries are needed. A few functions are exceptions and are
marked in the tables below: `step-lst` and `rnd-list-to-sum` call
Opusmodus functions, and `insert-between` and `lensum` need helpers
from `lib/utilities2.lisp`.

## Installation

### PWGL

1. Clone the repository into PWGL's user library folder:

   ```bash
   cd ~/PWGL-User/User-library
   git clone https://github.com/bornhoeft/ab-lisp.git
   ```

2. Start PWGL and load the library with *File → Load Library…*. To
   load it at every start, tick it under *File → Autoload Libraries*.

3. The functions can now be used in Lisp code boxes and patches. The
   *ABLib* entry in the right-click menu of a patch offers the boxes
   by topic. The tutorial is in *Help → PWGL Help → Library
   Tutorials*.

PWGL loads the files listed in `ab-lisp.asd`. `spectral.lisp` is not
listed there yet, so load it by hand if you need it.

### Opusmodus and other Common Lisp implementations

`package.lisp`, `boxes.lisp` and `menus.lisp` contain PWGL-specific
code. Outside PWGL, define the package yourself and load the function
files:

```lisp
(defpackage :ab-lisp (:use :cl))

;; adjust the path to your clone of the repository
(defparameter *ab-lisp-dir*
  (merge-pathnames "ab-lisp/lisp/"
                   (user-homedir-pathname)))

(dolist (file '("envelopes" "lists" "math"
                "pitchclass" "quantisation"
                "random" "utilities" "spectral"))
  (load (merge-pathnames
         (make-pathname :name file :type "lisp")
         *ab-lisp-dir*)))
```

In Opusmodus you can save this code as a file in
`~/Opusmodus/Extensions`. Opusmodus then evaluates it at every start
(see the note in `opmo/load-package.rtfd`).

## Usage

The package `ab-lisp` exports no symbols. Either switch to the
package or write the package prefix `ab-lisp::`:

```lisp
(in-package :ab-lisp)

(divide-range 48 72 5)
;; => (48 54 60 66 72)

;; from another package, e.g. in an Opusmodus score:
(ab-lisp::shuffle '(c4 d4 e4 f4))
;; => (C4 F4 D4 E4), for example
```

More examples:

```lisp
;; quantise onsets to sixteenth notes
(quant-list '(0.27 0.61 1.12 1.49) 0.25)
;; => (0.25 0.5 1.0 1.5)

;; durations to onsets and back
(dx-x '(1/2 1/2 3/4 1/4))
;; => (0 1/2 1 7/4 2)
(x-dx '(0 1/2 1 7/4 2))
;; => (1/2 1/2 3/4 1/4)

;; read 5 points from a breakpoint envelope
(sample-env '(0 0 0.5 1 1 0) 5)
;; => (0.0 0.0 0.25 0.5 0.5 1.0 0.75 0.5 1.0 0.0)

;; golden section of 120 (larger part)
(gs 120 'major)
;; => 74.16408

;; frequency to MIDI, rounded to quarter tones
(hertz-to-midi 450 0.5)
;; => 69.5

;; Brownian motion, reflected between 5 and 15
(brownian-borders 12 '(1 40 -1 60 2 20) 10 5 15)
;; => (10 12 11 10 11 13 12 14 14 15 14 13), e.g.
```

The source files contain many more examples as comments below each
definition.

## Repository structure

```
ab-lisp/
├── ab-lisp.asd          ASDF system definition (PWGL library)
├── ab-lisp.opmows       Opusmodus workspace
├── lisp/
│   ├── package.lisp     package definition (imports PWGLdef)
│   ├── boxes.lisp       PWGL box definitions
│   ├── menus.lisp       PWGL user menu "ABLib"
│   ├── envelopes.lisp   breakpoint envelopes
│   ├── lists.lisp       list processing
│   ├── math.lisp        means, proportions, arithmetic
│   ├── pitchclass.lisp  pitch classes and chords
│   ├── quantisation.lisp  quantisation, rounding, measures
│   ├── random.lisp      random numbers and distributions
│   ├── spectral.lisp    frequency, MIDI, harmonics
│   └── utilities.lisp   conversions and helpers
├── lib/
│   ├── utilities2.lisp  AIMA utilities (not loaded by default)
│   └── shuffle-PWGL.lisp  seeded shuffle and sketches for PWGL
├── tutorial/            PWGL help pages and example patches
│   ├── Envelopes/
│   ├── Lists/
│   ├── Math/
│   ├── Random/
│   └── TODO/            drafts and material in progress
├── opmo/                Opusmodus workspace and loading note
├── logo.png
├── TODO.txt
├── LICENSE
└── README.md
```

## Functions by category

Arguments in *italics* below are optional or keyword arguments.

### Envelopes (`envelopes.lisp`)

| Function | Arguments | Description |
|---|---|---|
| `env-scale` | dur xylist *:scale* | Scales an x/y envelope: x values × `dur`, y values × `scale` |
| `sample-values` | start end samples | `samples` equally spaced values from `start` to `end` |
| `resample-x` | lst samples | Resamples a list of x values to `samples` equidistant values over the same range |
| `map-range` | a1 a2 b1 b2 s | Maps `s` linearly from the range a1…a2 to b1…b2 |
| `split-xy` | lst | Splits a flat x/y list into a list of x values and a list of y values |
| `sample-env` | env samples *:type* | Reads `samples` equidistant points from a breakpoint envelope with linear interpolation. `env` is a flat x/y list or a list of x values and y values. `:type :xy` or `:x-y` sets the output format |

```lisp
(sample-env '(0 1 1 3 2 2 3 4) 5 :type :x-y)
;; => ((0.0 0.75 1.5 2.25 3.0) (1.0 2.5 2.5 2.5 4.0))
```

### Lists (`lists.lisp`)

**Structure and length**

| Function | Arguments | Description |
|---|---|---|
| `flatten` | obj | Removes all nesting |
| `flat-once` | lis | Splices the first element into the list: `(append (car lis) (cdr lis))` |
| `flat-last-list` | lis | Removes surplus outer parentheses down to the last list level: `(((1 2) (3 4)))` → `((1 2) (3 4))` |
| `flat-length` | lis | Number of atoms in a nested list |
| `first-length` | lis | Length of the first sublist |
| `lengths` | ls | Length of a list, or the length of each sublist |
| `length-rest` | lis id | Number of elements from index `id` to the end |
| `sublist` | lis index int | `int` elements from `index` on, at most to the end of the list |
| `nestedp` | lists | `T` if the second element is a list |
| `sequencep`, `listsp` | x | `T` for a list or vector, or a sequence of sequences |
| `maybe-map` | function sequence *&rest more* | Maps `function` over the subsequences of a nested sequence, otherwise applies it to the sequence |
| `transpose-matrix`, `trans-mat` | list-of-lists | Transposes a matrix: `((a b c) (d e f))` → `((a d) (b e) (c f))` |

**Scaling and ranges**

| Function | Arguments | Description |
|---|---|---|
| `range` | lis min max | Rescales a list linearly to `min`…`max` |
| `scaling-max` | lis new-max | Scales proportionally so that the maximum becomes `new-max` |
| `scaling-sum` | lis new-sum | Scales proportionally so that the sum becomes `new-sum` |
| `scale-list` | lst scale-sum *:rounded* | Like `scaling-sum`, with optional rounding |
| `normalise-list` | lis | Scales so that the sum is 1 |
| `divide-range` | start end samples *:rounded* | `samples` equally spaced values from `start` to `end`, also descending |
| `step-lst` | start end steps *:round* | `steps` values from `start` to `end` (needs Opusmodus: `gen-transition`) |
| `trim-list-sum` | lst sum *:pos* | Pads a duration list with one more value so that the absolute sum fills `sum`. The value is negative (a rest) by default, positive with `:pos t` |
| `sum-zerop` | lis | `T` if the elements add up to 0 |

**Intervals and differences**

| Function | Arguments | Description |
|---|---|---|
| `x-dx` | ls | Intervals between successive values (also for a list of lists) |
| `dx-x` | ls *st* | Builds values from a start value and intervals, e.g. onsets from durations |
| `signum-reduce` | length | Adds up neighbouring values with the same sign: `(-1 -1 1 1 1 1 -1 -1)` → `(-2 4 -2)` |
| `intervals` | lis interv start | Index pairs of elements that lie `interv` apart |
| `interval-in-list` | lis interv *start* | All values whose distance from the value at `start` is a multiple of `interv` |

**Searching, counting and comparing**

| Function | Arguments | Description |
|---|---|---|
| `nth?` | e ls | Index of `e` in `ls` |
| `member?` | m lst | `T` or `NIL` instead of the tail returned by `member` |
| `members` | mlsts lsts | Tests whether all elements of each list in `mlsts` occur in each list of `lsts` |
| `members2` | mlsts lsts | Like `members`, returns the first elements of the matching lists |
| `count-all` | lst | Number of occurrences of each distinct element |
| `number-of-elements` | lis | Sorted pairs of element and number of occurrences: `((1 2) (2 1) (3 3))` |
| `how-many` | lst1 lst2 | How often each element of `lst1` occurs in `lst2` |
| `similarity` | lst1 lst2 | Sum of the counts of `how-many` |
| `identical-lists?` | lis1 lis2 | `T` if both lists are equal element by element |
| `different-lists?` | lis1 lis2 | `T` if at least one element differs |
| `opposite-lists?` | lis1 lis2 | `T` if no element is in the same position in both lists. `lis2` can be a list of lists |
| `all-equal-p` | list *:test* | `T` if all elements are equal (default test `equal`) |
| `median` | lis *:type* | Middle value. For an even length both middle values, or their mean with `:type 'virtual` |
| `half-minmax` | lis | Midpoint between minimum and maximum |
| `last-elt` | list | Last element |

**Reordering**

| Function | Arguments | Description |
|---|---|---|
| `left-rotate` | list | Moves the first element to the end |
| `right-rotate` | list | Moves the last element to the front |
| `list-permute` | lis permutation | Rotates a list by `permutation` positions, forwards or backwards |
| `permute-list` | lis *start permutations dir* | A series of rotations, forwards (`:fw`) or backwards (`:bw`) |
| `palindrome` | lis *:double* | Appends the reversed list, without (default) or with the repeated middle element |
| `modulo-reflect` | lis x | Element at index `x` when the list is read back and forth: `1 2 3 4 5 4 3 2 1 2 …` |
| `sort-lists` | lists *:sort-id* | Macro. Sorts a list of lists numerically by `first` or another accessor |
| `remove-sequent` | lis | Removes direct repetitions |
| `replace-nth` | n val lis | Replaces the element at position `n` with `val` |
| `shift-cut-lst` | lst shift numb | Shifts the list right by `shift` positions, fills with `numb` and keeps the length |
| `shift-ext-lst` | lst shift numb | Puts `shift` copies of `numb` in front of the list |
| `shift-replace-lst` | lst shift numb | Replaces the first `shift` elements with `numb` |
| `insert-between` | item list | Inserts `item` between all elements (needs `length=1` from `lib/utilities2.lisp`) |

**Grouping and generating**

| Function | Arguments | Description |
|---|---|---|
| `group-number` | num grp | Splits a number into groups of `grp`, plus the remainder: `(group-number 11 3)` → `(3 3 3 2)` |
| `group-list` | inlis grps | Splits a list into sublists of the lengths `grps` (a number or a list) |
| `pack` | lst | Collects successive equal elements in sublists |
| `expand-from-index` | lst *start first-dir* | Growing sublists from a start index (default: the middle), extended alternately to the right and left |
| `cycle` | lis rep *:abs* | Repeats a list `rep` times, or returns `rep` elements with `:abs t` |
| `make-element-list` | lis | Builds repetitions from element/count pairs: `(1 4 2 5)` → `(1 1 1 1 2 2 2 2 2)` |
| `fibonacci-sum` | n | The `n`-th Fibonacci number |
| `replace-in-list` | lis rep | `rep` successive versions of a list, each with one random position replaced by a random integer |
| `list-transform` | rep lis count | `rep` successive versions, each with `count` random replacements. `count` can be a list to choose from |

```lisp
(group-list '(1 2 3 4 5 6 7 8 9) '(2 3 4))
;; => ((1 2) (3 4 5) (6 7 8 9))

(expand-from-index '(1 2 3 4 5))
;; => ((3) (3 4) (2 3 4) (2 3 4 5) (1 2 3 4 5))
```

### Math (`math.lisp`)

**Means and deviation**

| Function | Arguments | Description |
|---|---|---|
| `average` | numbers | Arithmetic mean |
| `arithmetic-mean` | lis | Sum divided by N − 1 |
| `quadratic-mean` | lis | Root mean square |
| `harmonic-mean` | lis | Harmonic mean |
| `geometric-mean` | lis | Geometric mean |
| `hoelder-mean` | lis *p* | Hölder (power) mean with exponent `p`: 1 = arithmetic, 2 = quadratic, −1 = harmonic, 3 = cubic |
| `power-mean` | lis *type* | The same with a keyword: `:arithmetic`, `:quadric`, `:harmonic`, `:kubic` |
| `deviation` | number lis | Distance of `number` from the mean of `lis` |
| `mean-deviation` | lis | Root of the mean squared deviation from `arithmetic-mean` |

**Proportions**

| Function | Arguments | Description |
|---|---|---|
| `*golden-number*` | – | The golden ratio φ ≈ 1.618 |
| `gs` | s *part* | `s` × φ, or the larger (`'major`) or smaller (`'minor`) part of `s` |
| `golden-section` | s *p* | Like `gs`, also for a list of numbers |
| `percentage` | p h | `p` percent of `h`: `(percentage 10 80)` → 8 |
| `percentage?` | n h | `n` as a percentage of `h`: `(percentage? 20 80)` → 25 |
| `hundred-percent?` | n p | The whole, if `n` is `p` percent: `(hundred-percent? 20 10)` → 200 |

**Arithmetic and rounding**

| Function | Arguments | Description |
|---|---|---|
| `g+`, `g-`, `g*`, `g/` | val1 val2 | Arithmetic where each argument can be a number or a list |
| `diff` | val1 val2 | Absolute difference |
| `square` | x | x² |
| `root` | n x | `n`-th root of `x`: `(root 12 2)` → 1.0594631 (equal-tempered semitone) |
| `fac` | num | Factorial |
| `gauss` | num | Sum 1 + 2 + … + `num` |
| `int-div` | num | All divisors of `num` |
| `gcd2`, `gcd-lst` | a b / lst | Greatest common divisor of two numbers or of a list |
| `lcm2`, `lcm-lst` | &rest args / lst | Least common multiple of numbers or of a list |
| `cartesian-product` | lists | Cartesian product of lists |
| `decimals` | number | Fractional part of a number |
| `residual` | number divisor | Remainder of an integer division |
| `round-off` | number precision | Rounds to the nearest multiple of `precision` |
| `round-even` | val | Rounds to the nearest even number |
| `round-ord` | val | Rounds .5 upwards (Common Lisp's `round` rounds to even) |

### Pitch classes (`pitchclass.lisp`)

| Function | Arguments | Description |
|---|---|---|
| `pc?` | keys | Pitch classes (0–11) of MIDI key numbers |
| `oct?` | keys | Octave index of MIDI key numbers (`floor` of key / 12; 60 → 5) |
| `same-pitchclass-chord` | keys pc | All keys of the pitch class(es) `pc`, sorted in one list |
| `same-pitchclass` | keys pc | The same, one sorted list per pitch class (PWGL box `same-pc`) |
| `pc-instances` | lis | All inversions of a chord, starting in the octave from middle C |
| `pc-simple-mult` | lis1 lis2 | Chord multiplication: builds the interval structure of each chord on the notes of the other chord, in the octave from middle C |

```lisp
(same-pitchclass '(45 78 67 89 34 56 90 60 101) '(5 6))
;; => ((89 101) (78 90))

(pc-instances '(60 64 67))
;; => ((60 64 67) (64 67 72) (67 72 76))
```

### Quantisation and measures (`quantisation.lisp`)

| Function | Arguments | Description |
|---|---|---|
| `quant` | num steps | Rounds to the nearest multiple of `steps`. With a list of steps, the closest result wins |
| `quant-list` | lis steps | `quant` for a list |
| `quant-up` | num step | Rounds up to a multiple of `step` |
| `quant-down` | num step | Rounds down to a multiple of `step` |
| `raster` | lis quant-lis | Snaps each value to the nearest value of a grid list |
| `which-quant` | num steps | Which step of a list gives the closest quantisation |
| `round-up` | val | Next integer ≥ `val` |
| `round-down` | val | Next integer ≤ `val` |
| `round-to` | val nextval | Rounds `val`, then moves `nextval` − 1 further in the direction of rounding: `(round-to 2.7 2)` → 4 |
| `next-measure` | time quarters | Start of the next measure, with `quarters` quarter notes per measure |
| `prev-measure` | time quarters | Start of the previous measure |
| `closest-measure` | time quarters | Start of the closest measure |
| `index-no` | val lis | Index of `val` in `lis` |

```lisp
(quant 5.231 '(0.5 0.2 0.25))
;; => 5.25

(next-measure 19.2 4)  ;; => 20
(prev-measure 19.2 3)  ;; => 18
```

### Random (`random.lisp`)

**Random numbers**

| Function | Arguments | Description |
|---|---|---|
| `rand` | low high *digits* | Random number between `low` and `high`, both included. Integers for integer limits, otherwise decimals with `digits` places (default 6) |
| `center-random` | num | Random integer from −`num` to `num` |
| `negative-random` | num | Random integer from −`num` to −1 |
| `sign-random` | num | `num` with a random sign |
| `split-random` | num sort | Splits `num` randomly into two parts. `sort` 0 puts the smaller part first, 1 the larger |
| `choice` | val1 val2 perc | `val1` with a probability of `perc` percent, otherwise `val2` |
| `norep-random` | rep low high | `rep` random integers without direct repetitions |
| `norep-nth-random` | rep lis | `rep` random elements of a list without direct repetitions |
| `random-sum1` | lst-sum low high | Random integers until `lst-sum` is reached. The last value is cut to fit |
| `random-sum2` | lst-sum lis | Random combination of elements of `lis` with the sum `lst-sum` |
| `list-to-sum` | nval sum | Non-decreasing list of `nval` positive integers with the sum `sum` |
| `rnd-list-to-sum` | nval sum *:seed* | The same in random order (needs Opusmodus: `rnd-order`) |

**Filtered random and distributions**

| Function | Arguments | Description |
|---|---|---|
| `lowpass-random` | n | Linear distribution towards 0 (minimum of two random numbers) |
| `lowpass-random-q` | n q | The same with an adjustable filter: minimum of `q` random numbers |
| `highpass-random` | n | Linear distribution towards `n` (maximum of two random numbers) |
| `highpass-random-q` | n q | Maximum of `q` random numbers |
| `uniform` | – | Uniform distribution 0…1 |
| `linear` | – | Linear distribution, more low values |
| `triangular` | – | Triangular distribution around 0.5 |
| `exponential` | delta | Exponential distribution |
| `biexp` | delta | Bilateral exponential distribution |
| `gaussian` | sigma mu *n* | Approximate normal distribution (sum of `n` uniform values) |
| `brown-noise` | num-samples *:step* | Vector of brown noise samples (−1…1) |

**Lists and selection**

| Function | Arguments | Description |
|---|---|---|
| `shuffle` | lis *rep* *:total* | Random order. `rep` concatenates several permutations, `:total t` makes `rep` the total number of elements |
| `nshuffle` | sequence | Destructive Fisher–Yates (Knuth) shuffle |
| `unique` | lis *n* | `n` different elements in random order |
| `random-element` | list | One random element |
| `weighted-random` | n weight-list | `n` random elements, weighted by element/weight pairs: `'(1 10 2 20 3 70)` |
| `sample-with-replacement` | n population | `n` random elements, repetitions allowed |
| `sample-without-replacement` | n population | `n` random elements in their original order, no repetitions |

**Brownian motion**

| Function | Arguments | Description |
|---|---|---|
| `brownian-single-step` | n stp weight start | Random walk with steps of ±`stp`. `weight` is the probability of an upward step in percent |
| `brownian` | n weight-list start | Random walk with steps chosen from step/weight pairs |
| `brownian-borders` | n weight-list start low high | The same, reflected at `low` and `high` |

```lisp
(weighted-random 10 '(1 10 2 20 3 70))
;; => (3 3 3 2 3 2 3 3 3 3), for example

(norep-random 10 0 3)
;; => (2 1 2 3 1 3 2 3 2 0), for example
```

### Spectral (`spectral.lisp`)

| Function | Arguments | Description |
|---|---|---|
| `midi-to-hertz` | midi | MIDI note number (also fractional) to frequency |
| `hertz-to-midi` | hertz *precision* | Frequency to MIDI, rounded to `precision`: 1 = semitones, 0.5 = quarter tones, 1/3 = sixth tones |
| `hz2msec` | freq | Period of a frequency in ms |
| `harmonic-delay` | fundamental partials *scale* | Periods in ms of the first `partials` harmonics, times `scale` |
| `subharmonic-delay` | fundamental partials *scale* | Multiples of `fundamental` / `scale` |
| `spec-intrvl` | fund start-harm harms harm-intrvl *numb-harm?* | Selects harmonics of `fund` from `start-harm` on, stepping through a cycle of harmonic intervals (work in progress) |

```lisp
(spec-intrvl 10 3 10 '(1 1 9))
;; => (30 40 50 140 150 160 250 260 270 360)
```

### Utilities (`utilities.lisp`)

| Function | Arguments | Description |
|---|---|---|
| `midi-to-integer` | midis | MIDI notes to numbers relative to middle C (60 → 0) |
| `integer-to-midi` | integers | Numbers relative to middle C to MIDI notes |
| `semi-to-srate` | semitones | Transposition in semitones to a playback-speed factor (12 → 2.0) |
| `measure-to-quarter` | durs | Durations in whole-note units to quarter-note units (1/4 → 1) |
| `quarter-to-measure` | durs | Quarter-note units to whole-note units |
| `sec-to-min` | seconds | Seconds as a string: `"16 min 39 sec"` |
| `wavelength` | freq | Wavelength in cm (speed of sound 343 m/s) |
| `half` | val1 val2 | Midpoint between two values |
| `half-list` | lis *:type* | Middle element, or the two middle elements of an even list (`:type 'left` / `'right` picks one) |
| `between?` | x y z | `T` if `x` lies between `y` and `z` |
| `iota` | n *start-at* | `n` consecutive integers |
| `switch-pos-neg` | rep *start* | Alternating 1 and −1 |
| `rev-switch` | val | Swaps 0 and 1 |
| `up-down-counter` | reps range | Counts up and down between 0 and `range`: `(0 1 2 3 4 3 2 1 0 1 …)` |
| `indexes` | val lis *:type* | All indexes of `val`, or only the first (`:start`) or last (`:end`) |
| `index-no` | val lis | Index of the first occurrence of `val` |
| `primep` | n | `T` for a prime number |
| `ulam-spiral` | n | Prints an Ulam spiral of primes of size `n` × `n` |
| `lensum` | lst | Sum and length of a list (needs `sum` from `lib/utilities2.lisp`) |

## PWGL boxes and menu

`boxes.lisp` defines PWGL boxes for some functions:

| Box | Calls | Description |
|---|---|---|
| `quantize` | `quant` | Rounds a value to the nearest multiple of a step or a list of steps |
| `quantize-list` | `quant-list` | The same for a list |
| `same-pc` | `same-pitchclass` | Keys of one or more pitch classes |
| `list-intervals` | `interval-in-list` | Values at an interval from a start position |
| `flat-last` | `flat-last-list` | Removes surplus outer parentheses |

`fn1` to `fn7` are examples of PWGL box definitions with value inputs,
buttons, menus and hierarchical menus. They come from PWGL's library
template.

`menus.lisp` adds the user menu **ABLib** with these submenus:

| Submenu | Entries |
|---|---|
| Envelopes | `env-scale`, `sample-values`, `resample-x`, `split-xy`, `sample-env` |
| Lists | `flat-last`, `list-intervals` |
| Math → Average | `average`, `mean-deviation`, `arithmetic-mean`, `harmonic-mean`, `hoelder-mean`, `power-mean` |
| Pitchclass | `pc?`, `oct?`, `same-pitchclass-chord`, `same-pc`, `pc-instances`, `pc-simple-mult` |
| Quantisation | `index-no`, `quantize`, `quantize-list`, `quant-up`, `quant-down`, `which-quant`, `round-up`, `round-down`, `round-to`, `prev-measure`, `next-measure`, `closest-measure` |
| Random | `rand` |
| Utilities | `switch-pos-neg`, `rev-switch`, `between?`, `iota`, `half`, `median`, `semi-to-srate`, `sec-to-min`, `midi-to-integer`, `integer-to-midi`, `measure-to-quarter`, `quarter-to-measure`, `index-no` |

## Tutorial

The folder `tutorial/` holds the pages that PWGL shows in its help
browser: a title page, an info page with the library's metadata and
an introduction. The example patches are sorted by topic:

| Patch | Content |
|---|---|
| `Envelopes/sample-env.pwgl` | Sampling a breakpoint envelope drawn in a 2D editor |
| `Lists/reflect.pwgl` | Folding random values into a range by reflection at its borders, shown in a 2D editor |
| `Math/01-golden-section.pwgl` | Golden number and golden section (larger and smaller part) |
| `Math/02-percentage.pwgl` | `percentage`, `percentage?` and `hundred-percent?` |
| `Math/reciproc.pwgl` | Reciprocal values of a list |
| `Random/01-weighted-random.pwgl` | Weighted random with a graphic display of the result |
| `Random/02-weighted-tendency.pwgl` | Weighted random with weights interpolated over time |

`tutorial/TODO/` contains drafts that are not yet part of the
tutorial, among them sieves, tendency masks, a time grid (*Zeitnetz*), a Pascal
triangle, fractional rhythms, parallel constraint processes and
examples for the PWGL constraint system.

## Credits and third-party code

This repository includes code by other authors or code based on
their work. Their copyrights, and their licences where stated, still
apply.

| Code | Author / source |
|---|---|
| `flatten`, `nshuffle`, `gcd2` | [Rosetta Code](https://rosettacode.org) |
| `lowpass-random`, `highpass-random` | After code by Heinrich Taube |
| `uniform`, `linear`, `triangular`, `exponential`, `biexp`, `gaussian` | Example code `probability.lisp` from the CCRMA course Music 220b, Stanford University |
| `midi-to-hertz` | After subsynth.sourceforge.net |
| `hertz-to-midi` | After musicdsp.org |
| `average`, `round-off`, `between?`, `iota`, `left-rotate`, `right-rotate`, `transpose-matrix`, `insert-between`, `last-elt`, `random-element`, `sample-with-replacement`, `sample-without-replacement` | Based on the utilities of the Lisp code for *Artificial Intelligence: A Modern Approach* (Stuart Russell and Peter Norvig) |
| `lib/utilities2.lisp` | `utilities/utilities.lisp` from the [AIMA Lisp code](https://aima.cs.berkeley.edu/lisp/) |
| `fn1`–`fn7` in `boxes.lisp`, tutorial introduction | PWGL's library template *MyLib* |

## License

Achim Bornhoeft's own work is released under the
[GNU General Public License v2.0](LICENSE). Third-party code keeps
its original licence (see
[Credits](#credits-and-third-party-code)).

## Author

**Achim Bornhoeft**, composer
[bornhoeft.org](https://bornhoeft.org)

See also [ab-pd](https://github.com/bornhoeft/ab-pd), a collection of
abstractions for Pure Data.

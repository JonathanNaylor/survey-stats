# survey-stats

A small OCaml library for planning and checking questionnaire surveys. It has no dependencies beyond OCaml 4.08 and dune.

## Planning a sample

```ocaml
open Survey_stats

(* 95% confidence, plus or minus 5 points, population of 1,000 *)
let n = Sample.for_proportion ~population:1000 ~margin:0.05 ()   (* 278 *)

(* people to invite if about 30% reply *)
let invited = Sample.invitations ~response_rate:0.3 n            (* 927 *)
```

`Sample.for_mean` does the same for an average, and `Sample.margin_of_error` gives the precision of a sample you already have. These formulas assume simple random sampling. A large convenience sample is not made representative by its size.

## Checking a scale

```ocaml
(* one row per respondent, one column per item *)
let alpha = Reliability.alpha scores
let items = Reliability.items scores
```

`Reliability.items` returns each item's mean, standard deviation, corrected item-total correlation and alpha if deleted. Reverse-score negatively worded items first with `Reliability.reverse`, and remove incomplete rows.

## Tests

`dune runtest`. Reference values were calculated separately with NumPy.

## Author

Jonathan Naylor, [The Academic Papers UK](https://www.theacademicpapers.co.uk/). MIT licence.

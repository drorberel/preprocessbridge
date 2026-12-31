# preprocessbridge <img src="man/figures/logo_hexes.png" align="right" height="200" alt="preprocessbridge logo" />

This project compares two R machine learning ecosystems, **mlr3** and **tidymodels**, using the same task: classifying penguins from the `palmerpenguins` data as Adelie or non-Adelie with a `ranger` random forest.


## Challenge

The strength of each framework is its composable, chained pre-processing: mlr3 builds graphs of `PipeOp`s, and tidymodels chains `recipes` steps. A practical question follows: what if we want to mix and match steps across both frameworks, using a step that exists in only one of them? For example, can an mlr3 graph include a `recipes` step such as `step_zv()` or `step_normalize()`, and can a tidymodels recipe use an mlr3 `PipeOp` that has no recipes equivalent? This project tests whether a thin wrapper can make steps from one framework usable inside the other, while keeping training and prediction leakage-free.

## Goal

Build the same pipeline in both frameworks as a baseline, then check that a `recipes` step wrapped as a `PipeOp` behaves like its native counterpart and fits only on training rows.

## Scope
- [1_Introduction.html](https://drorberel.github.io/preprocessbridge/1_Introduction.html)
A side-by-side pipeline in mlr3 and tidymodels, with the same one-hot encoding, zero-variance removal, normalization, and random forest, followed by a summary table.

- [2_POC_simple_utility_functions.html](https://drorberel.github.io/preprocessbridge/2_POC_simple_utility_functions.html)
A proof of concept that wraps `recipes::step_*()` functions as `mlr3pipelines` `PipeOp`s, so they can be chained with native mlr3 operators in a `GraphLearner`.

Both documents use the same train/test split and 5-fold stratified cross-validation on the training rows. Rendered output is in the matching `.html` files.

## Next steps
Generalize the proof-of-concept utility functions so they work with any `recipes` step, not just the ones tested here. Turn them into stand-alone functions with full Roxygen documentation, unit tests, and tutorials.

## Call for collaborators
If you find this challenge useful, or want to help build it out, feel free to reach out at dror.berel@gmail.com.




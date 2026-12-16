# CLAUDE.md: lastML260

Four `learnr` modules closing BST 260 (2026), a live presentation with optional
self-compute. See `README.md` for the measured numbers and the prep commands;
this file is about how to work on the package.

## Layout

- `R/helpers.R`: `lml_data()`, `show_digit()`, `xo()`, `run_module()`
- `R/diagrams.R`: the `dg_*()` figures for module 1. Base graphics only.
  Shared visual language: grey = data given, orange = parameters chosen,
  blue = predictions produced. Keep it.
- `R/esm.R`: `esm_run()` (subprocess), `hf_model_dir()`, `st_header()`, `st_tensor()`
- `inst/python/esm_score.py`: the scorer, copied from `../esm_score.py`
- `inst/scripts/prep_*.R`: write `inst/extdata/*.rds`; reinstall afterwards
- `inst/tutorials/{moving-data,mnist-forest,cnn-vs-forest,esm2-plumbing}/`
  in presentation order; the modules cross-reference each other by number,
  so renumbering means grepping for "module N".

Scripts and tutorials use the *installed* package, so `R CMD INSTALL .` after
every edit.

## Hard-won facts

- **Never load torch in the R process.** On macOS a second OpenMP runtime
  aborts R. `esm_run()` shells out; do not use `KMP_DUPLICATE_LIB_OK`.
- `esm_run()` returns **already-simplified** structures: logprobs with n items
  gives an n x 20 matrix, embed an n x 320 matrix, scan with one item a
  1 x L x 20 array. Do **not** `matrix(unlist(x), byrow = TRUE)` on these:
  `unlist()` reads column-major and the refill scrambles every value. This bug
  silently produced plausible-looking garbage (mean logP(ref) -3.36 instead of
  -2.78) and an AUC of 0.505. Check against a direct Python run when in doubt.
- The EBI Proteins API returns some SERPINA1 features with positions in
  another numbering (up to 1136, past the 418-residue precursor). Filter on
  `pos <= length(seq) & ref == seq[pos]`.
- `transformers` 5.27 works with `esm_score.py` as written; no pin needed.
- 650M ESM-2 has only its `config.json` in the cache, not its weights. Module 3
  uses it for the config comparison and the arithmetic only.
- The GPU/CPU runs of the CNN are independent (different RNG per device), so
  their accuracies differ by about two points. Do not read that as a device
  effect.
- Chinese glyphs in plot titles fail without a suitable font; title with
  `px$meta$value` instead.
- Greek theta in the module 1 diagrams renders correctly on the `png` device,
  which is what learnr uses, but produces "conversion failure ... mbcsToSbcs"
  warnings and tofu on `pdf()`. Harmless for the tutorials; do not knit those
  figures to PDF.
- Module 1 fits its `ctree` live in the setup chunk (~0.4 s) rather than
  precomputing it, so the inline numbers in the text are never stale. Every
  figure caption that describes WHERE something is was checked against the
  rendered image: an earlier draft confidently placed the tree's pixels in
  the 8's upper loop when they are in the lower one.

## The teaching line

The 8M ESM-2 scores SERPINA1 variants at **AUC 0.60** and calls PiZ (E366K)
neutral, while its embeddings separate five protein families perfectly. Module 3
keeps that result and makes it the lesson about scale. It was verified, not
assumed: masked top-1 recovery is 15.6% against 5% chance, and the saved
log-probabilities match a direct Python run.

## Conventions (same as learnMNIST)

- `learnr::tutorial`, `runtime: shiny_prerendered`, no torch inside a tutorial.
- `tutorial_options(exercise.diagnostics = FALSE)` in setup.
- Every object an exercise uses is defined in that exercise or listed in the
  "Helpers made for you" table. Exercises share no state.
- Fill-in exercises: the value the student computes appears as a bare name with
  `# TO DO: assign a value here` above it, never a dangling `x <-`. The
  `-solution` chunk uses the same names.
- Preallocate and fill by index. PCA, never UMAP.

## Checking

Rendering does not run exercise code. To execute every exercise against the
setup chunk, and separately every solution, use the two scripts kept in the
session scratchpad pattern:

```sh
Rscript check_ex.R  inst/tutorials/<m>/<m>.Rmd   # expect errors ONLY on the TO DO blanks
Rscript check_sol.R inst/tutorials/<m>/<m>.Rmd   # all must print a value
```

Current state: 65 exercises, 4 intentional blanks, all solutions verified.

## Not done

- No `man/`, no roxygen, no tests. `NAMESPACE` is hand-written.
- The `run_module()` tutorials have not been launched interactively in a
  browser, only rendered and exercise-checked.

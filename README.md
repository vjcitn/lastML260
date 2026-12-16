# lastML260

Four `learnr` modules for a closing session of BST 260 (2026). A ladder of
model sizes, from ten k-means centroids to a protein language model, asking
at each rung what the computation buys.

```r
R CMD INSTALL .
Sys.setenv(ESM_PYTHON = "../esm-env/bin/python")   # module 4 only
lastML260::run_module("moving-data")
lastML260::run_module("mnist-forest")
lastML260::run_module("cnn-vs-forest")
lastML260::run_module("esm2-plumbing")
```

## What a student needs installed

Four packages, and nothing else. `jsonlite` arrives with `lastML260` itself.

```r
install.packages(c("learnr", "dslabs", "ranger", "partykit"))
```

| package | modules | what it is for |
|---------|---------|----------------|
| `learnr` | all | runs the tutorials |
| `dslabs` | 1, 2 | `read_mnist()`, called in both setup chunks |
| `ranger` | 2, 3 | the forests |
| `partykit` | 1 | the `ctree` |

Run `dslabs::read_mnist()` once at the console first. It downloads MNIST,
and because modules 1 and 2 call it in their setup chunks, an uncached
machine sits at a blank page for a minute or two before the tutorial
appears, with nothing on screen to say why.

The rest of `Suggests` — `irlba`, `mclust`, `jpeg`, `learnMNIST` — is for
the `inst/scripts/prep_*.R` rebuilds only, along with `torch` and `coro`,
which are not declared at all. No tutorial loads any of them: the PCA that
module 2 attributes to `irlba::prcomp_irlba()` and the CNN that module 3
attributes to `learnMNIST::run_chm()` were both precomputed into
`inst/extdata`. Students should not be asked to install `torch`.

## The modules

| module | minutes | content |
|--------|---------|---------|
| `moving-data` | 15 | Diagrams, not results. How a forest, a CNN and a transformer each build a classifier and choose its parameters. A real depth-3 `ctree` on 3-vs-8, the four kinds of subsetting in a forest, weight sharing and receptive fields, attention and Q/K/V, and search-vs-gradient. |
| `mnist-forest` | 20 | Pixel SDs, PCA, k-means, then a random forest on MNIST: 97.2% on the pixels, 95.7% on 50 PCs. What a forest stores. |
| `cnn-vs-forest` | 20 | The 95,055-parameter CNN of `learnMNIST::run_chm()` against a forest on the same writer split. Parameters vs multiplications, CPU vs GPU, and why a forest on the CNN's embedding reaches 96% where a forest on pixels reaches 56%. |
| `esm2-plumbing` | 25 | ESM-2 8M: masked residues, a scan, embeddings. Then the Hugging Face cache, `config.json`, the vocabulary, and `model.safetensors` read with `readBin()`. |

Module 1 is the conceptual frame the other three instantiate; it is the one
to cut or compress if the session has to fit in 60-70 minutes.

## Numbers the session is built on

All measured on an Apple M4, 10 cores, December 2026.

- MNIST forest, 500 trees on 522 pixels: 22.8 s to fit, 97.2% test, 4.76M
  tree nodes, 152 MB.
- Chinese numerals, unseen writers: forest on 64x64 pixels 56.2%, forest on
  32x32 56.6-65.9%, CNN 93.0% (GPU run) or 95.2% (CPU run), forest on the
  CNN's 128-d embedding 96.1%, nearest centroid on it 85.6%.
- CNN: 95,055 parameters, 38.9M multiply-accumulates per image, about 18
  TFLOP for the whole 15-epoch run; 7.7 s per epoch on `mps`, 18.6 s on the
  CPU.
- ESM-2 8M: 7,841,868 numbers in 114 tensors, 31.4 MB. Masked top-1 recovery
  15.6% on SERPINA1 (chance 5%), pseudo-perplexity 15.
- Depth-3 `ctree` on 3-vs-8, 1500 training images: 7 pixels, 93.9% on the
  1984 test images. The root threshold is 0, so the first question is only
  "is there ink at pixel 488?", and that alone gets 87.7%. All 7 pixels lie
  in rows 17-19, columns 6-15. Fit live in the tutorial, ~0.4 s.
- SERPINA1 variants (EBI Proteins API): 50 pathogenic, 93 benign, 67 VUS.
  **AUC of the masked-marginal score: 0.60.** The 8M model is too small for
  variant effect prediction, and module 3 makes that the lesson rather than
  hiding it. Its embeddings, by contrast, separate five protein families
  perfectly.

## Precomputing

The tutorials read `.rds` files from `inst/extdata`. To rebuild them, run
from the package source directory and reinstall afterwards:

```sh
Rscript inst/scripts/prep_mnist_rf.R                  # ~70 s
Rscript inst/scripts/prep_cn_cnn.R mps                # ~2 min, writes cn_pixels.rds too
Rscript inst/scripts/prep_cn_cnn.R cpu                # ~5 min, timings only
Rscript inst/scripts/prep_cn_rf.R                     # ~20 s, needs cn_cnn_mps.rds
ESM_PYTHON=../esm-env/bin/python Rscript inst/scripts/prep_esm.R   # ~30 s + network
```

`prep_cn_cnn.R` needs `learnMNIST` installed (for `unpack_imgs()`), and
`prep_esm.R` needs UniProt, the EBI Proteins API and the ESM-2 weights in
the Hugging Face cache.

## Conventions

Follows `learnMNIST`: `learnr::tutorial` output, no torch in a tutorial,
preallocate and fill by index, PCA rather than UMAP, and fill-in exercises
that stop at a bare name with a `# TO DO` above it.

# Precompute the ESM-2 results read by the esm2-plumbing tutorial.
# Needs network access (UniProt and the EBI Proteins API) and a Python with
# torch and transformers; the ESM-2 weights must already be in the Hugging
# Face cache. Run from the package source directory:
#   ESM_PYTHON=../esm-env/bin/python Rscript inst/scripts/prep_esm.R
# Writes inst/extdata/esm_demo.rds.

library(lastML260)
stopifnot(nzchar(Sys.getenv("ESM_PYTHON")))
MODEL <- "facebook/esm2_t6_8M_UR50D"
AAS <- strsplit("ACDEFGHIKLMNPQRSTVWY", "")[[1]]

get_fasta <- function(acc) {
  txt <- readLines(sprintf("https://rest.uniprot.org/uniprotkb/%s.fasta", acc), warn = FALSE)
  paste(txt[-1], collapse = "")
}

# ---- SERPINA1 and its annotated missense variants ---------------------------
serpina1 <- get_fasta("P01009")
v <- jsonlite::fromJSON(
  "https://www.ebi.ac.uk/proteins/api/variation/P01009", simplifyVector = FALSE)$features
keep <- vapply(v, function(f) {
  !is.null(f$clinicalSignificances) && identical(f$consequenceType, "missense") &&
    !is.null(f$wildType) && !is.null(f$alternativeSequence) &&
    nchar(f$alternativeSequence) == 1 && f$alternativeSequence %in% AAS &&
    f$wildType %in% AAS && f$begin == f$end
}, logical(1))
v <- v[keep]
N <- length(v)
var <- data.frame(pos = vector("integer", N), ref = vector("character", N),
                  alt = vector("character", N), sig = vector("character", N))
for (i in seq_len(N)) {
  f <- v[[i]]
  var$pos[i] <- as.integer(f$begin)
  var$ref[i] <- f$wildType
  var$alt[i] <- f$alternativeSequence
  var$sig[i] <- f$clinicalSignificances[[1]]$type
}
var <- var[!duplicated(var[, c("pos", "ref", "alt")]), ]
# Some features carry positions from another numbering (up to 1136, beyond the
# 418 residues of the precursor). Keep only variants that fall inside the
# sequence and whose wild type is the residue actually there.
seq_aa <- strsplit(serpina1, "")[[1]]
ok <- var$pos <= length(seq_aa) & var$ref == seq_aa[var$pos]
cat(sum(!ok), "of", nrow(var), "variants dropped: position outside the sequence",
    "or wild type not matching\n")
var <- var[ok, ]
var$class <- c("Pathogenic" = "pathogenic", "Likely pathogenic" = "pathogenic",
               "Benign" = "benign", "Likely benign" = "benign",
               "Variant of uncertain significance" = "VUS")[var$sig]
cat(nrow(var), "missense variants:", paste(names(table(var$class)), table(var$class),
                                           collapse = ", "), "\n")

# ---- masked scoring at every variant position -------------------------------
# One ESM-2 call per distinct position; the 20 log-probabilities it returns
# cover every alternative at that position.
pos <- sort(unique(var$pos))
t_score <- system.time(
  lp <- esm_run("logprobs", lapply(pos, function(p) list(seq = serpina1, pos = p)),
                model = MODEL))
# esm_run() already simplifies a list of equal-length vectors to a matrix,
# one row per item. Only name it; do not reshape (unlist() would read it
# column by column and byrow = TRUE would then scramble it).
stopifnot(is.matrix(lp), nrow(lp) == length(pos), ncol(lp) == 20)
dimnames(lp) <- list(pos, AAS)
var$score <- lp[cbind(as.character(var$pos), var$alt)] -
             lp[cbind(as.character(var$pos), var$ref)]
cat(sprintf("%d positions scored in %.1f s\n", length(pos), t_score["elapsed"]))

# PiZ (E366K) and PiS (E288V), in UniProt precursor numbering
pi_z <- list(pos = 366, ref = "E", alt = "K", lp = lp["366", ])
pi_s <- list(pos = 288, ref = "E", alt = "V", lp = lp["288", ])

# ---- a whole-protein scan of a short protein --------------------------------
# Insulin (P01308), 110 residues: 110 masked positions, one call each.
ins <- get_fasta("P01308")
t_scan <- system.time(scan_raw <- esm_run("scan", list(list(seq = ins)), model = MODEL))
# With one item, esm_run() simplifies the scan to a 1 x L x 20 array.
stopifnot(length(dim(scan_raw)) == 3, dim(scan_raw)[2] == nchar(ins))
scan <- scan_raw[1, , ]
stopifnot(is.matrix(scan), nrow(scan) == nchar(ins), ncol(scan) == 20)
dimnames(scan) <- list(strsplit(ins, "")[[1]], AAS)
cat(sprintf("scan of %d residues in %.1f s\n", nchar(ins), t_scan["elapsed"]))

# ---- embeddings of several protein families ---------------------------------
fam <- rbind(
  data.frame(family = "globin", acc = c("P68871", "P69905", "P02144", "P02100", "P09105", "P02008")),
  data.frame(family = "serpin", acc = c("P01009", "P01011", "P01008", "P05121", "P05154", "P29622")),
  data.frame(family = "histone", acc = c("P68431", "P62805", "P0C0S8", "Q71DI3", "P62807", "P84243")),
  data.frame(family = "kinase", acc = c("P00519", "P06213", "P11362", "P00533", "P04049", "P28482")),
  data.frame(family = "immunoglobulin V", acc = c("P01834", "P0DOY2", "P01742", "P01743", "P01762", "P01767"))
)
fam$seq <- vapply(fam$acc, get_fasta, character(1), USE.NAMES = FALSE)
fam$len <- nchar(fam$seq)
t_emb <- system.time(
  em <- esm_run("embed", lapply(fam$seq, function(s) list(seq = s)), model = MODEL))
stopifnot(is.matrix(em), nrow(em) == nrow(fam))
emb <- em
cat(sprintf("%d embeddings of dimension %d in %.1f s\n", nrow(emb), ncol(emb), t_emb["elapsed"]))

saveRDS(list(
  model = MODEL, aas = AAS,
  serpina1 = serpina1, var = var, lp = lp, pi_z = pi_z, pi_s = pi_s,
  score_seconds = unname(t_score["elapsed"]), n_positions = length(pos),
  insulin = ins, scan = scan, scan_seconds = unname(t_scan["elapsed"]),
  fam = fam, emb = emb, emb_seconds = unname(t_emb["elapsed"]),
  machine = list(cores = parallel::detectCores(), date = Sys.Date())
), "inst/extdata/esm_demo.rds")

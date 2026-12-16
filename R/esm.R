# ESM-2 access. Torch never runs in the R process (on macOS a second OpenMP
# runtime aborts R), so scoring is done by inst/python/esm_score.py in a
# separate Python process, with JSON in and JSON out.

#' Score protein sequences with ESM-2 in a separate Python process
#'
#' @param mode "logprobs", "scan" or "embed"
#' @param items list of lists: `list(seq = , pos = )` for logprobs,
#'   `list(seq = )` otherwise
#' @param model Hugging Face model id
#' @param python path to a Python with torch and transformers; defaults to
#'   the environment variable ESM_PYTHON
#' @param offline if TRUE, use only the local Hugging Face cache
#' @return parsed JSON: for logprobs a list of length-20 vectors (order
#'   ACDEFGHIKLMNPQRSTVWY), for scan a list of L x 20 matrices, for embed
#'   a list of vectors
#' @export
esm_run <- function(mode, items, model = "facebook/esm2_t6_8M_UR50D",
                    python = Sys.getenv("ESM_PYTHON"), offline = TRUE) {
  if (python == "") stop("set ESM_PYTHON to a Python that has torch and transformers")
  script <- system.file("python", "esm_score.py", package = "lastML260")
  req <- tempfile(fileext = ".json")
  out <- tempfile(fileext = ".json")
  on.exit(unlink(c(req, out)))
  jsonlite::write_json(list(model = model, mode = mode, items = items), req,
                       auto_unbox = TRUE, digits = NA)
  env <- if (offline) "HF_HUB_OFFLINE=1" else character()
  status <- system2(python, c(shQuote(script), shQuote(req), shQuote(out)),
                    env = env, stdout = FALSE, stderr = FALSE)
  if (status != 0 || !file.exists(out)) stop("esm_score.py failed (status ", status, ")")
  jsonlite::read_json(out, simplifyVector = TRUE)
}

#' Locate a model snapshot in the local Hugging Face cache
#'
#' The cache keeps each file once in `blobs/`, named by its hash;
#' `refs/main` holds the commit hash of the revision downloaded, and
#' `snapshots/<commit>/` holds links to the blobs under their real names.
#' @param repo e.g. "facebook/esm2_t6_8M_UR50D"
#' @param cache the hub cache directory
#' @export
hf_model_dir <- function(repo = "facebook/esm2_t6_8M_UR50D",
                         cache = Sys.getenv("HF_HUB_CACHE",
                                            file.path(Sys.getenv("HF_HOME", "~/.cache/huggingface"), "hub"))) {
  d <- file.path(path.expand(cache), paste0("models--", gsub("/", "--", repo)))
  if (!dir.exists(d)) stop("not in the cache: ", repo)
  commit <- readLines(file.path(d, "refs", "main"), warn = FALSE)
  file.path(d, "snapshots", commit)
}

#' Read the header of a safetensors file
#'
#' Layout: 8 bytes (little-endian unsigned integer) giving the header length
#' n, then n bytes of JSON, then the raw tensor bytes. The JSON maps each
#' tensor name to its dtype, shape and byte offsets (relative to the end of
#' the header).
#' @param path a .safetensors file
#' @return a data.frame, one row per tensor, with attribute `header_bytes`
#' @export
st_header <- function(path) {
  con <- file(path, "rb")
  on.exit(close(con))
  n <- readBin(con, "integer", n = 2, size = 4, endian = "little")
  n <- n[1] + n[2] * 2^32
  h <- jsonlite::fromJSON(rawToChar(readBin(con, "raw", n = n)), simplifyVector = FALSE)
  h[["__metadata__"]] <- NULL
  nm <- names(h)
  N <- length(h)
  dtype <- vector("character", N)
  shape <- vector("character", N)
  numel <- vector("numeric", N)
  start <- vector("numeric", N)
  end <- vector("numeric", N)
  for (i in seq_len(N)) {
    d <- unlist(h[[i]]$shape)
    dtype[i] <- h[[i]]$dtype
    shape[i] <- paste(d, collapse = " x ")
    numel[i] <- prod(d)
    start[i] <- h[[i]]$data_offsets[[1]]
    end[i] <- h[[i]]$data_offsets[[2]]
  }
  out <- data.frame(name = nm, dtype = dtype, shape = shape, numel = numel,
                    start = start, end = end)
  out <- out[order(out$start), ]
  rownames(out) <- NULL
  attr(out, "header_bytes") <- 8 + n
  out
}

#' Read one float32 tensor from a safetensors file
#'
#' Tensors are stored row-major (the last dimension varies fastest), so a
#' 2-d tensor is filled by row.
#' @param path a .safetensors file
#' @param name tensor name, as listed by st_header()
#' @export
st_tensor <- function(path, name) {
  h <- st_header(path)
  r <- h[h$name == name, ]
  if (nrow(r) != 1) stop("no tensor named ", name)
  if (r$dtype != "F32") stop("only F32 is handled here, not ", r$dtype)
  con <- file(path, "rb")
  on.exit(close(con))
  seek(con, attr(h, "header_bytes") + r$start)
  x <- readBin(con, "numeric", n = r$numel, size = 4, endian = "little")
  d <- as.integer(strsplit(r$shape, " x ")[[1]])
  if (length(d) == 2) matrix(x, d[1], d[2], byrow = TRUE) else x
}

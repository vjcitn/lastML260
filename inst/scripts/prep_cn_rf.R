# Random forests for the Chinese numerals, on the same writer split as the
# CNN: train 1-70, valid 71-85, test 86-100.
# Run from the package source directory, after prep_cn_cnn.R (it reads the
# pixels and the CNN embeddings that script saved):
#   Rscript inst/scripts/prep_cn_rf.R
# Writes inst/extdata/cn_rf.rds.

library(ranger)
set.seed(260)
nthreads <- parallel::detectCores()

px <- readRDS("inst/extdata/cn_pixels.rds")
cnn <- readRDS("inst/extdata/cn_cnn_mps.rds")
y <- factor(px$meta$code)
tr <- px$split == "train"
va <- px$split == "valid"
te <- px$split == "test"

fit_one <- function(x, label, ntree = 500) {
  d <- data.frame(y = y[tr], x[tr, , drop = FALSE])
  t_fit <- system.time(
    f <- ranger(y ~ ., data = d, num.trees = ntree, num.threads = nthreads))
  t_pred <- system.time(
    p <- predict(f, data.frame(x[te, , drop = FALSE]), num.threads = nthreads)$predictions)
  pv <- predict(f, data.frame(x[va, , drop = FALSE]), num.threads = nthreads)$predictions
  nodes <- vapply(f$forest$child.nodeIDs, function(t) length(t[[1]]), numeric(1))
  data.frame(input = label, features = ncol(x), trees = ntree,
             fit_seconds = unname(t_fit["elapsed"]),
             predict_seconds = unname(t_pred["elapsed"]),
             oob_acc = 1 - f$prediction.error,
             valid_acc = mean(pv == y[va]), test_acc = mean(p == y[te]),
             total_nodes = sum(nodes), MB = as.numeric(object.size(f$forest)) / 1e6)
}

# ink near 255. Drop pixels with almost no ink in the training images.
x64 <- matrix(as.integer(px$px64), nrow(px$px64)) * 1.0
x32 <- matrix(as.integer(px$px32), nrow(px$px32)) * 1.0
sd64 <- apply(x64[tr, ], 2, sd)
sd32 <- apply(x32[tr, ], 2, sd)
keep64 <- sd64 > 10
keep32 <- sd32 > 10

res <- rbind(
  fit_one(x64[, keep64], "64 x 64 pixels, SD > 10"),
  fit_one(x32[, keep32], "32 x 32 pixels, SD > 10"),
  fit_one(cnn$embed, "CNN embedding, 128")
)
print(res)

# nearest centroid on the embedding and on the 32 x 32 pixels: centres from
# training writers, applied to test writers
nearest_centroid <- function(x) {
  cent <- rowsum(x[tr, ], y[tr]) / as.vector(table(y[tr]))
  d2 <- outer(rowSums(x[te, ]^2), rowSums(cent^2), "+") - 2 * x[te, ] %*% t(cent)
  mean(max.col(-d2) == as.integer(y[te]))
}
centroid <- data.frame(input = c("32 x 32 pixels", "CNN embedding"),
                       test_acc = c(nearest_centroid(x32), nearest_centroid(cnn$embed)))
print(centroid)

saveRDS(list(rf = res, centroid = centroid, sd64 = sd64, sd32 = sd32,
             machine = list(cores = nthreads, date = Sys.Date())),
        "inst/extdata/cn_rf.rds")

# Precompute the MNIST results read by the mnist-forest tutorial.
# Run from the package source directory:
#   Rscript inst/scripts/prep_mnist_rf.R
# Writes inst/extdata/mnist_rf.rds; reinstall the package afterwards.

library(dslabs)
library(irlba)
library(ranger)

set.seed(260)
nthreads <- parallel::detectCores()
allm <- read_mnist()
xtr <- allm$train$images * 1.0
xte <- allm$test$images * 1.0
ytr <- factor(allm$train$labels)
yte <- factor(allm$test$labels)

# ---- pixel statistics -------------------------------------------------------
pix_sd <- apply(xtr, 2, sd)
pix_mean <- colMeans(xtr)
cutoffs <- c(0, 1, 5, 10, 20, 40)
n_kept <- vapply(cutoffs, function(k) sum(pix_sd > k), numeric(1))
keep <- pix_sd > 10    # the informative pixels used below

# ---- PCA --------------------------------------------------------------------
t_pca <- system.time(pca <- prcomp_irlba(xtr, 50))
pve <- pca$sdev^2 / pca$totalvar
pc_te <- predict(pca, newdata = xte)

# ---- k-means on k PCs -------------------------------------------------------
ks <- c(2, 5, 10, 20, 50)
km <- data.frame(k = ks, purity = 0, ARI = 0, seconds = 0)
for (j in seq_along(ks)) {
  tt <- system.time(cl <- kmeans(pca$x[, 1:ks[j]], 10, nstart = 5, iter.max = 50))
  tab <- table(cl$cluster, ytr)
  km$purity[j] <- sum(apply(tab, 1, max)) / length(ytr)
  km$ARI[j] <- mclust::adjustedRandIndex(cl$cluster, ytr)
  km$seconds[j] <- tt["elapsed"]
}
km20 <- kmeans(pca$x[, 1:20], 10, nstart = 5, iter.max = 50)
km20_tab <- table(cluster = km20$cluster, digit = ytr)
km20_centers <- km20$centers %*% t(pca$rotation[, 1:20]) +
  matrix(pca$center, 10, 784, byrow = TRUE)

# ---- random forests ---------------------------------------------------------
# (a) informative pixels, (b) 50 PCs. 500 trees each.
fit_one <- function(x, xnew, ntree) {
  d <- data.frame(y = ytr, x)
  t_fit <- system.time(
    f <- ranger(y ~ ., data = d, num.trees = ntree, importance = "impurity",
                num.threads = nthreads, write.forest = TRUE))
  t_pred <- system.time(p <- predict(f, data.frame(xnew), predict.all = TRUE,
                                     num.threads = nthreads))
  # per-tree votes (10000 x ntree, class index) -> accuracy vs number of trees
  votes <- p$predictions
  trees <- c(1, 2, 5, 10, 20, 50, 100, 200, 500)
  trees <- trees[trees <= ntree]
  acc_trees <- vapply(trees, function(b) {
    v <- votes[, seq_len(b), drop = FALSE]
    pick <- apply(v, 1, function(r) which.max(tabulate(r, 10)))
    mean(levels(ytr)[pick] == yte)
  }, numeric(1))
  pick <- apply(votes, 1, function(r) which.max(tabulate(r, 10)))
  pred <- factor(levels(ytr)[pick], levels = levels(ytr))
  nodes <- vapply(f$forest$child.nodeIDs, function(tr) length(tr[[1]]), numeric(1))
  list(
    n_features = ncol(x), ntree = ntree, nthreads = nthreads,
    fit_seconds = unname(t_fit["elapsed"]), predict_seconds = unname(t_pred["elapsed"]),
    oob_error = f$prediction.error, test_acc = mean(pred == yte),
    confusion = table(truth = yte, pred = pred), pred = pred,
    importance = f$variable.importance,
    nodes_per_tree = nodes, total_nodes = sum(nodes),
    bytes = as.numeric(object.size(f$forest)),
    acc_trees = data.frame(trees = trees, acc = acc_trees)
  )
}
rf_pix <- fit_one(xtr[, keep], xte[, keep], 500)
rf_pc <- fit_one(pca$x, pc_te, 500)

# importance on the 28 x 28 grid (0 for the dropped pixels)
imp_grid <- numeric(784)
imp_grid[keep] <- rf_pix$importance

# ---- the digits the pixel forest gets wrong ---------------------------------
wrong <- which(rf_pix$pred != yte)
wrong_show <- head(wrong, 16)

out <- list(
  pix_sd = pix_sd, pix_mean = pix_mean,
  sd_cutoffs = data.frame(cutoff = cutoffs, n_kept = n_kept), keep = keep,
  pca = list(rotation = pca$rotation, center = pca$center, sdev = pca$sdev,
             totalvar = pca$totalvar, pve = pve, seconds = unname(t_pca["elapsed"]),
             x_sample = pca$x[1:5000, 1:10], y_sample = allm$train$labels[1:5000]),
  kmeans = km, km20_tab = km20_tab, km20_centers = km20_centers,
  rf_pix = rf_pix[names(rf_pix) != "importance"], rf_pc = rf_pc[names(rf_pc) != "importance"],
  imp_grid = imp_grid,
  wrong = list(index = wrong_show, images = allm$test$images[wrong_show, ],
               truth = allm$test$labels[wrong_show],
               pred = as.character(rf_pix$pred[wrong_show])),
  machine = list(cores = nthreads, platform = R.version$platform,
                 cpu = tryCatch(system("sysctl -n machdep.cpu.brand_string", intern = TRUE),
                                error = function(e) NA_character_),
                 date = Sys.Date())
)
dir.create("inst/extdata", showWarnings = FALSE)
saveRDS(out, "inst/extdata/mnist_rf.rds")
cat("pixel forest: acc", rf_pix$test_acc, "fit", rf_pix$fit_seconds, "s\n")
cat("PC forest:    acc", rf_pc$test_acc, "fit", rf_pc$fit_seconds, "s\n")

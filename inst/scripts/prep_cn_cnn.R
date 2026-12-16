# Retrain the CNN of learnMNIST::run_chm() (inst/scripts/chinese_mnist_torch.R
# in learnMNIST) with timings, for the cnn-vs-forest tutorial.
# Run from the package source directory, once per device:
#   Rscript inst/scripts/prep_cn_cnn.R cpu
#   Rscript inst/scripts/prep_cn_cnn.R mps
# Writes inst/extdata/cn_cnn_<device>.rds. The images, their 32 x 32
# version and the split are written to inst/extdata/cn_pixels.rds.

library(torch)
library(jpeg)

device <- commandArgs(TRUE)[1]
if (is.na(device)) device <- "cpu"
set.seed(1); torch_manual_seed(1)
torch_set_num_threads(parallel::detectCores())

img_dir  <- learnMNIST::unpack_imgs()
data_dir <- dirname(dirname(img_dir))
epochs   <- 15
batch_sz <- 64

meta <- read.csv(file.path(data_dir, "chinese_mnist.csv"))
split <- ifelse(meta$suite_id <= 70, "train",
         ifelse(meta$suite_id <= 85, "valid", "test"))
files <- sprintf("input_%d_%d_%d.jpg", meta$suite_id, meta$sample_id, meta$code)
t_read <- system.time(
  pix <- vapply(files, function(f) as.vector(readJPEG(file.path(img_dir, f))),
                numeric(64 * 64), USE.NAMES = FALSE))          # 4096 x n, ink near 1

# pixels for the forests and the tutorial: 0-255 integers, one row per image,
# stored as raw bytes. Column-major 64 x 64, as readJPEG returns them.
if (!file.exists("inst/extdata/cn_pixels.rds")) {
  px <- t(pix)
  # 2 x 2 average -> 32 x 32
  n <- nrow(px)
  px32 <- matrix(0, n, 1024)
  for (i in seq_len(n)) {
    m <- matrix(px[i, ], 64)
    px32[i, ] <- as.vector((m[c(TRUE, FALSE), c(TRUE, FALSE)] + m[c(FALSE, TRUE), c(TRUE, FALSE)] +
                            m[c(TRUE, FALSE), c(FALSE, TRUE)] + m[c(FALSE, TRUE), c(FALSE, TRUE)]) / 4)
  }
  to_raw <- function(a) { r <- as.raw(round(255 * a)); dim(r) <- dim(a); r }
  saveRDS(list(meta = meta, split = split, px64 = to_raw(px), px32 = to_raw(px32),
               labs = meta$character[match(1:15, meta$code)]),
          "inst/extdata/cn_pixels.rds", compress = "xz")
}

x <- torch_tensor(t(pix), dtype = torch_float())$view(c(-1, 64, 64))
x <- x$transpose(2, 3)$unsqueeze(2)
x <- 1 - x
x <- (x - x$mean()) / x$std()
y <- torch_tensor(meta$code, dtype = torch_long())

subset_ds <- function(s) {
  idx <- which(split == s)
  tensor_dataset(x[idx, .., drop = FALSE], y[idx])
}
train_dl <- dataloader(subset_ds("train"), batch_size = batch_sz, shuffle = TRUE)
valid_dl <- dataloader(subset_ds("valid"), batch_size = 256)
test_dl  <- dataloader(subset_ds("test"),  batch_size = 256)

conv_block <- function(cin, cout) {
  nn_sequential(nn_conv2d(cin, cout, 3, padding = 1), nn_batch_norm2d(cout),
                nn_relu(), nn_max_pool2d(2))
}
Net <- nn_module(
  initialize = function(n_classes = 15) {
    self$features <- nn_sequential(
      conv_block(1, 32), conv_block(32, 64), conv_block(64, 128),
      nn_adaptive_avg_pool2d(1))
    self$classifier <- nn_sequential(nn_flatten(), nn_dropout(0.3), nn_linear(128, n_classes))
  },
  forward = function(x) self$classifier(self$features(x))
)
net <- Net()$to(device = device)
opt <- optim_adam(net$parameters, lr = 1e-3)

params <- vapply(net$parameters, function(p) p$numel(), numeric(1))
shapes <- vapply(net$parameters, function(p) paste(p$shape, collapse = " x "), character(1))

evaluate <- function(dl) {
  net$eval()
  correct <- 0; total <- 0; loss_sum <- 0
  with_no_grad({
    coro::loop(for (b in dl) {
      xb <- b[[1]]$to(device = device); yb <- b[[2]]$to(device = device)
      out <- net(xb)
      loss_sum <- loss_sum + nnf_cross_entropy(out, yb, reduction = "sum")$item()
      correct  <- correct + (out$argmax(dim = 2) == yb)$sum()$item()
      total    <- total + yb$size(1)
    })
  })
  c(loss = loss_sum / total, acc = correct / total)
}

ep_seconds <- vector("numeric", epochs)
valid_loss <- vector("numeric", epochs)
valid_acc  <- vector("numeric", epochs)
for (ep in seq_len(epochs)) {
  t0 <- Sys.time()
  net$train()
  coro::loop(for (b in train_dl) {
    xb <- b[[1]]$to(device = device); yb <- b[[2]]$to(device = device)
    opt$zero_grad()
    loss <- nnf_cross_entropy(net(xb), yb)
    loss$backward()
    opt$step()
  })
  if (device == "mps") invisible(torch_zeros(1, device = device)$cpu())   # wait for the GPU
  ep_seconds[ep] <- as.numeric(Sys.time() - t0, units = "secs")
  v <- evaluate(valid_dl)
  valid_loss[ep] <- v["loss"]; valid_acc[ep] <- v["acc"]
  if (which.min(valid_loss[seq_len(ep)]) == ep)
    best_state <- lapply(net$state_dict(), function(p) p$detach()$clone())
  cat(sprintf("epoch %2d  %.1fs  valid loss %.4f  acc %.4f\n", ep, ep_seconds[ep], v["loss"], v["acc"]))
}
net$load_state_dict(best_state)
test <- evaluate(test_dl)

# prediction time and 128-d embeddings for all 15000 images, in eval mode
net$eval()
emb <- matrix(0, nrow(meta), 128)
pred <- integer(nrow(meta))
t_pred <- system.time(with_no_grad({
  for (s in seq(1, nrow(meta), by = 500)) {
    i <- s:min(s + 499, nrow(meta))
    xb <- x[i, .., drop = FALSE]$to(device = device)
    f <- net$features(xb)$flatten(start_dim = 2)
    emb[i, ] <- as.matrix(f$cpu())
    pred[i] <- as.integer(net$classifier(f)$argmax(dim = 2)$cpu())
  }
}))
it <- which(split == "test")

out <- list(
  device = device, epochs = epochs, batch_sz = batch_sz,
  n_train = sum(split == "train"),
  params = data.frame(tensor = names(params), shape = shapes, n = params, row.names = NULL),
  epoch_seconds = ep_seconds, valid_loss = valid_loss, valid_acc = valid_acc,
  best_epoch = which.min(valid_loss), test_acc = unname(test["acc"]),
  confusion = table(truth = meta$code[it], pred = pred[it]),
  predict_seconds_15000 = unname(t_pred["elapsed"]),
  read_seconds = unname(t_read["elapsed"]),
  embed = emb, pred = pred,
  state_bytes = sum(params) * 4,
  machine = list(cores = parallel::detectCores(),
                 cpu = system("sysctl -n machdep.cpu.brand_string", intern = TRUE),
                 torch = as.character(packageVersion("torch")), date = Sys.Date())
)
saveRDS(out, sprintf("inst/extdata/cn_cnn_%s.rds", device))
cat(sprintf("%s: %.0f s training, test acc %.4f\n", device, sum(ep_seconds), test["acc"]))

# The CPU run is kept only for its timings; drop the big matrices:
#   x <- readRDS("inst/extdata/cn_cnn_cpu.rds")
#   x$embed <- NULL; x$pred <- NULL
#   saveRDS(x, "inst/extdata/cn_cnn_cpu.rds", compress = "xz")

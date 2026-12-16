# Diagrams for the "moving-data" module. Base graphics only, no new
# dependencies. Each function draws one figure and returns nothing. They set
# their own margins, so call one per chunk (or set layout() first).

# shared visual language -------------------------------------------------
# grey   = data, which the procedure is given
# orange = parameters, which the procedure chooses
# blue   = predictions, which the function produces
dg_pal <- function() c(
  data = "grey92",   data_b = "grey45",
  par  = "#F7D9C4",  par_b  = "#B4502F",
  pred = "#CFE0EF",  pred_b = "#36699B",
  hot  = "firebrick", mute  = "grey60")

.bx <- function(x, y, w, h, lab = "", fill = "grey92", border = "grey45",
                cex = 0.8, font = 1, col = "black", lty = 1, lwd = 1) {
  rect(x - w / 2, y - h / 2, x + w / 2, y + h / 2,
       col = fill, border = border, lty = lty, lwd = lwd)
  if (nzchar(lab)) text(x, y, lab, cex = cex, font = font, col = col)
}

.ar <- function(x0, y0, x1, y1, col = "grey30", lwd = 1.6, len = 0.07, lty = 1) {
  arrows(x0, y0, x1, y1, length = len, col = col, lwd = lwd, lty = lty)
}

.lab <- function(x, y, s, cex = 0.7, col = "grey30", ...) {
  text(x, y, s, cex = cex, col = col, ...)
}

.canvas <- function(xlim, ylim, main = "", mar = c(0.5, 0.5, 2.2, 0.5)) {
  par(mar = mar)
  plot(0, type = "n", xlim = xlim, ylim = ylim, axes = FALSE,
       xlab = "", ylab = "", main = main, cex.main = 1.05)
}

# 1. the two questions ---------------------------------------------------
#' The common frame: a function, its parameters, and the loop that sets them
#' @export
dg_frame <- function() {
  p <- dg_pal()
  .canvas(c(0, 100), c(0, 50), "Every method in this session answers the same two questions")

  .bx(13, 40, 22, 11, "", p["data"], p["data_b"])
  .lab(13, 43.5, "training data", font = 2, cex = 0.78, col = "black")
  .lab(13, 39.5, "feature vectors X\nand true labels y", cex = 0.66)

  .bx(50, 40, 26, 13, "", p["par"], p["par_b"], lwd = 1.4)
  .lab(50, 44.5, "f(x; θ)", font = 2, cex = 1.0, col = "black")
  .lab(50, 40, "the function", cex = 0.68)
  .lab(50, 36.8, "θ = the parameters", cex = 0.66, col = p["par_b"])

  .bx(86, 40, 20, 11, "", p["pred"], p["pred_b"])
  .lab(86, 42.6, "prediction", font = 2, cex = 0.78, col = "black")
  .lab(86, 38.6, "a class for each\nfeature vector", cex = 0.66)

  .ar(24.5, 40, 36.5, 40)
  .ar(63.5, 40, 75.5, 40)

  # the feedback path: down the right, into the loss box, back up into theta
  .bx(60, 21, 32, 9, "", "white", p["par_b"], lty = 2)
  .lab(60, 23, "how wrong was it?", font = 2, cex = 0.76, col = p["par_b"])
  .lab(60, 19.4, "compare predictions with y", cex = 0.66)
  segments(86, 34.5, 86, 21, col = p["par_b"], lwd = 1.6)
  .ar(86, 21, 76.3, 21, col = p["par_b"])
  .ar(52, 25.6, 52, 33.3, col = p["par_b"])

  .lab(30.5, 42.4, "(a) build it", cex = 0.72, col = "grey20", font = 3)
  .lab(48.5, 29.5, "(b) tune it", cex = 0.72, col = p["par_b"], font = 3, srt = 90)

  .lab(50, 9,
    paste("(a) What shape does f have, and which part of x does it look at?",
          "(b) How are the numbers in θ chosen?", sep = "\n"),
    cex = 0.76, col = "grey15")

  .lab(50, 2.5, "The three methods differ almost entirely in their answers to these.",
       cex = 0.72, col = "grey40", font = 3)
  invisible(NULL)
}

# 2. a single tree -------------------------------------------------------
#' One decision tree, with the path taken by a single feature vector
#' @export
dg_tree <- function(path = c(TRUE, FALSE)) {
  p <- dg_pal()
  .canvas(c(0, 100), c(-2, 60), "A single tree: one feature at a time")

  # node coordinates by depth
  nx <- list(50, c(27, 73), c(14, 40, 60, 86))
  ny <- c(50, 33, 16)
  qs <- c("pixel 351 > 70 ?", "pixel 434 > 40 ?", "pixel 212 > 95 ?")

  # which nodes are on the highlighted path
  on1 <- 1
  on2 <- if (path[1]) 1 else 2
  on3 <- (on2 - 1) * 2 + if (path[2]) 1 else 2

  for (d in 1:2) {
    for (i in seq_along(nx[[d]])) {
      hot <- (d == 1 && i == on1) || (d == 2 && i == on2)
      q <- if (d == 1) qs[1] else qs[i + 1]
      .bx(nx[[d]][i], ny[d], 24, 8, q, "white",
          if (hot) p["hot"] else p["data_b"], cex = 0.68,
          lwd = if (hot) 2 else 1)
    }
  }
  leaves <- c("mostly 3", "mostly 5", "mostly 8", "mostly 3")
  for (i in 1:4) {
    hot <- i == on3
    .bx(nx[[3]][i], ny[3], 18, 7.5, leaves[i],
        if (hot) "#FBE3E3" else p["pred"],
        if (hot) p["hot"] else p["pred_b"], cex = 0.7,
        lwd = if (hot) 2 else 1)
  }

  seg <- function(x0, y0, x1, y1, hot) {
    segments(x0, y0, x1, y1, lwd = if (hot) 2.6 else 1.2,
             col = if (hot) p["hot"] else p["mute"])
  }
  seg(50, 46, 27, 37, path[1]); seg(50, 46, 73, 37, !path[1])
  for (i in 1:2) {
    base_hot <- (i == on2)
    seg(nx[[2]][i], 29, nx[[3]][2 * i - 1], 19.8, base_hot && path[2])
    seg(nx[[2]][i], 29, nx[[3]][2 * i],     19.8, base_hot && !path[2])
  }
  .lab(36, 42.5, "yes", cex = 0.62); .lab(64, 42.5, "no", cex = 0.62)

  .lab(50, 57, "each box compares ONE feature with ONE threshold", cex = 0.72, col = "grey25")
  .lab(50, 5.5, paste(
    "A feature vector enters at the top and falls to exactly one leaf.",
    "The parameters θ are the pixels chosen and the thresholds — the tree's shape itself.",
    sep = "\n"), cex = 0.74, col = "grey15")
  invisible(NULL)
}

# 3. how a forest withholds data -----------------------------------------
#' The four kinds of subsetting inside a random forest
#' @export
dg_forest_fit <- function(seed = 7) {
  set.seed(seed)
  p <- dg_pal()
  .canvas(c(0, 130), c(-6, 62), "A forest withholds data in four different ways")

  nr <- 12; nc <- 10
  cw <- 2.6; ch <- 2.6
  grid_at <- function(x0, y0, rows, cols, title, sub) {
    for (i in seq_len(nr)) for (j in seq_len(nc)) {
      sel <- rows[i] && cols[j]
      rect(x0 + (j - 1) * cw, y0 - i * ch, x0 + j * cw, y0 - (i - 1) * ch,
           col = if (sel) p["par"] else "grey95",
           border = if (sel) p["par_b"] else "grey85", lwd = 0.6)
    }
    .lab(x0 + nc * cw / 2, y0 + 5.5, title, font = 2, cex = 0.76, col = "black")
    .lab(x0 + nc * cw / 2, y0 + 2.2, sub, cex = 0.64)
  }

  boot <- sort(sample(nr, nr, replace = TRUE))
  inbag <- seq_len(nr) %in% boot
  grid_at(4, 50, inbag, rep(TRUE, nc),
          "1. bagging", "sample ROWS with replacement\n(once per tree)")
  mt <- seq_len(nc) %in% sample(nc, 3)
  grid_at(36, 50, rep(TRUE, nr), mt,
          "2. mtry", "sample COLUMNS\n(fresh at every split)")
  grid_at(68, 50, !inbag, rep(TRUE, nc),
          "3. out-of-bag", "the rows this tree never saw\n→ free held-out test")

  # permutation importance: one column scrambled
  x0 <- 100; y0 <- 50
  for (i in seq_len(nr)) for (j in seq_len(nc)) {
    scram <- j == 4
    rect(x0 + (j - 1) * cw, y0 - i * ch, x0 + j * cw, y0 - (i - 1) * ch,
         col = if (scram) "#FBE3E3" else "grey95",
         border = if (scram) p["hot"] else "grey85", lwd = 0.6)
  }
  .lab(x0 + nc * cw / 2, y0 + 5.5, "4. importance", font = 2, cex = 0.76, col = "black")
  .lab(x0 + nc * cw / 2, y0 + 2.2, "SHUFFLE one column,\nsee how much accuracy drops", cex = 0.64)

  .lab(65, 10, paste(
    "1 and 2 happen while the tree is grown: they make the trees differ from one another.",
    "3 and 4 happen afterwards, on a finished forest: they measure how well it did and what it used.",
    sep = "\n"), cex = 0.76, col = "grey15")
  .lab(65, 1, "Only 4 is an ablation in the usual sense — remove something from a fitted model and measure the damage.",
       cex = 0.73, col = "firebrick", font = 3)
  .lab(65, -4.5, "mtry is the opposite in spirit: it forces weaker features to get a turn, instead of being shadowed by one dominant pixel.",
       cex = 0.72, col = "grey35", font = 3)
  invisible(NULL)
}

# 4. where a tree looks --------------------------------------------------
#' Mark the pixels a tree splits on, on top of a class-difference image
#' @export
dg_tree_pixels <- function(diff_img, pix, main = "The 7 pixels the tree asks about") {
  p <- dg_pal()
  par(mar = c(0.5, 0.5, 2.6, 0.5))
  m <- matrix(diff_img, 28)[, 28:1]
  image(1:28, 1:28, m, col = hcl.colors(64, "Blue-Red 3"), axes = FALSE,
        xlab = "", ylab = "", main = main, cex.main = 1.0,
        zlim = c(-1, 1) * max(abs(diff_img)))
  rr <- 28 - ((pix - 1) %/% 28)      # image() row after the [, 28:1] flip
  cc <- ((pix - 1) %% 28) + 1
  points(cc, rr, pch = 21, bg = "white", col = p["hot"], lwd = 2.2, cex = 1.9)
  text(cc, rr, seq_along(pix), cex = 0.6, font = 2)
  box(col = "grey70")
  invisible(NULL)
}

# 5. a forest votes ------------------------------------------------------
#' Many trees, each shown one subset, voting on a new feature vector
#' @export
dg_forest_pred <- function() {
  p <- dg_pal()
  .canvas(c(0, 100), c(-4, 50), "Prediction: every tree votes, the forest counts")

  .bx(8, 38, 12, 7, "new x", p["data"], p["data_b"], cex = 0.78, font = 2)
  xs <- seq(26, 74, length.out = 5)
  votes <- c("3", "8", "3", "3", "5")
  for (k in seq_along(xs)) {
    # a tiny tree glyph
    segments(xs[k], 41.5, xs[k] - 3, 37, col = p["mute"])
    segments(xs[k], 41.5, xs[k] + 3, 37, col = p["mute"])
    segments(xs[k] - 3, 37, xs[k] - 4.6, 33, col = p["mute"])
    segments(xs[k] - 3, 37, xs[k] - 1.4, 33, col = p["mute"])
    segments(xs[k] + 3, 37, xs[k] + 1.4, 33, col = p["mute"])
    segments(xs[k] + 3, 37, xs[k] + 4.6, 33, col = p["mute"])
    points(c(xs[k], xs[k] - 3, xs[k] + 3), c(41.5, 37, 37), pch = 21,
           bg = "white", col = p["data_b"], cex = 1.1)
    points(xs[k] + c(-4.6, -1.4, 1.4, 4.6), rep(33, 4), pch = 22,
           bg = p["pred"], col = p["pred_b"], cex = 1.1)
    .lab(xs[k], 44.5, sprintf("tree %d", k), cex = 0.62)
    .ar(xs[k], 30.5, xs[k], 26.5, col = p["mute"], lwd = 1.2, len = 0.05)
    .bx(xs[k], 24, 6.5, 5, votes[k], "white", p["pred_b"], cex = 0.8, font = 2)
  }
  .lab(50, 47.8, "each grown on its own bootstrap sample, each split on its own random mtry columns",
       cex = 0.68)
  .ar(14.5, 38, 20, 38)
  .lab(50, 18, "votes:  3  8  3  3  5", cex = 0.8, font = 2, col = "grey15")
  .ar(50, 15.5, 50, 11.5, col = p["pred_b"])
  .bx(50, 8.5, 22, 6, "forest says 3", p["pred"], p["pred_b"], cex = 0.82, font = 2)
  .lab(50, 1.5, "No tree is good on its own. Averaging many noisy, decorrelated trees is what makes the forest accurate.",
       cex = 0.74, col = "grey15")
  invisible(NULL)
}

# 6. the CNN -------------------------------------------------------------
#' Weight sharing and the growing receptive field
#' @export
dg_cnn <- function() {
  p <- dg_pal()
  layout(matrix(1:2, 1), widths = c(1, 1.05))

  # -- left: one filter, three positions, identical weights
  .canvas(c(0, 46), c(0, 46), "One filter, the same 9 numbers everywhere")
  cs <- 2.2
  for (i in 1:12) for (j in 1:12)
    rect(4 + (j - 1) * cs, 40 - i * cs, 4 + j * cs, 40 - (i - 1) * cs,
         col = "grey96", border = "grey88", lwd = 0.5)
  hl <- list(c(2, 2), c(6, 5), c(9, 9))
  for (k in seq_along(hl)) {
    i <- hl[[k]][1]; j <- hl[[k]][2]
    rect(4 + (j - 1) * cs, 40 - (i + 2) * cs, 4 + (j + 2) * cs, 40 - (i - 1) * cs,
         border = p["par_b"], lwd = 2.2)
    .lab(4 + (j + 1) * cs + 1.6, 40 - (i + 0.5) * cs, letters[k], cex = 0.7,
         col = p["par_b"], font = 2)
  }
  .lab(18, 9.5, "the 3 x 3 patch slides over the image", cex = 0.72)
  .lab(18, 5.5, "positions a, b, c use the SAME 9 weights", cex = 0.72, col = p["par_b"], font = 2)
  .lab(18, 1.5, "so a stroke is detected wherever it appears", cex = 0.7, col = "grey40", font = 3)

  # -- right: receptive field after each block
  .canvas(c(0, 52), c(0, 46), "What one unit can see, after each block")
  blocks <- c("input", "block 1", "block 2", "block 3")
  rf <- c(1, 3, 7, 15)
  sz <- c(64, 32, 16, 8)
  xc <- seq(8, 46, length.out = 4)
  for (k in 1:4) {
    .bx(xc[k], 32, 9.5, 9.5, "", "grey96", "grey70")
    w <- 9.5 * rf[k] / 64
    rect(xc[k] - w / 2, 32 - w / 2, xc[k] + w / 2, 32 + w / 2,
         col = p["par"], border = p["par_b"], lwd = 1.6)
    .lab(xc[k], 39.5, blocks[k], font = 2, cex = 0.72, col = "black")
    .lab(xc[k], 25, sprintf("%d x %d px", rf[k], rf[k]), cex = 0.68, col = p["par_b"])
    .lab(xc[k], 21.5, sprintf("map %d x %d", sz[k], sz[k]), cex = 0.64)
    if (k < 4) .ar(xc[k] + 5.6, 32, xc[k + 1] - 5.6, 32, lwd = 1.3, len = 0.05)
  }
  .lab(26, 12.5, "Each block is conv 3x3, then max-pool 2x2.", cex = 0.72)
  .lab(26, 8.5, "Pooling halves the map, so the same 3 x 3 filter\ncovers twice as much of the original image.",
       cex = 0.72)
  .lab(26, 1.8, "Locality is imposed by the architecture, not learned from the data.",
       cex = 0.72, col = "grey15", font = 3)
  layout(1)
  invisible(NULL)
}

# 7. attention -----------------------------------------------------------
#' How a transformer layer moves information between positions
#' @export
dg_attention <- function(w = c(.03,.05,.04,.22,.07,.31,.05,.18,.03,.02), q = 6) {
  p <- dg_pal()
  layout(matrix(1:2, 1), widths = c(1.15, 1))
  n <- length(w)

  # -- left: one query position pulling from all the others
  .canvas(c(0, 56), c(0, 36), "Every position may read from every other")
  xs <- seq(5, 51, length.out = n)
  aa <- strsplit("MALWMRLLPL", "")[[1]][1:n]
  for (i in 1:n) {
    hot <- i == q
    symbols(xs[i], 13, circles = 1.9, inches = FALSE, add = TRUE,
            bg = if (hot) "#FBE3E3" else "grey94",
            fg = if (hot) p["hot"] else "grey55")
    text(xs[i], 13, aa[i], cex = 0.78, font = 2)
    .lab(xs[i], 8.5, i, cex = 0.6)
  }
  for (i in 1:n) {
    if (i == q) next
    lwd <- 0.4 + 11 * w[i]
    xspline(c(xs[i], (xs[i] + xs[q]) / 2, xs[q]), c(15.2, 15.2 + 13 * w[i] + 4, 15.2),
            shape = -0.6, border = adjustcolor(p["pred_b"], 0.75), lwd = lwd)
  }
  .lab(28, 32, "arc width = attention weight", cex = 0.72, col = p["pred_b"])
  .lab(28, 28, sprintf("position %d is reading; its weights over all %d positions sum to 1", q, n),
       cex = 0.7)
  .lab(28, 2.5, "Nothing fixes which positions matter. The weights are computed from the data, for this sequence.",
       cex = 0.7, col = "grey15", font = 3)

  # -- right: where the weights come from
  .canvas(c(0, 50), c(0, 44), "Where those weights come from")
  .bx(25, 40, 26, 6, "each position's 320 numbers", p["data"], p["data_b"], cex = 0.72)
  qkv <- c("query  Q", "key  K", "value  V")
  xq <- c(8, 25, 42)
  for (k in 1:3) {
    .ar(25, 36.8, xq[k], 33.2, lwd = 1.2, len = 0.05)
    .bx(xq[k], 30, 13, 6, qkv[k], p["par"], p["par_b"], cex = 0.76, font = 2)
    .lab(xq[k], 25.5, "320 x 320", cex = 0.6, col = p["par_b"])
  }
  .lab(25, 20.5, "score(i, j)  =  Q[i] · K[j]  /  √16", cex = 0.82, font = 2)
  .lab(25, 16.5, "softmax over j  →  weights that sum to 1", cex = 0.74)
  .ar(25, 13.5, 25, 10.5, col = p["pred_b"])
  .bx(25, 7.5, 36, 5.5, "output[i]  =  sum over j of  weight(i,j) · V[j]",
      p["pred"], p["pred_b"], cex = 0.72)
  .lab(25, 1.5, "Q, K and V are the parameters; the weights are not — they are recomputed for every input.",
       cex = 0.7, col = "grey15", font = 3)
  layout(1)
  invisible(NULL)
}

# 8. how theta is chosen -------------------------------------------------
#' Search over structure versus gradient descent on continuous weights
#' @export
dg_params <- function() {
  p <- dg_pal()
  layout(matrix(1:2, 1))

  # -- left: exhaustive search over thresholds
  .canvas(c(0, 50), c(0, 46), "Forest: search, then freeze")
  set.seed(3)
  tv <- seq(6, 44, length.out = 22)
  gain <- 0.6 + 2.1 * exp(-((tv - 27) / 7)^2) + runif(22, 0, 0.28)
  yy <- 14 + gain * 5.2
  points(tv, yy, pch = 19, cex = 0.7, col = p["mute"])
  best <- which.max(yy)
  points(tv[best], yy[best], pch = 19, cex = 1.5, col = p["hot"])
  segments(tv[best], 14, tv[best], yy[best], col = p["hot"], lty = 3)
  axis(1, at = c(6, 44), labels = c("low", "high"), pos = 14, cex.axis = 0.65,
       col = "grey60", tck = -0.012, mgp = c(3, 0.3, 0))
  .lab(25, 10.5, "candidate thresholds for one pixel", cex = 0.7)
  .lab(tv[best], yy[best] + 3.2, "best split", cex = 0.68, col = p["hot"], font = 2)
  .lab(25, 43, "Try every threshold on every candidate pixel.", cex = 0.74)
  .lab(25, 39, "Keep the winner. Recurse on the two halves.", cex = 0.74)
  .lab(25, 4.5, "No derivatives. The parameters are discrete choices,\nand once made they never move again.",
       cex = 0.72, col = p["par_b"], font = 2)

  # -- right: gradient descent
  .canvas(c(0, 50), c(0, 46), "CNN and ESM-2: nudge, repeat")
  tx <- seq(8, 46, length.out = 200)
  loss <- 11 + 15 * ((tx - 29) / 20)^2 + 1.8 * sin(tx / 2.6)
  lines(tx, loss, col = p["mute"], lwd = 1.6)
  bx <- c(8.5, 14, 19.5, 24.5, 28)
  bi <- vapply(bx, function(b) which.min(abs(tx - b)), 1L)
  points(tx[bi], loss[bi], pch = 19, cex = 1.15,
         col = adjustcolor(p["pred_b"], 0.45))
  points(tx[bi[5]], loss[bi[5]], pch = 19, cex = 1.5, col = p["hot"])
  for (k in 1:4) .ar(tx[bi[k]], loss[bi[k]], tx[bi[k + 1]], loss[bi[k + 1]],
                     col = p["pred_b"], lwd = 1.4, len = 0.05)
  .lab(25, 5.5, "one parameter (of 7,841,868)", cex = 0.7)
  .lab(2.5, 30, "loss", cex = 0.7, srt = 90)
  .lab(27, 43, "Compute the loss, differentiate it, step downhill.", cex = 0.74)
  .lab(27, 38.5, "θ ← θ − (learning rate) × gradient", cex = 0.76, font = 2,
       col = p["par_b"])
  .lab(27, 33, "Every parameter moves a little, every batch,\nfor as long as training runs.",
       cex = 0.72, col = p["par_b"], font = 2)
  layout(1)
  invisible(NULL)
}

# 9. the three methods side by side --------------------------------------
#' The summary grid: what each method looks at, and who decides
#' @export
dg_compare <- function() {
  p <- dg_pal()
  .canvas(c(0, 118), c(2, 57), "The same two questions, three answers",
          mar = c(0.5, 0.5, 2.4, 0.5))

  cols <- c("what ONE step\nlooks at", "who chooses\nthat subset", "what is\nshared",
            "how θ is set", "size of θ\n(our tasks)")
  cx <- c(28, 46, 63.5, 83, 105)
  rows <- c("random\nforest", "CNN", "ESM-2\n(transformer)")
  ry <- c(40, 27, 14)

  body <- rbind(
    c("one feature,\none threshold", "the RNG, then\nexhaustive search",
      "nothing — every\ntree is separate", "greedy search;\nno derivatives",
      "4.8M nodes\n152 MB"),
    c("a fixed 3x3 patch\n(15x15 by block 3)", "the architecture,\nbefore any data",
      "the same 9 weights\nat every position", "gradient descent\n(Adam, 15 epochs)",
      "95,055 numbers\n0.4 MB"),
    c("every position,\nweighted", "the data itself,\nafresh per input",
      "Q, K, V across all\npositions and inputs", "gradient descent on\nmasked residues",
      "7,841,868 numbers\n31 MB"))

  for (j in seq_along(cx)) .lab(cx[j], 52, cols[j], font = 2, cex = 0.72, col = "grey15")
  segments(10, 47.5, 116, 47.5, col = "grey55")
  rcol <- c(p["data"], p["par"], p["pred"])
  for (i in 1:3) {
    .bx(14, ry[i], 13, 10, rows[i], rcol[i], "grey50", cex = 0.76, font = 2)
    for (j in seq_along(cx)) .lab(cx[j], ry[i], body[i, j], cex = 0.68, col = "grey15")
    if (i < 3) segments(10, ry[i] - 6.5, 116, ry[i] - 6.5, col = "grey88")
  }

  .lab(59, 5.5, paste(
    "Going down the table, the subset gets larger and the choice of subset moves from the programmer to the data.",
    "Going right, the cost of that freedom shows up as parameters — and as the data needed to pin them down.",
    sep = "\n"), cex = 0.76, col = "grey15")
  invisible(NULL)
}

# 10. shape ladders ------------------------------------------------------
#' How the shape of the data changes as it passes through each network
#' @export
dg_shapes <- function() {
  p <- dg_pal()
  layout(matrix(1:2, 1))

  ladder <- function(sh, note, main, tail) {
    .canvas(c(0, 42), c(0, 46), main)
    y <- seq(40, 12, length.out = length(sh))
    for (k in seq_along(sh)) {
      .bx(14, y[k], 20, 4.4, sh[k], if (k == 1) p["data"] else
          if (k == length(sh)) p["pred"] else p["par"],
          if (k == 1) p["data_b"] else
          if (k == length(sh)) p["pred_b"] else p["par_b"], cex = 0.72)
      .lab(33, y[k], note[k], cex = 0.63, col = "grey35")
      if (k < length(sh)) .ar(14, y[k] - 2.4, 14, y[k + 1] + 2.4, lwd = 1.2, len = 0.05)
    }
    .lab(21, 5, tail, cex = 0.72, col = "grey15", font = 3)
  }

  ladder(
    c("1 x 64 x 64", "32 x 32 x 32", "64 x 16 x 16", "128 x 8 x 8", "128", "15"),
    c("one grey image", "block 1", "block 2", "block 3", "average over\nthe whole map",
      "one score per class"),
    "CNN: the picture shrinks, the channels grow",
    "Position is thrown away at the end,\non purpose.")

  ladder(
    c("110 residues", "110 x 320", "110 x 320", "320   or   110 x 33"),
    c("a string of letters", "embed each letter",
      "6 layers of attention + MLP\n(the shape never changes)",
      "mean-pool for an embedding,\nor one score per token"),
    "ESM-2: the length never changes",
    "Every layer keeps one vector per residue.\nThat is why we get an embedding.")
  layout(1)
  invisible(NULL)
}

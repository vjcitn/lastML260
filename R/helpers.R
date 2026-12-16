# Helpers shared by the three tutorials and the prep scripts.

#' Read a precomputed result shipped in inst/extdata
#' @param name file name without the .rds extension, e.g. "mnist_rf"
#' @export
lml_data <- function(name) {
  f <- system.file("extdata", paste0(name, ".rds"), package = "lastML260")
  if (f == "") stop("no precomputed file ", name, ".rds; run the prep script in inst/scripts")
  readRDS(f)
}

#' Draw a 28 x 28 MNIST image (a length-784 vector), dark ink on white
#' @param v numeric length 784, row-major as in dslabs::read_mnist()
#' @param main title
#' @param zlim colour range; NULL uses the range of v
#' @param col colours
#' @export
show_digit <- function(v, main = "", zlim = NULL, col = gray.colors(64, 1, 0)) {
  m <- matrix(v, 28)[, 28:1]
  if (is.null(zlim)) zlim <- range(m)
  image(1:28, 1:28, m, col = col, zlim = zlim, axes = FALSE, xlab = "", ylab = "",
        main = main, asp = 1)
}

#' Print a matrix with . for values <= 0 and X for values > 0
#' @param m matrix
#' @export
xo <- function(m) noquote(ifelse(m > 0, "X", "."))

#' Launch one of the tutorials
#' @param name "mnist-forest", "cnn-vs-forest" or "esm2-plumbing"
#' @export
run_module <- function(name = c("moving-data", "mnist-forest", "cnn-vs-forest", "esm2-plumbing")) {
  learnr::run_tutorial(match.arg(name), package = "lastML260")
}

sigma <- function() {
  structure(
    c(
      1, 0.78, 0.58, 0.76, 0.29, 0.28, 0.13, 0.78, 1, 0.65, 
      0.62, 0.28, 0.65, 0.21, 0.58, 0.65, 1, 0.39, 0.19, 0.36, 0.81, 
      0.76, 0.62, 0.39, 1, 0.24, 0.24, 0.07, 0.29, 0.28, 0.19, 0.24, 
      1, 0.38, 0.15, 0.28, 0.65, 0.36, 0.24, 0.38, 1, 0.26, 0.13, 0.21, 
      0.81, 0.07, 0.15, 0.26, 1
    ), 
    dim = c(7L, 7L), 
    dimnames = list(
      c("pb", "cu", "zn", "hg", "pb_diss", "cu_diss", "zn_diss"), 
      c("pb", "cu", "zn", "hg", "pb_diss", "cu_diss", "zn_diss")
    )
  )
}

fake_data <- function(p, n) {
  rvar(
    array(
      rnorm(n * p, mean = rep(1:p, each = n), sd = 1), 
      dim = c(n, p)
    )
  )  
}

# sigma <- sigma()
# x <- fake_data(ncol(sigma), 4000L)
# sample_from_copula(x, sigma)
sample_from_copula <- function(margin, sigma) {
  stopifnot(
    identical(names(margin), colnames(sigma)),
    identical(colnames(sigma), rownames(sigma))
  )
  
  p <- ncol(sigma)
  z <- rmvnorm(ndraws(margin), rep(0, p), sigma)
  z <- pnorm(z)
  ret <- purrr::map2(margin, as.data.frame(z), \(x, prob) quantile(x, probs = prob))
  ret <- do.call(cbind, ret)
  rvar(ret)
}
# Matrices of posterior draws (one column per parameter) are treated like data
# frames. Without these methods, a matrix is dispatched to the `numeric`
# methods, which pool all columns into one distribution. A matrix with a single
# column keeps using the `numeric` methods.

#' @export
bci.matrix <- function(x, ...) {
  if (ncol(x) == 1L) {
    return(NextMethod())
  }
  bci(as.data.frame(x), ...)
}


#' @export
ci.matrix <- function(x, ...) {
  if (ncol(x) == 1L) {
    return(NextMethod())
  }
  ci(as.data.frame(x), ...)
}


#' @export
equivalence_test.matrix <- function(x, ...) {
  if (ncol(x) == 1L) {
    return(NextMethod())
  }
  equivalence_test(as.data.frame(x), ...)
}


#' @export
estimate_density.matrix <- function(x, ...) {
  if (ncol(x) == 1L) {
    return(NextMethod())
  }
  estimate_density(as.data.frame(x), ...)
}


#' @export
eti.matrix <- function(x, ...) {
  if (ncol(x) == 1L) {
    return(NextMethod())
  }
  eti(as.data.frame(x), ...)
}


#' @export
hdi.matrix <- function(x, ...) {
  if (ncol(x) == 1L) {
    return(NextMethod())
  }
  hdi(as.data.frame(x), ...)
}


#' @export
map_estimate.matrix <- function(x, ...) {
  if (ncol(x) == 1L) {
    return(NextMethod())
  }
  map_estimate(as.data.frame(x), ...)
}


#' @export
p_direction.matrix <- function(x, ...) {
  if (ncol(x) == 1L) {
    return(NextMethod())
  }
  p_direction(as.data.frame(x), ...)
}


#' @export
p_map.matrix <- function(x, ...) {
  if (ncol(x) == 1L) {
    return(NextMethod())
  }
  p_map(as.data.frame(x), ...)
}


#' @export
p_significance.matrix <- function(x, ...) {
  if (ncol(x) == 1L) {
    return(NextMethod())
  }
  p_significance(as.data.frame(x), ...)
}


#' @export
rope.matrix <- function(x, ...) {
  if (ncol(x) == 1L) {
    return(NextMethod())
  }
  rope(as.data.frame(x), ...)
}


#' @export
describe_posterior.matrix <- function(posterior, ...) {
  if (ncol(posterior) == 1L) {
    return(NextMethod())
  }
  describe_posterior(as.data.frame(posterior), ...)
}



#' Test whether everything in the list evaluates to the same result.
#' @param xs List.
#' @param fun Function
#' @return Logical(1)
same = function(xs, fun) {
  length(unique(unlist(lapply(xs, fun)))) == 1
}

#' Optionally infill a vector with missing values using another vector (or a set of them)
#' to fill in the gaps by position.
#' @param ... Extra arguments which are going to be packed into a list.
#' @return Vector.
#' @export
infill = function(...) {
  x = list(...)
  if(length(x) == 1) {
    if(is.list(x[[1]])) {
      x <- x[[1]]
    }
  }
  stopifnot(length(x) > 0,
            "All inputs must be vectors" = same(x, is.vector),
            "All inputs not of equal length. Aborting!" = same(x, length))
  n = length(x)
  y = x[[1]]
  if(n == 1) {
    return(y)
  }
  i = is.na(y)
  for(j in 2:length(x)) {
    y[i] <- x[[j]][i]
    i <- is.na(y)
    if(all(!i)) {
      return(y)
    }
  }
  y
}

#' Given a named numeric vector, return another numeric vector
#' where all the like named values are combined.
#' @param x Numeric named vector which sums to one.
#' @param .default Character(1) name of category if missing.
#' @param .check_total Logical(1) whether to ensure total sums to unity.
#' @return Numeric named vector which sums to one.
#' @examples
#' combined_sum(c(a = 0.2, a = 0.3, b = 0.5)) # => c(a = 0.5, b = 0.5)
#' @export
combined_sum = function(x, .default = "uncategorized", .check_total = FALSE) {
  nm = names(x)
  if(is.null(nm)) {
    stop("Vector is missing name.")
  }
  if(.check_total) {
    stopifnot(sum(x) == 1)
  }
  nm[nm == ""] <- .default
  y = by(x, nm, sum)
  z = as.numeric(y)
  names(z) <- names(y)
  z
}

#' Test if x has length one.
#' @param x Vector.
is_scalar = function(x) {
  stopifnot(is.vector(x))
  length(x) == 1
}

#' Test if the thing being passed as an index is actually plausibly an index.
#' @param x Vector-like object such as igraph.es or igraph.vs or a number index or a character corresponding
#'   to the name of a vector.
#' @return Logical(1).
is_index = function(x) {
  inherits(x, "igraph.vs") || inherits(x, "igraph.es") || is.vector(x) && ((is.numeric(x) && all(x %% 1 == 0)) || is.character(x))
}

#' Test if a vector xs contains at least one of all the values of x.
#' @param xs Vector.
#' @param x Vector.
#' @return Logical(1).
#' @export
subset_in = function(xs, x) {
  all(x %in% xs)
}

#' Return the indexes which are within the bounds of the array.
#' @param i Integer
#' @param n Integer(1).
#' @return Integer.
in_bounds = function(i, n) {
  stopifnot(length(n) == 1, is.finite(n))
  i[i <= n]
}

#' Test whether a vector xs contains a subsequence of the values in x.
#' @param xs Vector.
#' @param x Vector.
#' @return Logical(1).
#' @examples
#' subseq_in(c("A", "D", "Z"), c("D", "Z")) # => TRUE
#' subseq_in(1:10, 3:8) # => TRUE
#' subseq_in(1:10, c(1L, 8L)) # => FALSE
#' @export
subseq_in = function(xs, x) {
  m = length(xs)
  n = length(x)
  if(m < n) {
    return(FALSE)
  }
  s = subset_in(xs, x)
  if(s && n == 1) {
    return(TRUE)
  }
  if(!s) {
    return(FALSE)
  }
  j = which(xs == x[1L])
  for(i in 2:n) {
    nj = length(j)
    if(nj == 0) {
      return(FALSE)
    }
    k = in_bounds(j+1L, m)
    j <- which(xs == x[i])
    if(!any(j %in% k)) {
      return(FALSE)
    }
  }
  TRUE
}

#' Ensure that a numeric vector sums to one and is always positive.
#' @param x Numeric.
#' @return Numeric which sums to 1.
#' @export
renormalize_simplex = function(x, eps = sqrt(.Machine$double.eps)) {
  stopifnot(all(!is.na(x) & x >= 0 - eps))
  x/sum(x)
}


#' Higher order set reducer.
#'
#' The original motivation for me was seeking a method of determining what the
#' differences were between the columns in ~40 tables.
#'
#' @param fun Function similar in function to union, intersect, setdiff and the like.
#' @return Function (x, group) => List where x and group are lists of equal size.
#' @seealso \code{\link{membership_summary}} for an example usage.
set_reduce = function(fun) {
  function(x, group) {
    gs = unique(group)
    sets = lapply(gs, function(g) {
      x[which(group == g)]
    })
    Reduce(fun, sets)
  }
}

#' Determine the number of consecutive trues before first false starting from the first entry.
#' @param x Logical.
#' @return Numeric(1) number of consecutive trues before first false.
sum_while_true = function(x) {
  stopifnot(is.logical(x))
  n = length(x)
  f = which(!x)
  if(length(f) == 0) {
    return(n)
  }
  if(f[1] == 1) {
    return(0)
  }
  f[1] - 1
}

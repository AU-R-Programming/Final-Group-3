#' Grow child models from the kept parents
#'
#' Adds each screened predictor that isn't already in a parent, one at a
#' time. Rows are not sorted or deduplicated yet.
#'
#' @param parents Integer matrix of kept models at d - 1, one model per row.
#' @param id_screening Integer vector of screened predictor positions.
#'
#' @return Integer matrix with one more column than `parents`.
#'
#' @noRd
grow_children <- function(parents, id_screening) {

  # Count the children first so the matrix can be preallocated
  n_parents <- nrow(parents)
  n_add <- rep(0L, n_parents)
  for(i in seq_len(n_parents)){
    n_add[i] <- sum(!(id_screening %in% parents[i, ]))
  }

  children <- matrix(NA_integer_, nrow = sum(n_add), ncol = ncol(parents) + 1L)

  row <- 0L
  for(i in seq_len(n_parents)){
    addable <- id_screening[!(id_screening %in% parents[i, ])]
    for(k in seq_along(addable)){
      row <- row + 1L
      children[row, ] <- c(parents[i, ], addable[k])
    }
  }

  children
}


#' Sort, deduplicate and order candidate rows
#'
#' Sorts the positions in each row, removes duplicate rows, then puts the
#' rows in lexicographic order (first column, then second, and so on).
#'
#' @param children Integer matrix from grow_children().
#'
#' @return Integer matrix of distinct, sorted rows in lexicographic order.
#'
#' @noRd
canonicalize <- function(children) {

  if(nrow(children) == 0L){
    return(children)
  }

  # Sort the positions within each row
  sorted <- children
  for(i in seq_len(nrow(children))){
    sorted[i, ] <- sort(children[i, ])
  }

  # Dedup has to happen before the m cap
  sorted <- sorted[!duplicated(sorted), , drop = FALSE]

  # Lexicographic order so the same seed always samples the same subsets
  by_column <- vector("list", ncol(sorted))
  for(k in seq_len(ncol(sorted))){
    by_column[[k]] <- sorted[, k]
  }
  row_order <- do.call(order, by_column)

  sorted[row_order, , drop = FALSE]
}


#' Apply the m cap
#'
#' Keeps every row if there's no cap or N_d <= m. Otherwise samples m rows
#' without replacement and keeps them in lexicographic order.
#'
#' @param candidates Integer matrix from canonicalize().
#' @param m `NULL` or a positive whole number.
#'
#' @return A list with `rows`, the kept candidate matrix, and `sampled`,
#'   `TRUE` if sampling happened.
#'
#' @noRd
cap_candidates <- function(candidates, m) {

  if(is.null(m) || nrow(candidates) <= m){
    return(list(rows = candidates, sampled = FALSE))
  }

  # Sorting the sampled row numbers keeps the rows in lexicographic order
  keep <- sort(sample.int(nrow(candidates), size = m))

  list(rows = candidates[keep, , drop = FALSE], sampled = TRUE)
}

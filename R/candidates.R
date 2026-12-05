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
#' without replacement and keeps them in lexicographic order. With
#' `weights`, rows are sampled with probability proportional to their
#' weights (the rank-weighted variant). Without them, every row is equally
#' likely.
#'
#' @param candidates Integer matrix from canonicalize().
#' @param m `NULL` or a positive whole number.
#' @param weights `NULL`, or a positive weight for each candidate row.
#'
#' @return A list with `rows`, the kept candidate matrix, `sampled`, `TRUE`
#'   if sampling happened, and `keep`, the kept row numbers of `candidates`.
#'
#' @noRd
cap_candidates <- function(candidates, m, weights = NULL) {

  if(is.null(m) || nrow(candidates) <= m){
    return(list(rows = candidates, sampled = FALSE,
                keep = seq_len(nrow(candidates))))
  }

  # Sorting the sampled row numbers keeps the rows in lexicographic order
  if(is.null(weights)){
    keep <- sort(sample.int(nrow(candidates), size = m))
  } else {
    keep <- sort(sample.int(nrow(candidates), size = m, prob = weights))
  }

  list(rows = candidates[keep, , drop = FALSE], sampled = TRUE, keep = keep)
}


#' Rank-based sampling weights for candidate rows
#'
#' Candidates haven't been scored when they're sampled, so each one gets the
#' rank of its best kept parent (rank 1 is the lowest score among the kept
#' parents). Its weight is 1 / rank^gamma, so gamma = 0 gives every row the
#' same weight and a larger gamma favors children of the best parents.
#'
#' @param candidates Integer matrix from canonicalize().
#' @param parents Integer matrix of the kept models at d - 1.
#' @param parent_scores Scores of the kept parents, in the same order.
#' @param gamma Single non-negative number.
#'
#' @return A numeric weight for each candidate row.
#'
#' @noRd
rank_weights <- function(candidates, parents, parent_scores, gamma) {

  parent_keys <- apply(parents, 1, paste, collapse = "-")
  parent_rank <- rank(parent_scores, ties.method = "min")

  best_rank <- rep(NA_real_, nrow(candidates))
  for(r in seq_len(nrow(candidates))){
    for(k in seq_len(ncol(candidates))){
      match_row <- match(paste(candidates[r, -k], collapse = "-"), parent_keys)
      if(!is.na(match_row)){
        best_rank[r] <- min(best_rank[r], parent_rank[match_row], na.rm = TRUE)
      }
    }
  }

  1 / best_rank^gamma
}

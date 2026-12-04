# Checks the spec's invariants 1 to 7 on a spider object.
# Invariants 1 to 4 are checked on every dimension that isn't NULL, including a
# dimension where every fit failed. Invariants 5 to 7 are only checked on
# completed dimensions. Invariant 8 is tested in test-reproducibility.R.
# Every problem found is collected, so one failure message lists all of them.
expect_spider_invariants <- function(fit) {
  tol <- fit$meta$tol
  depth <- fit$meta$completed_depth
  problems <- character(0)

  for(d in seq_along(fit$group)){
    rows <- fit$group[[d]]
    if(is.null(rows)){
      next
    }

    # 1. group[[d]] has exactly d columns
    if(ncol(rows) != d){
      problems <- c(problems, paste0("d = ", d, ": wrong number of columns (1)"))
    }

    # 2. One score for each row
    if(length(fit$criteria[[d]]) != nrow(rows)){
      problems <- c(problems, paste0("d = ", d, ": scores don't line up with rows (2)"))
    }

    # 3. Every row is strictly increasing
    increasing <- rep(FALSE, nrow(rows))
    for(r in seq_len(nrow(rows))){
      increasing[r] <- !is.unsorted(rows[r, ], strictly = TRUE)
    }
    if(!all(increasing)){
      problems <- c(problems, paste0("d = ", d, ": a row isn't strictly increasing (3)"))
    }

    # 4. No two rows are the same subset
    if(anyDuplicated(rows) > 0){
      problems <- c(problems, paste0("d = ", d, ": duplicate rows (4)"))
    }

    if(d > depth){
      next
    }

    selected <- fit$selected_group[[d]]

    # 5. Every selected index is a real row
    if(!all(selected >= 1 & selected <= nrow(rows))){
      problems <- c(problems, paste0("d = ", d, ": selected index out of range (5)"))
    }

    # 6. Every selected score is at or below the threshold plus the tolerance
    if(!all(fit$criteria[[d]][selected] <= fit$thresholds[d] + tol)){
      problems <- c(problems, paste0("d = ", d, ": selected score above the threshold (6)"))
    }

    # 7. Every model at d >= 2 has a kept parent at d - 1
    if(d >= 2){
      parents <- fit$group[[d - 1]][fit$selected_group[[d - 1]], , drop = FALSE]
      parent_keys <- apply(parents, 1, paste, collapse = "-")

      has_parent <- rep(FALSE, nrow(rows))
      for(r in seq_len(nrow(rows))){
        for(k in seq_len(d)){
          if(paste(rows[r, -k], collapse = "-") %in% parent_keys){
            has_parent[r] <- TRUE
          }
        }
      }
      if(!all(has_parent)){
        problems <- c(problems, paste0("d = ", d, ": a model has no kept parent (7)"))
      }
    }
  }

  expect(length(problems) == 0,
         paste("Invariants broken:", paste(problems, collapse = "; ")))
  invisible(fit)
}

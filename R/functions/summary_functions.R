## Weighted median ####
weighted_median <- function(
  x,
  weights
) {
  valid <- is.finite(x) &
    is.finite(weights) &
    weights > 0

  x <- x[valid]
  weights <- weights[valid]

  if (length(x) == 0) {
    return(NA_real_)
  }

  ordering <- order(x)

  x <- x[ordering]
  weights <- weights[ordering]

  cumulative_weight <- cumsum(weights)

  x[
    which(
      cumulative_weight >= sum(weights) / 2
    )[1]
  ]
}

## Safe weighted median ####
weighted_mean_safe <- function(
  x,
  weights
) {
  valid <- is.finite(x) &
    is.finite(weights) &
    weights > 0

  if (!any(valid)) {
    return(NA_real_)
  }

  weighted.mean(
    x[valid],
    weights[valid]
  )
}

## Weighted standard deviation ####
weighted_sd <- function(
  x,
  weights
) {
  valid <- is.finite(x) &
    is.finite(weights) &
    weights > 0

  x <- x[valid]
  weights <- weights[valid]

  if (length(x) < 2) {
    return(NA_real_)
  }

  center <- weighted.mean(
    x,
    weights
  )

  sqrt(
    sum(
      weights * (x - center)^2
    ) /
      sum(weights)
  )
}

## Weighted robust z score ####
weighted_robust_z <- function(
  x,
  weights
) {
  output <- rep(
    NA_real_,
    length(x)
  )

  valid <- is.finite(x) &
    x >= 0 &
    is.finite(weights) &
    weights > 0

  if (!any(valid)) {
    return(output)
  }

  transformed <- log1p(
    x[valid]
  )

  valid_weights <- weights[valid]

  center <- weighted_median(
    transformed,
    valid_weights
  )

  spread <- 1.4826 * weighted_median(
    abs(
      transformed - center
    ),
    valid_weights
  )

  if (!is.finite(spread) || spread == 0) {
    spread <- weighted_sd(
      transformed,
      valid_weights
    )
  }

  if (!is.finite(spread) || spread == 0) {
    output[valid] <- 0
    return(output)
  }

  output[valid] <- (
    transformed - center
  ) / spread

  output
}

## Weighted r squared ####
weighted_r_squared <- function(
  x,
  group,
  weights
) {
  valid <- is.finite(x) &
    !is.na(group) &
    is.finite(weights) &
    weights > 0

  x <- x[valid]
  group <- droplevels(
    factor(group[valid])
  )
  weights <- weights[valid]

  overall_mean <- weighted.mean(
    x,
    weights
  )

  total_ss <- sum(
    weights *
      (x - overall_mean)^2
  )

  if (!is.finite(total_ss) || total_ss == 0) {
    return(NA_real_)
  }

  fitted <- rep(
    NA_real_,
    length(x)
  )

  for (group_level in levels(group)) {
    in_group <- group == group_level

    fitted[in_group] <- weighted.mean(
      x[in_group],
      weights[in_group]
    )
  }

  within_ss <- sum(
    weights *
      (x - fitted)^2
  )

  1 - within_ss / total_ss
}


## Weighted multivariate R^2 ####
weighted_multivariate_r_squared <- function(
  x,
  group,
  weights
) {
  x <- as.matrix(x)

  valid <- apply(
    x,
    1,
    function(row) {
      all(is.finite(row))
    }
  ) &
    !is.na(group) &
    is.finite(weights) &
    weights > 0

  x <- x[valid, , drop = FALSE]
  group <- droplevels(
    factor(group[valid])
  )
  weights <- weights[valid]

  overall_means <- colSums(
    x * weights
  ) /
    sum(weights)

  total_ss <- sum(
    (
      x -
        matrix(
          overall_means,
          nrow = nrow(x),
          ncol = ncol(x),
          byrow = TRUE
        )
    )^2 *
      weights
  )

  fitted <- matrix(
    NA_real_,
    nrow = nrow(x),
    ncol = ncol(x)
  )

  for (group_level in levels(group)) {
    in_group <- group == group_level

    group_means <- colSums(
      x[in_group, , drop = FALSE] *
        weights[in_group]
    ) /
      sum(
        weights[in_group]
      )

    fitted[in_group, ] <- matrix(
      group_means,
      nrow = sum(in_group),
      ncol = ncol(x),
      byrow = TRUE
    )
  }

  within_ss <- sum(
    (x - fitted)^2 *
      weights
  )

  1 - within_ss / total_ss
}

## Weighted Ward clusters ####
weighted_ward_clusters <- function(
  x,
  weights,
  k = 3L
) {
  x <- as.matrix(x)
  weights <- as.numeric(weights)

  if (nrow(x) < k) {
    stop(
      "The number of cells must be at least as large as k."
    )
  }

  if (
    length(weights) != nrow(x) ||
      any(!is.finite(weights)) ||
      any(weights <= 0)
  ) {
    stop(
      "All clustering weights must be positive and finite."
    )
  }

  # Begin with each cell as its own cluster
  clusters <- lapply(
    seq_len(nrow(x)),
    function(i) i
  )

  centers <- lapply(
    seq_len(nrow(x)),
    function(i) x[i, ]
  )

  cluster_weights <- weights

  while (length(clusters) > k) {
    n_clusters <- length(clusters)

    best_i <- NA_integer_
    best_j <- NA_integer_
    best_cost <- Inf

    for (i in seq_len(n_clusters - 1L)) {
      for (j in seq.int(i + 1L, n_clusters)) {
        difference <- centers[[i]] -
          centers[[j]]

        merge_cost <- (
          cluster_weights[i] *
            cluster_weights[j] /
            (
              cluster_weights[i] +
                cluster_weights[j]
            )
        ) *
          sum(
            difference^2
          )

        if (merge_cost < best_cost) {
          best_cost <- merge_cost
          best_i <- i
          best_j <- j
        }
      }
    }

    combined_weight <-
      cluster_weights[best_i] +
      cluster_weights[best_j]

    combined_center <- (
      cluster_weights[best_i] *
        centers[[best_i]] +
        cluster_weights[best_j] *
        centers[[best_j]]
    ) /
      combined_weight

    clusters[[best_i]] <- c(
      clusters[[best_i]],
      clusters[[best_j]]
    )

    centers[[best_i]] <- combined_center
    cluster_weights[best_i] <- combined_weight

    clusters <- clusters[-best_j]
    centers <- centers[-best_j]
    cluster_weights <- cluster_weights[-best_j]
  }

  assignment <- integer(
    nrow(x)
  )

  for (cluster_number in seq_along(clusters)) {
    assignment[
      clusters[[cluster_number]]
    ] <- cluster_number
  }

  assignment
}




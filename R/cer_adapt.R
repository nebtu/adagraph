#' Adapt the trial design after the interim test
#'
#' @param design A cer_design object
#' @param weights New weights vector.
#'  Note that the length should be the same as in the prespecified design.
#'  For dropping hypotheses, set the according weights to 0 or use [cer_drop_hypotheses()].
#'  If named, automatically reordered to match the hypothesis order in the design.
#' @param transitions Adapted test matrix defining the graph for the closed test procedure to test the hypotheses.
#'  If named (via row/column names), automatically reordered to match the hypothesis order.
#' @param t adapted information fraction at which the first stage test occured.
#'  Note that this can now be a vector with a different value for different hypotheses or a single value.
#'  If a named vector, automatically reordered to match the hypothesis order.
#' @param correlation adapted correlation matrix.
#'  If named (via row/column names), automatically reordered to match the hypothesis order.
#' @param adapt_bounds Adapt the bounds for rejecting a hypotheses to keep the
#'   FWER with the new adaptations. If doing multiple adaptations, it is enough to
#'   adapt bounds only for the last one, or call `adapt_bounds()` manually
#'   after.
#'
#' @return An object of class cer_design, with the adaptations applied.
#' @export
#'
#' @details
#' For all adaptations, adapt_bounds needs to be used only once, with or after the
#' last adaptation. For this, either make sure that adapt_bounds is TRUE, or use
#' the `adapt_bounds()` function manually
#'
#' @examples
#' as <- function(x,t) 2-2*pnorm(qnorm(1-x/2)/sqrt(t))
#' design <- cer_design(
#'  correlation=rbind(H1=c(1, NA),
#'                    H2=c(NA, 1)),
#'  weights=c(2/3, 1/3),
#'  alpha=0.05,
#'  transitions=rbind(c(0, 1),
#'               c(1, 0)),
#'  alpha_spending=as,
#'  t=0.5
#' )
#'
#' design <- cer_interim_test(design, c(0.1, 0.02))
#'
#' design <- cer_adapt(design, weights = c(1/3, 2/3))
#' design
cer_adapt <- function(
  design,
  weights = NULL,
  transitions = NULL,
  t = NULL,
  correlation = NULL,
  adapt_bounds = TRUE
) {
  if (isTRUE(design[["final_test"]])) {
    cli::cli_abort(
      "A final test for this trial has already been done, the final results will not be changed without running the final test again.",
      class = "adagraph_already_final"
    )
  }
  if (!isTRUE(design[["interim_test"]])) {
    cli::cli_abort(
      "No interim test has been performed yet. Adaptations can only be applied once an interim test has been done.",
      class = "adagraph_no_interim"
    )
  }
  hyp_names <- design[["names"]]
  if (!is.null(weights)) {
    weights <- standardize_weights(weights, hyp_names)
  }
  if (!is.null(transitions)) {
    transitions <- standardize_transitions(
      transitions,
      hyp_names
    )
  }
  if (!is.null(t)) {
    allow_na <- if (!is.null(design[["keep_hyp"]])) {
      !design[["keep_hyp"]]
    } else {
      FALSE
    }
    t <- standardize_t(
      t,
      hyp_names,
      scalar_t = FALSE,
      allow_na = allow_na
    )
  }
  if (!is.null(correlation)) {
    correlation <- standardize_correlation(
      correlation,
      hyp_names,
      attr(design, "k")
    )
  }
  if (!is.null(weights)) {
    design[["ad_weights"]] <- weights
    names(design[["ad_weights"]]) <- names(design[["weights"]])
  } else if (all(is.null(design[["ad_weights"]]))) {
    design[["ad_weights"]] <- design[["weights"]]
  }
  if (!is.null(transitions)) {
    design[["ad_transitions"]] <- transitions
    colnames(design[["ad_transitions"]]) <- colnames(design[["transitions"]])
  } else if (is.null(design[["ad_transitions"]])) {
    design[["ad_transitions"]] <- design[["transitions"]]
  }
  if (!is.null(t)) {
    design[["ad_t"]] <- t
  } else if (is.null(design[["ad_t"]])) {
    #matches ad_transitionsatrix else
    design[["ad_t"]] <- design[["t"]]
  }
  if (!is.null(correlation)) {
    design[["ad_correlation"]] <- correlation
    dimnames(design[["ad_correlation"]]) <- dimnames(design[["correlation"]])
    #technically also connected components can change, this get's used in the
    #cer_adapt_bounds() function
    design[["ad_correlation_components"]] <- gMCPLite:::conn.comp(design[[
      "ad_correlation"
    ]])
  } else if (is.null(design[["ad_correlation"]])) {
    design[["ad_correlation"]] <- design[["correlation"]]
    design[["ad_correlation_components"]] <- design[["correlation_components"]]
  }

  if (!is.null(weights) || !is.null(transitions)) {
    int_hyp <- get_intersection_hypotheses(
      design[["ad_weights"]],
      design[["ad_transitions"]]
    )
    design[["ad_weights_matrix"]] <- int_hyp[["weights_matrix"]]
    colnames(design[["ad_weights_matrix"]]) <- colnames(design[[
      "weights_matrix"
    ]])
  } else if (is.null(design[["ad_weights_matrix"]])) {
    design[["ad_weights_matrix"]] <- design[["weights_matrix"]]
  }

  design[["adaptations"]] <- TRUE

  if (adapt_bounds) {
    design |> cer_adapt_bounds()
  } else {
    design[["ad_bounds_outdated"]] <- TRUE
    design
  }
}

#' Adapt a cer design by dropping hypotheses
#'
#' The weights of the dropped hypotheses are set to 0 and distributed according to the prespecified graph.
#' However, the time fraction is not adapted, this needs to be done manually if desired.
#'
#' @param design cer_design object
#' @param drop_hyp hypotheses that should be dropped, identified either by numbers or by their names
#' @param adapt_bounds Adapt the bounds for rejecting a hypotheses to keep the
#'   FWER with the new adaptations. If doing multiple adaptations, it is enough to
#'   adapt bounds only for the last one, or call `adapt_bounds()` manually
#'   after.
#'
#' @return design with specified hypotheses dropped
#' @export
#'
#' @examples
#' as <- function(x,t) 2-2*pnorm(qnorm(1-x/2)/sqrt(t))
#' design <- cer_design(
#'  correlation=rbind(H1=c(1, NA),
#'                    H2=c(NA, 1)),
#'  weights=c(2/3, 1/3),
#'  alpha=0.05,
#'  transitions=rbind(c(0, 1),
#'               c(1, 0)),
#'  alpha_spending=as,
#'  t=0.5)
#'
#' design <- cer_interim_test(design, c(0.1, 0.02))
#'
#' design <- cer_drop_hypotheses(design, 1)
#' design
cer_drop_hypotheses <- function(
  design,
  drop_hyp,
  adapt_bounds = TRUE
) {
  if (is.null(design[["keep_hyp"]])) {
    design[["keep_hyp"]] <- rep(TRUE, attr(design, "k"))
    names(design[["keep_hyp"]]) <- names(design[["weights"]])
  }
  if (is.character(drop_hyp)) {
    drop_hyp <- match(drop_hyp, names(design[["weights"]]))
  }

  if (any(!is.na(design[["ad_transitions"]]))) {
    transitions <- design[["ad_transitions"]]
  } else {
    transitions <- design[["transitions"]]
  }
  design[["keep_hyp"]][drop_hyp] <- FALSE
  if (all(!design[["keep_hyp"]])) {
    weights <- rep(0, nrow(transitions))
    transitions <- matrix(0, nrow = nrow(transitions), ncol = ncol(transitions))
  } else {
    hyp_index <- which(vapply(
      asplit(design[["hyp_matrix"]], 1),
      function(x) {
        all(x == as.integer(!(seq_along(design[["weights"]]) %in% drop_hyp)))
      },
      logical(1)
    ))

    if (!is.null(design[["ad_weights_matrix"]])) {
      weights <- design[["ad_weights_matrix"]][hyp_index, ]
    } else {
      weights <- design[["weights_matrix"]][hyp_index, ]
    }

    for (hyp in drop_hyp) {
      for (i in seq_len(dim(transitions)[1])) {
        if (transitions[hyp, i] == 1 && transitions[i, hyp] == 1) {
          # no transfer of weight is possible, if it is only transfered to the now obselete hypothesis
          transitions[i, ] <- 0
        } else {
          feedback_loop <- transitions[i, hyp] * transitions[hyp, i]
          # ^ amount of weight that "gets stuck", i.e. would get transfered back to the deleted hypothesis
          transitions[i, ] <- (transitions[i, ] +
            transitions[i, hyp] * transitions[hyp, ]) /
            (1 - feedback_loop)
        }
      }
      transitions[hyp, ] <- 0
      transitions[, hyp] <- 0
      diag(transitions) <- 0
    }
  }
  cer_adapt(
    design,
    weights = weights,
    transitions = transitions,
    adapt_bounds = adapt_bounds
  )
}

#' Adapt a cer design by dropping hypotheses, with a simplified strategy for redistributing weights
#'
#' The weights of the dropped hypotheses are set to 0 and distributed proportionally to the previous weight to the other hypotheses.
#' This means the weights "stay the same", they are only adapted to still sum up to 1.
#' Note that this method does not lead to an adapted graph that is coherent with the actual weight distribution, this may lead to problems down the line
#'
#' @param design cer_design object
#' @param hypotheses vector of booleans indicating for each hypotheses if it
#'   should be dropped. If named, automatically reordered to match the
#'   hypothesis order in the design.
#' @param adapt_bounds Adapt the bounds for rejecting a hypotheses to keep the
#'   FWER with the new adaptations. If doing multiple adaptations, it is enough to
#'   adapt bounds only for the last one, or call `adapt_bounds()` manually
#'   after.
#'
#' @return design with specified hypotheses dropped (so TRUE means the hypothesis is dropped)
#' @export
#'
#' @examples
#' as <- function(x,t) 2-2*pnorm(qnorm(1-x/2)/sqrt(t))
#' design <- cer_design(
#'  correlation=rbind(H1=c(1, NA),
#'                    H2=c(NA, 1)),
#'  weights=c(2/3, 1/3),
#'  alpha=0.05,
#'  transitions=rbind(c(0, 1),
#'               c(1, 0)),
#'  alpha_spending=as,
#'  t=0.5)
#'
#' design <- cer_interim_test(design, c(0.1, 0.02))
#'
#' design <- cer_alt_drop_hypotheses(design, c(TRUE, FALSE))
#' design
cer_alt_drop_hypotheses <- function(
  design,
  hypotheses,
  adapt_bounds = TRUE
) {
  if (!is.null(names(hypotheses))) {
    hypotheses <- standardize_named_vector(
      hypotheses,
      design[["names"]],
      "hypotheses"
    )
  }
  weights <- design[["weights"]]
  weights[hypotheses] <- 0
  weights <- weights / sum(weights)
  weights_matrix <- design[["weights_matrix"]]
  weights_matrix[, hypotheses] <- 0
  weights_matrix <- t(apply(weights_matrix, 1, function(row) {
    if (sum(row) == 0) {
      return(row)
    }

    row / sum(row)
  }))

  design[["keep_hyp"]] <- !hypotheses
  design[["ad_weights"]] <- weights
  design[["ad_weights_matrix"]] <- weights_matrix
  design[["adaptations"]] <- TRUE

  cer_adapt(design, adapt_bounds = adapt_bounds)
}

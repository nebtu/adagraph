#' Internal function for cer_design
#'
#' For documentation on how to generate cer_designs, see `cer_design()`.
#'
#' @param correlation,weights,alpha,transitions,alpha_spending,t,seq_bonf,names Same as
#' for `cer_design()`
#' @param alpha_interim the amount of alpha to be spent, calculated from (or
#'   same as) alpha_spending
#' @param class character, makes it possible to add subclasses
#' @param ... additional parameters, not used
#'
#' @return An object of class c("cer_design", "adagraph_design"), whith the
#' following elements (sometimes inherited from `new_adagraph_design()`:
#'
#'  * correlation: correlation matrix of the hypotheses, as given
#'  * weights: list of weights of the hypotheses, as given
#'  * alpha: overall FWER, as given
#'  * hyp_matrix: matrix of format #intersection-hypotheses x #hypotheses where
#'      each row specifies which hypothesis is part of the given intersection hypotheses
#'  * weights_matrix: same format as hyp_matrix, but each row specifies
#'      the weights of the hypotheses for the given intersection hypothesis
#'  * closed_matrix: each of the #hypothesis columns specifies which
#'      intersection hypotheses need to be tested to reject the given hypothesis
#'  * transitions: transition matrix of the graph, as given
#'  * alpha_interim: alpha to be spent as interim (already converted to double)
#'  * seq_bonf: as given
#'  * t: as given
#'  * bounds_1: matrix of same format as hyp_matrix, where each row gives the bounds for rejection of the intersection hypothesis at the first stage
#'  * bounds_2: same as bounds_1, but for rejection at the second stage according to the preplanned design
#'  * cJ1: values used for calculation of bounds_1, bounds_1 := cJ1 * weights (with rowwise multiplication)
#'  * cJ2: as cJ1, but for bounds_2
#'
#' @noRd
new_cer_design <- function(
  weights = double(),
  transitions = matrix(),
  alpha = double(),
  correlation = matrix(),
  alpha_interim = double(),
  alpha_spending = double(), #or function
  t = double(),
  seq_bonf = TRUE,
  names = NULL,
  ...,
  class = character()
) {
  design <- new_adagraph_design(
    correlation = correlation,
    weights = weights,
    alpha = alpha,
    transitions = transitions,
    class = c(class, "cer_design"),
    names = names
  )

  design[["alpha_interim"]] <- alpha_interim
  design[["alpha_spending"]] <- alpha_spending
  design[["seq_bonf"]] <- seq_bonf
  design[["t"]] <- t

  correlation_components <- design[["correlation_components"]]
  if (getOption("adagraph.use_future")) {
    rlang::check_installed(
      "future.apply",
      reason = "Use `options(\"adagraph.use_future\" = FALSE)` if you don't want to use the future.apply package."
    )
    boundslist <- future.apply::future_apply(
      design[["weights_matrix"]],
      1,
      function(weights) {
        cer_prep_bounds(
          correlation,
          weights,
          c(alpha_interim, alpha),
          t,
          conn = correlation_components
        )
      },
      future.seed = TRUE,
      future.globals = c(
        "correlation",
        "alpha_interim",
        "alpha",
        "t"
      ),
      future.packages = "adagraph"
    )
  } else {
    boundslist <- apply(
      design[["weights_matrix"]],
      1,
      function(weights) {
        cer_prep_bounds(
          correlation,
          weights,
          c(alpha_interim, alpha),
          t,
          conn = correlation_components
        )
      }
    )
  }

  k <- attr(design, "k")
  design[["bounds_1"]] <- t(vapply(boundslist, `[[`, numeric(k), "bounds_1"))
  colnames(design[["bounds_1"]]) <- names
  design[["bounds_2"]] <- t(vapply(boundslist, `[[`, numeric(k), "bounds_2"))
  colnames(design[["bounds_2"]]) <- names
  design[["cJ1"]] <- vapply(boundslist, `[[`, numeric(1), "cJ1")
  design[["cJ2"]] <- vapply(boundslist, `[[`, numeric(1), "cJ2")

  design
}


#' Make a new CER trial design
#'
#' Returns an object of class `cer_design`.
#' This can be used for clinical trials with potential adaptations that are controlled
#' for using the conditional error method.
#'
#' @param weights List of weights, measuring how important each hypothesis is
#' @param transitions Transition matrix describing the graph for the closed test procedure to test the hypotheses
#' @param graph Instead of weights and transitions, provide a [gMCPLite] or [graphicalMCP] graph object to define the testing procedure
#' @param correlation Correlation matrix describing the structure of the correlations
#'                    between the different hypotheses, use NA for uncorrelated
#' @param alpha Single number, measuring what total alpha should be spent on the FWER
#' @param alpha_spending either alpha spending function, taking parameters alpha
#'   (for overall spent alpha) and t (information fraction at interim test), or
#'   the amount of alpha to spend at interim as a double
#' @param t numeric between 0 and 1 specifing the planned time fraction for the interim test
#' @param seq_bonf to automatically reject hypotheses at the second stage if the sum of their PCER is greater 1
#' @param names optional names for the hypotheses
#'
#' If no names are provided in the `names` argument, the names of the `weights`
#' arguments are used. If that is also unnamed, the names `H1`, `H2`, etc. are
#' used.
#'
#' If `weights`, `transitions`, or `correlation` are named (via [names()] for vectors
#' or [rownames()]/[colnames()] for matrices), they are automatically reordered
#' to match the canonical hypothesis order determined as described above. An
#' error is raised if the names do not match the expected hypothesis names.
#'
#' @return An object of class `cer_design`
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
#' design
cer_design <- function(
  weights = NULL,
  transitions = NULL,
  graph = NULL,
  alpha = double(),
  correlation = NA,
  t = 1 / 2,
  alpha_spending = 0,
  seq_bonf = TRUE,
  names = NULL
) {
  std <- standardize_design_inputs(
    weights,
    transitions,
    graph,
    correlation,
    names
  )
  weights <- std[["weights"]]
  transitions <- std[["transitions"]]
  correlation <- std[["correlation"]]
  names <- std[["names"]]

  check_alpha(alpha)
  check_seq_bonf(seq_bonf)
  t <- standardize_t(t)
  alpha_interim <- resolve_alpha_spending(alpha_spending, alpha, t)

  new_cer_design(
    correlation = correlation,
    weights = weights,
    alpha = alpha,
    transitions = transitions,
    alpha_interim = alpha_interim,
    alpha_spending = alpha_spending,
    t = t,
    seq_bonf = seq_bonf,
    names = names
  )
}

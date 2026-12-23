standardize_design_inputs <- function(
  weights,
  transitions,
  graph,
  correlation = NULL,
  names,
  default_names = NULL,
  call = rlang::caller_env()
) {
  if (is.null(graph) && (is.null(weights) || is.null(transitions))) {
    cli::cli_abort(
      c(
        "Either {.arg graph} or {.arg weights} and {.arg transitions} must be given as not {.code NULL}."
      ),
      class = "adagraph_invalid_design_spec",
      call = call
    )
  } else if (!is.null(graph)) {
    weights_old <- weights
    transitions_old <- transitions
    if (inherits(graph, "initial_graph")) {
      weights <- graph[["hypotheses"]]
      transitions <- graph[["transitions"]]
    } else if (inherits(graph, "graphMCP")) {
      rlang::check_installed(
        "gMCPLite",
        reason = "gMCPLite is needed to parse gMCP or gMCPLite graphs."
      )
      weights <- gMCPLite::getWeights(graph)
      transitions <- gMCPLite::getMatrix(graph)
    } else {
      cli::cli_abort(
        c(
          "{.arg graph} must be a graph object by {.pkg gMCPLite}, {.pkg gMCP} (class {.cls graphMCP}) or {.pkg graphicalMCP} (class {.cls initial_graph}.)",
          "x" = "{.arg graph} has class {.cls {class(graph)}}."
        ),
        class = "adagraph_invalid_graph",
        call = call
      )
    }
    if (!is.null(weights_old) || !is.null(transitions_old)) {
      cli::cli_warn(
        c(
          "Argument {.arg graph} was given, overriding {.arg weights} and {.arg transitions}.",
          if (!is.null(weights_old)) {
            c("i" = "{.arg weights} given as {weights_old}")
          } else {
            NULL
          },
          if (!is.null(transitions_old)) {
            c("i" = "{.arg transition} given as {transitions_old}. ")
          } else {
            NULL
          }
        ),
        class = "adagraph_invalid_design_spec",
        call = call
      )
    }
  }

  k <- length(weights)
  if (!is.null(names)) {
    if (!rlang::is_character(names, n = k)) {
      cli::cli_abort(
        c(
          "{.var names} needs to be a character vector with exactly one name per hypothesis.",
          "x" = "{.var names} is {.obj_type_friendly {names}} of length {length(names)}.",
          "i" = "There are {k} hypotheses."
        ),
        class = "adagraph_invalid_names",
        call = call
      )

      if (any(x_names == "")) {
        cli::cli_abort(
          c(
            "{.arg {names}} has empty values",
            "x" = "Names has values {.val {names}}"
          ),
          class = "adagraph_invalid_names",
          call = call
        )
      }
      if (anyDuplicated(names)) {
        cli::cli_abort(
          c(
            "{.arg {names}} has duplicate values",
            "x" = "Duplicated: {.val {names[duplicated(names)]}}."
          ),
          class = "adagraph_invalid_names",
          call = call
        )
      }
    }
  }
  names <- resolve_hypothesis_names(
    names,
    weights,
    transitions,
    k = k,
    default = default_names
  )

  if (!is.null(correlation)) {
    correlation <- standardize_correlation(correlation, names, k, call = call)
  }

  weights <- standardize_weights(weights, names, call = call)
  transitions <- standardize_transitions(
    transitions,
    names,
    call = call
  )

  list(
    weights = weights,
    transitions = transitions,
    correlation = correlation,
    names = names
  )
}

standardize_weights <- function(weights, names, call = rlang::caller_env()) {
  if (!rlang::is_double(weights)) {
    cli::cli_abort(
      c(
        "{.var weights} needs to be a numeric with exactly one weight per hypothesis.",
        "x" = "{.var weights} is {.obj_type_friendly {weights}}."
      ),
      class = "adagraph_invalid_weights",
      call = call
    )
  }
  weights <- standardize_named_vector(weights, names, "weights", call = call)
  if (any(weights < 0) || sum(weights) > 1 + sqrt(.Machine$double.eps)) {
    cli::cli_abort(
      c(
        "{.var weights} needs to be nonnegative, with sum equal (or smaller than) one.",
        "x" = "{.var weights} is {.val {weights}}, with sum {sum(weights)}."
      ),
      class = "adagraph_invalid_weights",
      call = call
    )
  }

  weights
}

standardize_p_values <- function(
  p_values,
  names,
  allow_na = FALSE,
  call = rlang::caller_env()
) {
  if (!rlang::is_double(p_values) && (!allow_na || any(!is.na(p_values)))) {
    cli::cli_abort(
      c(
        "{.var p_values} needs to be numeric.",
        "x" = "{.var p_values} is {.obj_type_friendly {p_values}}."
      ),
      class = "adagraph_invalid_p_values",
      call = call
    )
  }

  p_values <- standardize_named_vector(
    p_values,
    names,
    "p_values",
    allow_na = allow_na,
    call = call
  )

  if (any(p_values > 1, na.rm = TRUE) || any(p_values < 0, na.rm = TRUE)) {
    cli::cli_abort(
      c(
        "{.var p_values} has to be numbers from 0 to 1",
        "x" = "{.var p_values} is {.val {p_values}}."
      ),
      class = "adagraph_invalid_p_values",
      call = call
    )
  }

  p_values
}

standardize_transitions <- function(
  transitions,
  names,
  call = rlang::caller_env()
) {
  if (!rlang::is_double(transitions)) {
    cli::cli_abort(
      c(
        "{.var transitions} needs to be a numeric.",
        "x" = "{.var transitions} is {.obj_type_friendly {transitions}}."
      ),
      class = "adagraph_invalid_transitions",
      call = call
    )
  }
  transitions <- standardize_named_matrix(
    transitions,
    names,
    "transitions",
    call = call
  )
  if (any(is.na(transitions))) {
    cli::cli_abort(
      c(
        "{.var transitions} can not contain NAs.",
      ),
      class = "adagraph_invalid_transitions",
      call = call
    )
  }
  eps <- sqrt(.Machine$double.eps)
  if (any(transitions < -eps) || any(transitions > 1 + eps)) {
    cli::cli_abort(
      c(
        "{.var transitions} needs to have entries between 0 and 1.",
        "x" = "{.var transitions} has entries {min(transitions)} to {max(transitions)}."
      ),
      class = "adagraph_invalid_transitions",
      call = call
    )
  }
  if (any(diag(transitions) > eps)) {
    cli::cli_abort(
      c(
        "The diagonal of {.var transitions} has to be 0.",
        "x" = "The diagonal is {.val {diag(transitions)}}."
      ),
      class = "adagraph_invalid_transitions",
      call = call
    )
  }
  row_sums <- rowSums(transitions)
  if (any(row_sums > 1 + eps)) {
    cli::cli_abort(
      c(
        "The rows of {.var transitions} have to sum to (or less than) 1.",
        "x" = "The row sums are {.val {row_sums}}."
      ),
      class = "adagraph_invalid_transitions",
      call = call
    )
  }
  transitions
}

standardize_correlation <- function(
  correlation,
  names,
  k,
  call = rlang::caller_env()
) {
  if (!is.null(correlation)) {
    if (rlang::is_na(correlation)) {
      correlation <- matrix(NA, nrow = k, ncol = k)
      diag(correlation) <- 1
    }
    correlation <- standardize_named_matrix(
      correlation,
      names,
      "correlation",
      call = call
    )
  }

  corr_check <- gMCPLite::checkCorrelation(correlation, returnMessage = TRUE)
  if (!rlang::is_true(corr_check)) {
    cli::cli_abort(
      c(
        "{.arg correlation} needs to be a valid correlation matrix",
        "x" = corr_check
      ),
      class = "adagraph_invalid_correlation",
      call = call
    )
  }
  for (comp in gMCPLite:::conn.comp(correlation)) {
    block <- correlation[comp, comp, drop = FALSE]
    if (anyNA(block)) {
      cli::cli_abort(
        c(
          "Correlations must be fully known within each connected group of hypotheses.",
          "x" = "Hypotheses {.val {names[comp]}} are connected via known correlations, but some pairwise correlations among them are {.val NA}."
        ),
        class = "adagraph_invalid_correlation",
        call = call
      )
    }
    min_ev <- min(eigen(block, symmetric = TRUE, only.values = TRUE)$values)
    if (min_ev < sqrt(.Machine$double.eps)) {
      cli::cli_abort(
        c(
          "{.arg correlation} must be positive definite within each connected group of hypotheses.",
          "x" = "Hypotheses {.val {names[comp]}} have smallest eigenvalue {signif(min_ev, 3)}."
        ),
        class = "adagraph_invalid_correlation",
        call = call
      )
    }
  }

  correlation
}


check_alpha <- function(alpha, call = rlang::caller_env()) {
  if (!rlang::is_scalar_double(alpha)) {
    cli::cli_abort(
      c(
        "{.var alpha} has to be numeric.",
        "x" = "{.var alpha} is {.obj_type_friendly {alpha}}."
      ),
      class = "adagraph_invalid_alpha",
      call = call
    )
  } else if (alpha <= 0 || alpha >= 1) {
    cli::cli_abort(
      c(
        "{.var alpha} has to strictly be between 0 and 1",
        "x" = "{.var alpha} is {alpha}."
      ),
      class = "adagraph_invalid_alpha",
      call = call
    )
  }
}

check_seq_bonf <- function(seq_bonf, call = rlang::caller_env()) {
  if (!rlang::is_bool(seq_bonf)) {
    cli::cli_abort(
      c(
        "{.var seq_bonf} has to be a boolean of length one.",
        "x" = "{.var seq_bonf}` is {.obj_type_friendly {seq_bonf}}."
      ),
      class = "adagraph_invalid_seq_bonf",
      call = call
    )
  }
}

standardize_t <- function(
  t,
  names = NULL,
  scalar_t = TRUE,
  allow_na = NULL,
  call = rlang::caller_env()
) {
  if (rlang::is_true(scalar_t)) {
    if (!rlang::is_scalar_double(t)) {
      cli::cli_abort(
        c(
          "{.var t} has to be numeric of length 1.",
          "x" = "{.var t} is {t}, with length {length(t)}",
          "i" = "Different time fractions for different hypotheses are only supported for adaptations, not for the initial design."
        ),
        class = "adagraph_invalid_t",
        call = call
      )
    }
  } else {
    if (!rlang::is_double(t)) {
      cli::cli_abort(
        c(
          "{.var t} needs to be a numeric.",
          "x" = "{.var t} is {.obj_type_friendly {t}}."
        ),
        class = "adagraph_invalid_t",
        call = call
      )
    }
    t <- standardize_named_vector(
      t,
      names,
      "t",
      allow_scalar = TRUE,
      allow_na = allow_na,
      call = call
    )
  }
  if (any(t < 0, na.rm = TRUE) || any(t > 1, na.rm = TRUE)) {
    cli::cli_abort(
      c(
        "{.var t} has to be a number from 0 to 1",
        "x" = "t is {t}."
      ),
      class = "adagraph_invalid_t",
      call = call
    )
  }

  t
}

#validate alpha_spending depending depending on outcome
#evaluation of function should only happen after validation of alpha and t
#therefore the validation of the outcome is separated
resolve_alpha_spending <- function(
  alpha_spending,
  alpha,
  t,
  call = rlang::caller_env()
) {
  if (
    !(rlang::is_function(alpha_spending) ||
      rlang::is_scalar_double(alpha_spending))
  ) {
    cli::cli_abort(
      c(
        "{.var alpha_spending} has to be a function or a single number.",
        "x" = "{.var alpha_spending} is {.obj_type_friendly {alpha_spending}}."
      ),
      class = "adagraph_invalid_alpha_spending",
      call = call
    )
  }

  if (rlang::is_function(alpha_spending)) {
    alpha_interim <- alpha_spending(alpha, t)
  } else {
    alpha_interim <- alpha_spending
  }

  if (
    !rlang::is_scalar_double(alpha_interim) ||
      alpha_interim < 0 ||
      alpha_interim >= alpha
  ) {
    cli::cli_abort(
      c(
        "The alpha spent at the interim has to be a single number from 0 to {.var alpha} ({alpha}).",
        "x" = "It resolved to {alpha_interim}.",
        "i" = "A number is interpreted as the absolute alpha spent at the interim (not a fraction of {.var alpha})."
      ),
      class = "adagraph_invalid_alpha_spending",
      call = call
    )
  }

  alpha_interim
}

#' Resolve hypothesis names from available sources
#'
#' Determines hypothesis names using the following priority:
#' 1. Explicit `names` parameter if provided
#' 2. Names from the `weights` vector if available
#' 3. Auto-generated names: H1, H2, ...
#'
#' @param names Explicit names (character vector or NULL)
#' @param weights Weights vector (may have names attribute)
#' @param k Number of hypotheses
#'
#' @return Character vector of hypothesis names
#' @noRd
resolve_hypothesis_names <- function(
  names,
  weights,
  transitions,
  k,
  default = NULL
) {
  if (!is.null(names)) {
    return(names)
  }
  if (!is.null(names(weights))) {
    return(names(weights))
  }
  if (is.matrix(transitions)) {
    m_names <- rownames(transitions) %||% colnames(transitions)
    if (!is.null(m_names)) return(m_names)
  }
  default %||% paste0("H", seq_len(k))
}

#' Standardize a named vector to match canonical hypothesis order
#'
#' If the vector is named, reorder it to match `expected_names`.
#' If unnamed, check that its length matches and return as-is.
#'
#' @param x A vector (numeric, logical, etc.)
#' @param expected_names Character vector of canonical hypothesis names
#' @param arg_name Name of the argument, for error messages
#' @param allow_scalar If TRUE, a scalar value passes through without name checking
#' @param allow_na Wether NAs are allowed in the vector, can also be a boolean
#'   vector of length `length(expected_names)`
#' @param call Caller environment for error reporting
#'
#' @return The vector, potentially reordered
#' @noRd
standardize_named_vector <- function(
  x,
  expected_names,
  arg_name,
  allow_scalar = FALSE,
  allow_na = FALSE,
  call = rlang::caller_env()
) {
  k <- length(expected_names)

  if (!is.atomic(x) || !is.null(dim(x))) {
    cli::cli_abort(
      c(
        "{.arg {arg_name}} must be a vector.",
        "x" = "{.arg {arg_name}} is {.obj_type_friendly {x}}."
      ),
      class = "adagraph_standardize_length",
      call = call
    )
  }

  if (!(allow_scalar && length(x) == 1)) {
    if (is.null(names(x))) {
      if (length(x) != k) {
        cli::cli_abort(
          c(
            "{.arg {arg_name}} must have length {k} (one per hypothesis).",
            "x" = "{.arg {arg_name}} has length {length(x)}.",
            "i" = "Hypotheses are: {.val {expected_names}}."
          ),
          class = "adagraph_standardize_length",
          call = call
        )
      }
    } else {
      # Named vector: validate names match expected set
      x_names <- names(x)

      if (anyDuplicated(x_names)) {
        cli::cli_abort(
          c(
            "{.arg {arg_name}} has duplicate names.",
            "x" = "Duplicated: {.val {x_names[duplicated(x_names)]}}."
          ),
          class = "adagraph_standardize_names",
          call = call
        )
      }

      if (any(x_names == "")) {
        cli::cli_abort(
          c(
            "{.arg {arg_name}} has a mix of named and unnamed elements.",
            "i" = "Either name all elements or none."
          ),
          class = "adagraph_standardize_names",
          call = call
        )
      }

      missing_names <- setdiff(expected_names, x_names)
      extra_names <- setdiff(x_names, expected_names)

      if (length(missing_names) > 0 || length(extra_names) > 0) {
        msg <- "{.arg {arg_name}} names do not match hypothesis names."
        details <- character()
        if (length(extra_names) > 0) {
          details <- c(details, "x" = "Unexpected: {.val {extra_names}}.")
        }
        if (length(missing_names) > 0) {
          details <- c(details, "x" = "Missing: {.val {missing_names}}.")
        }
        details <- c(details, "i" = "Expected: {.val {expected_names}}.")
        cli::cli_abort(
          c(msg, details),
          class = "adagraph_standardize_names",
          call = call
        )
      }

      x <- x[expected_names]
    }
  }

  if (any(is.na(x) & !allow_na)) {
    cli::cli_abort(
      c(
        "{.arg {arg_name}} includes {NA}s.",
        "i" = if (any(allow_na)) {
          "Only indices {.val {which(allow_na)}} can be {NA}s."
          #some indices are not allowed, else wouldn't throw error
        } else {
          "No {NA}s are allowed"
        }
      ),
      class = "adagraph_standardize_names",
      call = call
    )
  }

  x
}

#' Standardize a named matrix to match canonical hypothesis order
#'
#' If the matrix has row/column names, reorder both dimensions to match
#' `expected_names`. If unnamed, check dimensions and return as-is.
#'
#' @param m A matrix
#' @param expected_names Character vector of canonical hypothesis names
#' @param arg_name Name of the argument, for error messages
#' @param call Caller environment for error reporting
#' @param allow NAs to be part of the matrix (only single boolean allowed, not
#'   chekcing per entry)
#'
#' @return The matrix, potentially reordered
#' @noRd
standardize_named_matrix <- function(
  m,
  expected_names,
  arg_name,
  allow_na = FALSE,
  call = rlang::caller_env()
) {
  k <- length(expected_names)
  if (!is.matrix(m) || nrow(m) != k || ncol(m) != k) {
    cli::cli_abort(
      c(
        "{.arg {arg_name}} must be a {k} x {k} matrix (one row/column per hypothesis).",
        "x" = if (is.matrix(m)) {
          "{.arg {arg_name}} has dimensions {nrow(m)} x {ncol(m)}."
        } else {
          "{.arg {arg_name}} is {.obj_type_friendly {m}}."
        }
      ),
      class = "adagraph_standardize_length",
      call = call
    )
  }

  m_names <- rownames(m) %||% colnames(m)

  if (is.null(m_names)) {
    return(m)
  }

  # Named matrix: validate names match expected set
  if (anyDuplicated(m_names)) {
    cli::cli_abort(
      c(
        "{.arg {arg_name}} has duplicate row/column names.",
        "x" = "Duplicated: {.val {m_names[duplicated(m_names)]}}."
      ),
      class = "adagraph_standardize_names",
      call = call
    )
  }

  if (any(m_names == "")) {
    cli::cli_abort(
      c(
        "{.arg {arg_name}} has a mix of named and unnamed rows/columns.",
        "i" = "Either name all rows/columns or none."
      ),
      class = "adagraph_standardize_names",
      call = call
    )
  }

  missing_names <- setdiff(expected_names, m_names)
  extra_names <- setdiff(m_names, expected_names)

  if (length(missing_names) > 0 || length(extra_names) > 0) {
    msg <- "{.arg {arg_name}} row/column names do not match hypothesis names."
    details <- character()
    if (length(extra_names) > 0) {
      details <- c(details, "x" = "Unexpected: {.val {extra_names}}.")
    }
    if (length(missing_names) > 0) {
      details <- c(details, "x" = "Missing: {.val {missing_names}}.")
    }
    details <- c(details, "i" = "Expected: {.val {expected_names}}.")
    cli::cli_abort(
      c(msg, details),
      class = "adagraph_standardize_names",
      call = call
    )
  }

  # Ensure both dimensions are named before reordering
  rownames(m) <- m_names
  colnames(m) <- m_names
  m[expected_names, expected_names]
}


check_structure_names <- function(names_x, arg_name, n) {
  if (!rlang::is_character(names_x, n = n)) {
    cli::cli_abort(
      c(
        "{.arg {arg_name}} must be a character vector of length {n}.",
        "x" = "{.arg {arg_name}} is {.obj_type_friendly {names_x}} of length {length(names_x)}."
      ),
      class = "adagraph_invalid_trial_spec"
    )
  }
  if (any(names_x == "")) {
    cli::cli_abort(
      c(
        "{.arg {arg_name}} has empty values.",
        "x" = "Names are {.val {names_x}}."
      ),
      class = "adagraph_invalid_trial_spec"
    )
  }
  if (anyDuplicated(names_x) != 0) {
    cli::cli_abort(
      c(
        "{.arg {arg_name}} has duplicate values.",
        "x" = "Duplicated: {.val {names_x[duplicated(names_x)]}}."
      ),
      class = "adagraph_invalid_trial_spec"
    )
  }
}

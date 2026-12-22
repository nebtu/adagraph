test_that("example stays constant", {
  des <- make_example_trial()
  des[["alpha_spending"]] <- NULL
  expect_snapshot_value(des, style = "json2", tolerance = 1e-5)
})

test_that("same as multiarm design", {
  m <- rbind(
    H1 = c(0, 1 / 2, 1 / 2, 0),
    H2 = c(1 / 2, 0, 0, 1 / 2),
    H3 = c(0, 1, 0, 0),
    H4 = c(1, 0, 0, 0)
  )
  weights <- c(1 / 2, 1 / 2, 0, 0)
  t <- 0.5
  alpha <- 0.025
  as <- function(x, t) 2 - 2 * stats::pnorm(stats::qnorm(1 - x / 2) / sqrt(t))

  des <- trial_design(
    arms = 2,
    endpoints = 2,
    subgroups = 0,
    n_control = 35,
    n_arms = 35,
    weights = weights,
    t = t,
    alpha = alpha,
    transitions = m,
    alpha_spending = as,
    names = c("H1", "H2", "H3", "H4")
  )
  des_multiarm <- make_example_multiarm()

  #elements that are supposed to be different
  # and alpha_spending, because it's environment can be different
  ignore_trial <- c(
    "alpha_spending",
    "n_table",
    "names_arms",
    "names_endpoints",
    "names_subgroups",
    "hyp_assoc",
    "subgroups",
    "arms",
    "endpoints"
  )
  ignore_multiarm <- c(
    "alpha_spending",
    "controls",
    "treatment_assoc",
    "n_controls",
    "n_treatments"
  )

  expect_mapequal(
    des[!(names(des) %in% ignore_trial)],
    des_multiarm[!(names(des_multiarm) %in% ignore_multiarm)]
  )
})

test_that("more complicated subgroup structures work", {
  # tests for bugs with building the endpoint - subgroup correlation building,
  # where we had a bug earlier

  #fmt: skip
  n_table <- rbind(
    data.frame(arm = "control", G1 = FALSE, G2 = FALSE, n =  0),
    data.frame(arm = "control", G1 = FALSE, G2 = TRUE,  n = 10),
    data.frame(arm = "control", G1 = TRUE,  G2 = FALSE, n = 10),
    data.frame(arm = "control", G1 = TRUE,  G2 = TRUE,  n = 10),
    data.frame(arm = "A1",      G1 = FALSE, G2 = FALSE, n = 20),
    data.frame(arm = "A1",      G1 = FALSE, G2 = TRUE,  n = 30),
    data.frame(arm = "A1",      G1 = TRUE,  G2 = FALSE, n = 40),
    data.frame(arm = "A1",      G1 = TRUE,  G2 = TRUE,  n = 50),
    data.frame(arm = "A2",      G1 = FALSE, G2 = FALSE, n = 10),
    data.frame(arm = "A2",      G1 = FALSE, G2 = TRUE,  n = 10),
    data.frame(arm = "A2",      G1 = TRUE,  G2 = FALSE, n = 30),
    data.frame(arm = "A2",      G1 = TRUE,  G2 = TRUE,  n = 10)
  )
  names_arms <- c("A1", "A2")
  names_subgroups <- c("G1", "G2")
  as <- function(x, t) 2 - 2 * stats::pnorm(stats::qnorm(1 - x / 2) / sqrt(t))

  # Note that we only care about the correlation, not the bounds, hence the
  # simplistic weights
  design <- trial_design(
    arms = 2,
    endpoints = 1,
    subgroups = 2,
    n_table = n_table,
    weights = c(1, rep(0, 5)),
    t = 0.5,
    alpha = 0.025,
    alpha_spending = as,
    transitions = matrix(0, 6, 6),
    names_arms = names_arms,
    names_endpoints = "E1",
    names_subgroups = names_subgroups
  )

  corr <- get_subgroup_correlation(
    subgroups = 2,
    arms = 2,
    n_table = n_table,
    names_arms = names_arms,
    names_subgroups = names_subgroups
  )

  expect_equal(unname(design[["correlation"]]), corr)

  design[["alpha_spending"]] <- NULL
  expect_snapshot_value(design, style = "json2", tolerance = 1e-5)

  # Note that we only care about the correlation, not the bounds, hence the
  # simplistic weights
  # the reason this still takes a while to generate is that
  # gMCPLite::generateWeights() is quite slow with 16 hypotheses
  design <- trial_design(
    arms = 2,
    endpoints = 2,
    subgroups = 2,
    n_table = n_table,
    weights = c(1, rep(0, 11)),
    t = 0.5,
    alpha = 0.025,
    alpha_spending = as,
    transitions = matrix(0, 12, 12),
    names_arms = names_arms,
    names_endpoints = c("E1", "E2"),
    names_subgroups = names_subgroups
  )

  design[["alpha_spending"]] <- NULL
  expect_snapshot_value(design, style = "json2", tolerance = 1e-5)
})

# ---------------------------------------------------------------------------
# Preliminary "invalid design" checklist.
#
# These tests are speculatively derived *only* from the function
# documentation — they may not pass yet and may not match the error classes
# actually thrown. The goal is to document which designs *should* be rejected
# (and why) so that the validity checks can be aligned with this list.
# ---------------------------------------------------------------------------

test_that("Correct validation of trial_design", {
  # alpha must be a probability in (0, 1); 0, 1, or negative values leave
  # the closed test without a meaningful FWER bound
  expect_error(
    trial_design(
      arms = 2,
      n_control = 50,
      n_arms = c(50, 50),
      weights = c(0.5, 0.5),
      transitions = matrix(c(0, 1, 1, 0), nrow = 2),
      alpha = 0
    ),
    class = "adagraph_invalid_alpha"
  )
  expect_error(
    trial_design(
      arms = 2,
      n_control = 50,
      n_arms = c(50, 50),
      weights = c(0.5, 0.5),
      transitions = matrix(c(0, 1, 1, 0), nrow = 2),
      alpha = 1
    ),
    class = "adagraph_invalid_alpha"
  )
  expect_error(
    trial_design(
      arms = 2,
      n_control = 50,
      n_arms = c(50, 50),
      weights = c(0.5, 0.5),
      transitions = matrix(c(0, 1, 1, 0), nrow = 2),
      alpha = -0.05
    ),
    class = "adagraph_invalid_alpha"
  )

  # t is the fraction of patients assigned at interim; it must lie in
  # (0, 1). t = 0 or t = 1 make the "two-stage" design degenerate
  # (interim = end of trial), and t > 1 is impossible.
  expect_error(
    trial_design(
      arms = 1,
      n_control = 50,
      n_arms = 50,
      weights = 1,
      transitions = matrix(0),
      alpha = 0.025,
      t = -1
    ),
    class = "adagraph_invalid_t"
  )
  expect_error(
    trial_design(
      arms = 1,
      n_control = 50,
      n_arms = 50,
      weights = 1,
      transitions = matrix(0),
      alpha = 0.025,
      t = 1.5
    ),
    class = "adagraph_invalid_t"
  )

  # structural dimensions must be positive integers
  expect_error(
    trial_design(arms = 0, weights = NULL, alpha = 0.025),
    class = "adagraph_invalid_trial_spec"
  )
  expect_error(
    trial_design(
      arms = 2.5,
      n_control = 50,
      n_arms = 50,
      weights = c(0.5, 0.5),
      transitions = matrix(c(0, 1, 1, 0), nrow = 2),
      alpha = 0.025
    ),
    class = "adagraph_invalid_trial_spec"
  )
  expect_error(
    trial_design(
      arms = 1,
      endpoints = -1,
      n_control = 50,
      n_arms = 50,
      weights = 1,
      transitions = matrix(0),
      alpha = 0.025
    ),
    class = "adagraph_invalid_trial_spec"
  )
  expect_error(
    trial_design(
      arms = 1,
      endpoints = 1,
      subgroups = -1,
      n_control = 50,
      n_arms = 50,
      weights = 1,
      transitions = matrix(0),
      alpha = 0.025
    ),
    class = "adagraph_invalid_trial_spec"
  )

  # patient counts must be positive; a control of size 0 or a negative arm
  # size is not a valid trial
  expect_error(
    trial_design(
      arms = 1,
      n_control = 0,
      n_arms = 50,
      weights = 1,
      transitions = matrix(0),
      alpha = 0.025
    ),
    class = "adagraph_invalid_sample_size"
  )
  expect_error(
    trial_design(
      arms = 1,
      n_control = 50,
      n_arms = -10,
      weights = 1,
      transitions = matrix(0),
      alpha = 0.025
    ),
    class = "adagraph_invalid_sample_size"
  )
  # n_arms length must match the number of arms (after scalar recycling)
  expect_error(
    trial_design(
      arms = 3,
      n_control = 50,
      n_arms = c(50, 50),
      weights = c(1 / 3, 1 / 3, 1 / 3),
      transitions = matrix(0, nrow = 3, ncol = 3),
      alpha = 0.025
    ),
    class = "adagraph_standardize_length"
  )
  # n_table: every combination of arm and subgroup must be covered exactly
  # once, and all n must be non-negative (a missing row is an invalid design)
  expect_error(
    trial_design(
      arms = 1,
      endpoints = 1,
      subgroups = 1,
      n_table = data.frame(
        arm = c("control", "A1"),
        G1 = c(TRUE, TRUE),
        n = c(10, 10)
      ),
      # A1 patients with G1 = FALSE are never specified
      weights = rep(0, 2),
      transitions = matrix(0, 2, 2),
      alpha = 0.025
    ),
    class = "adagraph_invalid_sample_size"
  )
  # n_table with a negative size
  expect_error(
    trial_design(
      arms = 1,
      endpoints = 1,
      subgroups = 0,
      n_table = data.frame(arm = c("control", "A1"), n = c(-5, 50)),
      weights = 1,
      transitions = matrix(0),
      alpha = 0.025
    ),
    class = "adagraph_invalid_sample_size"
  )

  # weights must be non-negative; negative weight has no probabilistic
  # meaning in the MCP weights
  expect_error(
    trial_design(
      arms = 2,
      n_control = 50,
      n_arms = c(50, 50),
      weights = c(-0.5, 0.5),
      transitions = matrix(c(0, 1, 1, 0), nrow = 2),
      alpha = 0.025
    ),
    class = "adagraph_invalid_weights"
  )
  # number of weights must match the number of hypotheses
  expect_error(
    trial_design(
      arms = 2,
      n_control = 50,
      n_arms = c(50, 50),
      weights = c(0.5, 0.5, 0.5),
      transitions = matrix(c(0, 1, 1, 0), nrow = 2),
      alpha = 0.025
    ),
    class = "adagraph_standardize_length"
  )

  # dimensions must be square and match the number of hypotheses
  expect_error(
    trial_design(
      arms = 2,
      n_control = 50,
      n_arms = c(50, 50),
      weights = c(0.5, 0.5),
      transitions = matrix(0, nrow = 3, ncol = 3),
      alpha = 0.025
    ),
    class = "adagraph_standardize_matrix"
  )
  # transitions must be a probability matrix: rows should be non-negative
  # and sum to 1 (each hypothesis distributes its weight to others)
  expect_error(
    trial_design(
      arms = 2,
      n_control = 50,
      n_arms = c(50, 50),
      weights = c(0.5, 0.5),
      transitions = matrix(c(0, 2, 0.5, 0), nrow = 2),
      alpha = 0.025
    ),
    class = "adagraph_invalid_transitions"
  )

  # when weights/transitions are given together with a graph, the two
  # specifications conflict and one should be rejected (or a warning issued)
  expect_warning(
    trial_design(
      arms = 2,
      n_control = 50,
      n_arms = c(50, 50),
      weights = c(0.5, 0.5),
      transitions = matrix(c(0, 1, 1, 0), nrow = 2),
      graph = gMCPLite::createGraph(),
      alpha = 0.025
    ),
    class = "adagraph_invalid_design_spec"
  )

  # names (if provided) must match the number of hypotheses and be unique;
  # duplicate hypothesis names make the design ambiguous
  expect_error(
    trial_design(
      arms = 2,
      n_control = 50,
      n_arms = c(50, 50),
      weights = c(0.5, 0.5),
      transitions = matrix(c(0, 1, 1, 0), nrow = 2),
      alpha = 0.025,
      names = c("H1", "H1")
    ),
    class = "adagraph_invalid_names"
  )
  expect_error(
    trial_design(
      arms = 2,
      n_control = 50,
      n_arms = c(50, 50),
      weights = c(0.5, 0.5),
      transitions = matrix(c(0, 1, 1, 0), nrow = 2),
      alpha = 0.025,
      names = c("H1")
    ),
    class = "adagraph_invalid_names"
  )
  # names_arms / names_subgroups must match the counts and be unique
  expect_error(
    trial_design(
      arms = 2,
      n_control = 50,
      n_arms = c(50, 50),
      weights = c(0.5, 0.5),
      transitions = matrix(c(0, 1, 1, 0), nrow = 2),
      alpha = 0.025,
      names_arms = c("A1", "A1")
    ),
    class = "adagraph_invalid_names"
  )
  expect_error(
    trial_design(
      arms = 2,
      endpoints = 1,
      subgroups = 1,
      n_table = data.frame(
        arm = c("control", "A1", "A2"),
        G1 = TRUE,
        n = c(10, 10, 10)
      ),
      weights = rep(0, 4),
      transitions = matrix(0, nrow = 4, ncol = 4),
      alpha = 0.025,
      names_subgroups = c("G1", "G2") # two names for one subgroup
    ),
    class = "adagraph_invalid_names"
  )

  # the interim alpha returned by the spending function must lie in
  # (0, alpha) — spending more than the total alpha at interim is impossible
  spend_too_much <- function(alpha, t) alpha * 1.1
  expect_error(
    trial_design(
      arms = 1,
      n_control = 50,
      n_arms = 50,
      weights = 1,
      transitions = matrix(0),
      alpha = 0.025,
      alpha_spending = spend_too_much,
      t = 0.5
    ),
    class = "adagraph_invalid_alpha_spending"
  )
  # and a non-function, non-numeric alpha_spending should be rejected
  expect_error(
    trial_design(
      arms = 1,
      n_control = 50,
      n_arms = 50,
      weights = 1,
      transitions = matrix(0),
      alpha = 0.025,
      alpha_spending = "lansing",
      t = 0.5
    ),
    class = "adagraph_invalid_alpha_spending"
  )

  # documented to be rejected; included here for completeness since the
  # doc explicitly calls this out
  expect_error(
    trial_design(
      arms = 1,
      endpoints = 1,
      subgroups = 1,
      n_control = 50,
      n_arms = 50,
      weights = rep(0, 2),
      transitions = matrix(0, nrow = 2, ncol = 2),
      alpha = 0.025
    ),
    class = "adagraph_invalid_n"
  )
})

test_that("naming works as it should", {
  design <- trial_design(
    arms = 2,
    n_control = 50,
    n_arms = c(50, 50),
    weights = c(0.5, 0.5),
    transitions = matrix(c(0, 1, 1, 0), nrow = 2),
    alpha = 0.025
  )
  expect_equal(design$names, c("A1", "A2"))

  design <- trial_design(
    arms = 2,
    n_control = 50,
    n_arms = c(50, 50),
    weights = c(0.5, 0.5),
    transitions = matrix(c(0, 1, 1, 0), nrow = 2),
    alpha = 0.025,
    names = c("B1", "B2")
  )
  expect_equal(design$names, c("B1", "B2"))

  design <- trial_design(
    arms = 2,
    n_control = 50,
    n_arms = c(50, 50),
    weights = c(B1 = 0.5, B2 = 0.5),
    transitions = matrix(c(0, 1, 1, 0), nrow = 2),
    alpha = 0.025,
  )
  expect_equal(design$names, c("B1", "B2"))

  design <- trial_design(
    arms = 2,
    n_control = 50,
    n_arms = c(50, 50),
    weights = c(0.5, 0.5),
    transitions = matrix(
      c(0, 1, 1, 0),
      nrow = 2,
      dimnames = list(c("B1", "B2"))
    ),
    alpha = 0.025,
  )
  expect_equal(design$names, c("B1", "B2"))

  design <- trial_design(
    arms = 2,
    n_control = 50,
    n_arms = c(50, 50),
    weights = c(0.5, 0.5),
    transitions = matrix(c(0, 1, 1, 0), nrow = 2),
    alpha = 0.025,
    names_arms = c("B1", "B2")
  )
  expect_equal(design$names, c("B1", "B2"))
})

#' @title Rank-one diagnostic for a solve-or-guess fit
#'
#' @description
#' This function checks whether the solve-or-guess fit from
#' \code{\link{solve_or_guess}} is consistent with its core assumption: a
#' single solving probability per rater explains how often any two raters
#' agree. Under this assumption, each pair of raters' agreement rate should
#' be fully explained by a pair-specific chance baseline, determined by each
#' rater's own fitted guessing behavior, plus the product of their two
#' individual solving probabilities, with nothing else left over. Departure
#' from that structure is measured by a residual sum of squares (`T_obs`),
#' computed over rater pairs that share at least one rated item.
#'
#' The significance of `T_obs` is
#' assessed with a parametric bootstrap. Here we simulate fresh datasets from the
#' fitted model, refit the rank-one form, and recompute the residual each
#' time (`T_boot`). The p-value is `(1 + #{T_boot >= T_obs}) / (B + 1)`, so it
#' is never exactly 0; a small p-value
#' means the observed agreement pattern is not well explained by a single
#' solving probability per rater.
#'
#' Note that the chance baseline (`Pe`) is fixed from the original fit and is
#' not re-estimated on each simulated dataset, so the bootstrap does not
#' reflect the uncertainty in the fitted guessing behavior.
#'
#' @section A large p-value does not validate the fit:
#' The test can only detect misfit that changes the rank-one structure of the
#' agreement rates, and it can have little power even then. For example, if
#' some abstracts are so vague that all raters have to guess on them, the
#' raters fail together. The agreement rates can still look close to rank-one,
#' so the test will often not reject, even though the estimated solving
#' probabilities are too high. Mistakes that are shared by only two raters can
#' also be hard to detect. A large p-value should therefore be read as "no
#' misfit was detected", not as evidence that the model holds.
#'
#' The test needs more rater pairs than raters. When all raters have rated
#' overlapping items, this means at least four raters (e.g., one AI and three
#' humans).
#'
#' @references
#' Rohe, K., Krauska, A. N., Collins, G., Higgins, J., & Pustejovsky, J. (2026).
#' The solve or guess model: Validating automated systems against
#' heterogeneous human raters. Working paper.
#'
#' @param x An object of class `"sog"`, as returned by \code{\link{solve_or_guess}}.
#' @param B Number of parametric bootstrap replicates. Default `1000`.
#' @param seed Optional integer seed, set before bootstrapping, for reproducibility.
#' @param verbose Logical; print progress messages, including the valid-pairs/
#'   degrees-of-freedom summary. Default `TRUE`.
#'
#' @return An object of class `"sog_rank_one"`, a list with elements:
#' \tabular{lll}{
#'  \bold{T_obs} \tab \code{numeric} \tab the observed rank-one residual sum of squares, computed from the real data. \cr
#'  \bold{T_boot} \tab \code{numeric} \tab length-`B` vector of the residual recomputed from each parametric bootstrap replicate - the simulated null distribution that `T_obs` is compared against. \cr
#'  \bold{B} \tab \code{integer} \tab the number of bootstrap replicates used. \cr
#'  \bold{n_valid_pairs} \tab \code{integer} \tab number of rater pairs that share at least one rated item, and so contribute to `T_obs`/`T_boot`. \cr
#'  \bold{n_params} \tab \code{integer} \tab number of free parameters in the rank-one form (one solving probability per rater; the pair-specific chance baseline is fixed from the fit, not re-estimated). \cr
#'  \bold{df} \tab \code{integer} \tab `n_valid_pairs - n_params`. A non-positive value means there are no more valid pairs than parameters, so the rank-one form can fit the agreement rates exactly and the test cannot detect anything. A warning is given and `p_value` is `NA`. \cr
#'  \bold{p_value} \tab \code{numeric} \tab `(1 + #{T_boot >= T_obs}) / (B + 1)` - a small value means the observed agreement is not well explained by a single solving probability per rater. `NA` when `df <= 0`. \cr
#'  \bold{raters} \tab \code{character} \tab rater identifiers in the order used to build the underlying agreement matrix (system rater first, then the rest). \cr
#'  \bold{Pi} \tab \code{matrix} \tab each rater's fitted guess distribution (rows = raters, columns = answers, rows sum to 1). \cr
#'  \bold{Pe} \tab \code{matrix} \tab the pair-specific chance-agreement baseline used in the rank-one form. \cr
#' }
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # Simulated decisions from one AI and three humans, who each know the
#' # right answer for 75% of the studies and otherwise guess
#' set.seed(123)
#' truth <- sample(c("Include", "Exclude"), 300, replace = TRUE, prob = c(0.3, 0.7))
#' rate <- function() {
#'   guess <- sample(c("Include", "Exclude"), 300, replace = TRUE, prob = c(0.3, 0.7))
#'   ifelse(runif(300) < 0.75, truth, guess)
#' }
#' evaluations <- data.frame(
#'   item_id = paste0("study_", 1:300),
#'   gpt = rate(), human1 = rate(), human2 = rate(), human3 = rate()
#' )
#'
#' fit <- solve_or_guess(
#'   evaluations,
#'   system_rater_id = "gpt",
#'   reference_raters = c("human1", "human2", "human3"),
#'   B = 50
#' )
#'
#' rank_one_diagnostic(fit, B = 200)
#' }
rank_one_diagnostic <- function(x, B = 1000, seed = NULL, verbose = TRUE) {

  if (!inherits(x, "sog")) {
    stop("`x` must be an object of class 'sog', as returned by solve_or_guess().")
  }
  if (!is.null(seed)) set.seed(seed)

  # Rater order matches solve_or_guess(): system rater first, then the
  # reference raters in the order originally supplied to solve_or_guess()
  evaluations <- x$evaluations
  RATERS <- c(x$system_rater_id, x$reference_raters)
  m <- length(RATERS)

  # One column per rater. observed_mask records which (item, rater) cells were
  # actually rated, so the bootstrap can reproduce the same missingness pattern.
  wide <- tidyr::pivot_wider(evaluations, names_from = rater_id, values_from = evaluation) |>
    select(all_of(RATERS))
  observed_mask <- !is.na(as.matrix(wide))

  # Fraction of items where each pair of raters agree, ignoring items either
  # rater didn't rate.
  agreement_matrix <- function(W) {
    M <- matrix(1, m, m, dimnames = list(RATERS, RATERS))
    for (a in 1:m) for (b in 1:m) if (a != b) M[a, b] <- mean(W[[a]] == W[[b]], na.rm = TRUE)
    M
  }
  A_obs <- agreement_matrix(wide)

  # pairs with at least one overlapping item; NaN (no overlap) excluded
  valid_pairs <- upper.tri(A_obs) & !is.na(A_obs)
  # Just the m solving probabilities - Pe below is fixed from the fit, not a free parameter here.
  n_params <- m
  n_valid  <- sum(valid_pairs)
  df <- n_valid - n_params

  if (df <= 0) {
    warning(
      "Degrees of freedom are ", df, ": the rank-one form can fit the agreement rates exactly, ",
      "so the test cannot detect misfit. `p_value` will be NA.",
      call. = FALSE
    )
  }

  if (verbose) {
    message(sprintf(
      "Valid rater pairs (with overlap): %d / %d possible. Parameters: %d. Degrees of freedom: %d.",
      n_valid, choose(m, 2), n_params, df
    ))
  }

  # Each rater's fitted solving probability (the intercept term), converted
  # back off the logit scale - used as starting values for fit_rank_one() and
  # to simulate raters in the bootstrap below.
  fit <- x$fit
  p_hat <- stats::setNames(
    vapply(RATERS, function(r) {
      stats::plogis(fit$rater_ability$estimate[
        fit$rater_ability$rater_id == r & fit$rater_ability$parameter_id == "intercept"
      ])
    }, numeric(1)),
    RATERS
  )

  # Class prior: the fitted probability of each possible true answer.
  ev_levels <- sort(unique(fit$guessing_distribution$evaluation))
  d <- length(ev_levels)
  tau <- vapply(ev_levels, function(e) {
    fit$class_distribution$prior_prob[fit$class_distribution$evaluation == e][1]
  }, numeric(1))
  tau <- tau / sum(tau)

  # Each rater's fitted guess distribution over answers, renormalized to sum to 1.
  # Index columns by name (as.character), not by number: with numeric labels
  # such as 0/1, Pi[r, e] would read e as a column position.
  Pi <- matrix(0, m, d, dimnames = list(RATERS, as.character(ev_levels)))
  for (r in RATERS) {
    for (e in ev_levels) {
      Pi[r, as.character(e)] <- fit$guessing_distribution$probability[
        fit$guessing_distribution$rater_id == r & fit$guessing_distribution$evaluation == e
      ]
    }
  }
  Pi <- Pi / rowSums(Pi)

  # mu[a, ] is rater a's fitted marginal distribution over answers: solve
  # (prob p_a) gives the true answer's distribution (tau), guess gives Pi[a, ].
  mu <- outer(p_hat, tau) + (1 - p_hat) * Pi
  # Pe(a,b) = <mu^(a), mu^(b)> is the pair-specific chance-agreement baseline
  # (Corollary 2); one_minus_tau2 is the one factor shared by every pair.
  Pe <- mu %*% t(mu)
  one_minus_tau2 <- 1 - sum(tau^2)

  fit_rank_one <- function(A, p_init, valid) {
    init <- stats::qlogis(pmin(pmax(p_init, 1e-3), 1 - 1e-3))
    # Only the minimized residual is needed for T_obs/T_boot, so the fitted p's are discarded.
    stats::optim(init, function(par) {
      p <- stats::plogis(par)
      pred <- Pe + one_minus_tau2 * outer(p, p) # Corollary 2's rank-one form
      sum((A[valid] - pred[valid])^2)
    }, method = "BFGS")$value
  }

  # Observed T: fit the rank-one form to the real agreement matrix.
  n <- nrow(wide)
  T_obs <- fit_rank_one(A_obs, p_init = p_hat, valid = valid_pairs)

  # Simulate one dataset under the fitted model: draw a true answer per item,
  # then for each rater either "solve" it (copy the true answer) or "guess"
  # it from their own guess distribution. observed_mask reproduces the real
  # missingness pattern before recomputing agreement and refitting the
  # rank-one form, giving one draw of T under the null.
  sim_T <- function() {
    Y <- sample(d, n, replace = TRUE, prob = tau)
    R <- matrix(0L, n, m, dimnames = list(NULL, RATERS))
    for (a in 1:m) {
      solved <- stats::runif(n) < p_hat[a]
      R[, a] <- ifelse(solved, Y, sample(d, n, replace = TRUE, prob = Pi[a, ]))
    }
    R[!observed_mask] <- NA
    A <- matrix(1, m, m, dimnames = list(RATERS, RATERS))
    for (a in 1:m) for (b in 1:m) if (a != b) A[a, b] <- mean(R[, a] == R[, b], na.rm = TRUE)
    fit_rank_one(A, p_init = p_hat, valid = valid_pairs)
  }

  # Repeat B times to build the null distribution of T, then see how extreme
  # the observed value is relative to it.
  if (verbose) message(sprintf("Parametric bootstrap (B = %d)...", B))
  T_boot <- replicate(B, sim_T())
  p_value <- if (df > 0) (1 + sum(T_boot >= T_obs)) / (B + 1) else NA_real_

  out <- list(
    T_obs         = T_obs,
    T_boot        = T_boot,
    B             = B,
    n_valid_pairs = n_valid,
    n_params      = n_params,
    df            = df,
    p_value       = p_value,
    raters        = RATERS,
    Pi            = Pi,
    Pe            = Pe
  )
  class(out) <- "sog_rank_one"
  return(out)
}

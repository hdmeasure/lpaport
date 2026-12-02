#' Fix the order of latent profiles
#'
#' Class numbers returned by 'mclust' are arbitrary and may change whenever a
#' model is re-estimated. `lpa_order()` returns a permutation that puts the
#' classes in a reproducible order, so that "profile 2" keeps its meaning in
#' the deployed platform across recalibrations.
#'
#' @param fit An 'Mclust' object or a 'tidyLPA' result estimated with mclust.
#' @param by Ordering rule. `"mean"`: ascending average of the class means
#'   over all dimensions (profile 1 is the lowest). `"size"`: descending
#'   mixing proportion. `"reference"`: the permutation whose class means are
#'   closest (in summed squared distance) to `reference`.
#' @param reference For `by = "reference"`: a G x d matrix of profile means
#'   in the desired order (rows = profiles, columns = dimensions), or a
#'   previously exported model (file path or list from [lpa_read()]).
#' @param which For 'tidyLPA' results holding several models, the model to use.
#' @return An integer vector `perm`; `perm[j]` is the mclust class that becomes
#'   profile `j`. Pass it to [lpa_export()] as `order`.
#' @examplesIf requireNamespace("mclust", quietly = TRUE)
#' library(mclust)
#' fit <- Mclust(iris[, 1:4], G = 3, modelNames = "VVV", verbose = FALSE)
#' lpa_order(fit, by = "mean")
#' lpa_order(fit, by = "size")
#' # keep the profile order of an earlier calibration
#' earlier <- lpa_export(fit, order = "size")
#' lpa_order(fit, by = "reference", reference = earlier)
#' @export
lpa_order <- function(fit, by = c("mean", "size", "reference"),
                      reference = NULL, which = 1L) {
  by <- match.arg(by)
  fit <- as_mclust(fit, which)
  par <- mixture_params(fit)
  G <- par$G
  perm <- switch(by,
    mean = order(colMeans(par$mean)),
    size = order(-par$pro),
    reference = {
      if (is.null(reference)) stop("`reference` is required when by = \"reference\".", call. = FALSE)
      if (is.character(reference) || inherits(reference, "lpaport_model")) {
        ref_model <- if (is.character(reference)) lpa_read(reference) else reference
        if (!identical(ref_model$dims, par$dims)) {
          stop("Reference model dimensions differ from the fitted model.", call. = FALSE)
        }
        reference <- t(vapply(ref_model$classes, function(k) k$mean,
                              numeric(par$d)))
      }
      reference <- matrix(reference, ncol = par$d)
      if (nrow(reference) != G) {
        stop("`reference` must have one row per profile (", G, ").", call. = FALSE)
      }
      match_reference(par$mean, reference)
    }
  )
  structure(as.integer(perm), by = by)
}

# Assignment minimising summed squared distance between the fitted class
# means (d x G) and the reference profiles (G x d).
match_reference <- function(mu, reference) {
  G <- ncol(mu)
  cost <- outer(seq_len(G), seq_len(G), Vectorize(function(j, k) {
    sum((reference[j, ] - mu[, k])^2)
  }))                                     # cost[profile j, class k]
  if (G <= 8L) {
    perms <- all_permutations(G)
    total <- apply(perms, 1L, function(p) sum(cost[cbind(seq_len(G), p)]))
    return(perms[which.min(total), ])
  }
  warning("More than 8 profiles: using a greedy assignment.", call. = FALSE)
  perm <- integer(G)
  free <- rep(TRUE, G)
  for (step in seq_len(G)) {
    cand <- cost
    cand[perm > 0L, ] <- Inf
    cand[, !free] <- Inf
    idx <- which(cand == min(cand), arr.ind = TRUE)[1, ]
    perm[idx[1]] <- idx[2]
    free[idx[2]] <- FALSE
  }
  perm
}

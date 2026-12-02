#' Generate conformance test cases for a portable model
#'
#' Builds a set of inputs with the outputs every correct scorer must return.
#' Expected posteriors come from `predict()` in 'mclust' and expected
#' Mahalanobis distances from [stats::mahalanobis()], so they are independent
#' of the arithmetic in [lpa_score()]. The cases cover a typical member of
#' each profile, the least certain calibration cases, a random sample, and
#' extreme inputs that expose numerical underflow.
#'
#' @param fit The 'Mclust' object or 'tidyLPA' result that was exported.
#' @param model The exported model (`"lpaport_model"` or file path).
#' @param data Calibration data; defaults to the data stored in `fit`.
#' @param n_random Number of randomly drawn calibration cases.
#' @param n_borderline Number of least certain calibration cases.
#' @param file Path of the JSON file to write; `NULL` writes nothing.
#' @param raw_data For models with a preprocessing recipe: raw responses
#'   row-aligned with `data`. A sample of them is added as raw test cases whose
#'   expected dimension scores are the calibration scores themselves.
#' @param seed Random seed for drawing cases. The global seed is restored.
#' @param tolerance Tolerance written into the file for posterior probabilities.
#' @param which For 'tidyLPA' results holding several models, the model to use.
#' @return The test cases as a list (invisibly when `file` is given).
#' @examplesIf requireNamespace("mclust", quietly = TRUE)
#' library(mclust)
#' fit <- Mclust(iris[, 1:4], G = 3, modelNames = "VVV", verbose = FALSE)
#' model <- lpa_export(fit)
#' cases <- tempfile(fileext = ".json")
#' lpa_test_cases(fit, model, file = cases)
#' @export
lpa_test_cases <- function(fit, model, data = NULL, n_random = 30L,
                           n_borderline = 5L, file = NULL, seed = 2026L,
                           tolerance = 1e-8, raw_data = NULL, which = 1L) {
  mc <- as_mclust(fit, which)
  if (!inherits(model, "lpaport_model")) model <- lpa_read(model)
  par <- mixture_params(mc)
  perm <- vapply(model$classes, `[[`, integer(1), "mclust_class")
  dims <- model$dims
  d <- model$d
  G <- model$G

  X <- if (!is.null(data)) as_score_matrix(data, dims) else as_score_matrix(as.matrix(mc$data), dims)
  if (!is.null(raw_data)) {
    if (is.null(model$preprocess)) {
      stop("`raw_data` needs a model with a preprocessing recipe.", call. = FALSE)
    }
    raw_data <- as.data.frame(raw_data, optional = TRUE)
    if (nrow(raw_data) != nrow(X)) {
      stop("`raw_data` must be row-aligned with the data (", nrow(X), " rows).", call. = FALSE)
    }
    raw_data <- raw_data[stats::complete.cases(X), , drop = FALSE]
  }
  X <- X[stats::complete.cases(X), , drop = FALSE]
  pc <- mclust_posterior(mc, X, perm)
  conf <- apply(cbind(pc$post, pc$noise), 1L, max)

  if (exists(".Random.seed", envir = globalenv())) {
    old_seed <- get(".Random.seed", envir = globalenv())
    on.exit(assign(".Random.seed", old_seed, envir = globalenv()), add = TRUE)
  }
  set.seed(seed)

  # Cases whose decisions sit on a threshold (borderline confidence, or the
  # Mahalanobis distance that defines "atypical") are left out: there the
  # last bits of floating-point rounding legitimately decide the flag, and
  # different correct implementations may disagree.
  at_edge <- abs(conf - model$threshold) < 1e-6
  if (!is.null(model$region)) {
    map <- max.col(pc$post, ties.method = "first")
    d2 <- vapply(seq_len(nrow(X)), function(i) {
      k <- perm[map[i]]
      stats::mahalanobis(X[i, ], par$mean[, k], matrix(par$sigma[, , k], nrow = d))
    }, numeric(1))
    thr <- model$region$mahalanobis2_max
    at_edge <- at_edge | abs(d2 - thr) <= 1e-8 * max(1, abs(thr))
  }
  near <- function(i) at_edge[i]
  typical <- vapply(seq_len(G), function(j) {
    score <- pc$post[, j]
    score[at_edge] <- -Inf
    which.max(score)
  }, integer(1))
  cand_border <- setdiff(order(conf), which(near(seq_along(conf))))
  border <- utils::head(cand_border, n_borderline)
  pool <- setdiff(seq_len(nrow(X)), c(typical, border))
  pool <- pool[!near(pool)]
  random <- if (length(pool)) pool[sample.int(length(pool), min(n_random, length(pool)))] else integer(0)

  sd_max <- sqrt(apply(class_variances(par), 1L, max))
  extremes <- rbind(
    all_min = apply(X, 2L, min),
    all_max = apply(X, 2L, max),
    centre = colMeans(X),
    far_above = apply(X, 2L, max) + 6 * sd_max,
    far_below = apply(X, 2L, min) - 6 * sd_max
  )

  inputs <- rbind(X[typical, , drop = FALSE], X[border, , drop = FALSE],
                  X[random, , drop = FALSE], extremes)
  ids <- c(paste0("typical_profile_", seq_len(G)),
           paste0("borderline_", seq_along(border)),
           paste0("random_", seq_along(random)),
           rownames(extremes))

  expected_for <- function(x, post, nz) {
    best <- which.max(post)
    profile <- if (!is.null(nz) && nz > post[best]) 0L else best
    confidence <- max(post[best], nz)
    borderline <- confidence < model$threshold
    second <- NULL
    if (borderline && G > 1L) {
      second <- if (profile == 0L) best else order(-post)[2L]
    }
    expected <- list(posterior = I(unname(post)), noise = nz, profile = profile,
                     confidence = confidence, borderline = borderline,
                     second_profile = second)
    if (!is.null(model$region)) {
      k <- perm[best]
      d2 <- stats::mahalanobis(x, par$mean[, k], matrix(par$sigma[, , k], nrow = d))
      expected$out_of_range <- any(x < model$region$min | x > model$region$max)
      expected$atypical <- d2 > model$region$mahalanobis2_max
    }
    expected
  }
  ep <- mclust_posterior(mc, inputs, perm)
  cases <- lapply(seq_len(nrow(inputs)), function(i) {
    list(id = ids[i], input = as.list(stats::setNames(unname(inputs[i, ]), dims)),
         expected = expected_for(inputs[i, ], ep$post[i, ],
                                 if (is.null(ep$noise)) NULL else ep$noise[i]))
  })

  raw_cases <- NULL
  if (!is.null(model$preprocess)) {
    recipe <- model$preprocess
    names_in <- vapply(recipe$inputs, `[[`, character(1), "name")
    make <- function(id, raw, status, d_scores) {
      expected <- list(status = status)
      if (status == "ok") {
        m <- matrix(d_scores, nrow = 1L, dimnames = list(NULL, dims))
        p1 <- mclust_posterior(mc, m, perm)
        expected <- c(expected, list(dims = I(unname(d_scores))),
                      expected_for(m[1L, ], p1$post[1L, ], p1$noise))
      }
      list(id = id, raw = raw, expected = expected)
    }
    synth <- synthetic_raw(recipe)
    raw_cases <- lapply(names(synth), function(nm) {
      r <- run_raw_case(recipe, synth[[nm]], dims)
      make(paste0("synthetic_", nm), synth[[nm]], r$status, r$dims)
    })
    if (!is.null(raw_data)) {
      take <- unique(c(typical, border, random))
      raw_cases <- c(raw_cases, lapply(seq_along(take), function(j) {
        i <- take[j]
        raw <- lapply(stats::setNames(names_in, names_in), function(n) raw_data[[n]][i])
        make(paste0("calibration_", j), raw, "ok", unname(X[i, ]))
      }))
    }
  }

  out <- list(
    lpaport_test_cases = SCHEMA_VERSION,
    model = list(model_version = model$meta$model_version, dims = I(dims), G = G),
    tolerance = tolerance,
    cases = cases,
    raw_cases = raw_cases
  )
  if (!is.null(file)) {
    writeLines(jsonlite::toJSON(out, auto_unbox = TRUE, null = "null", na = "null",
                                digits = I(17), pretty = TRUE), file, useBytes = TRUE)
    return(invisible(out))
  }
  out
}

#' Run conformance test cases against the reference scorer
#'
#' The same check every scorer in another language should pass: the
#' posteriors must agree within the tolerance stated in the file and every
#' decision (profile, borderline flag, second profile, region flags) must
#' agree exactly.
#'
#' @param model An `"lpaport_model"` object or the path to a model file.
#' @param cases Test cases from [lpa_test_cases()] or the path to their file.
#' @return An object of class `"lpaport_conformance"`: a data frame with one
#'   row per case.
#' @examplesIf requireNamespace("mclust", quietly = TRUE)
#' library(mclust)
#' fit <- Mclust(iris[, 1:4], G = 3, modelNames = "VVV", verbose = FALSE)
#' model <- lpa_export(fit)
#' lpa_conform(model, lpa_test_cases(fit, model))
#' @export
lpa_conform <- function(model, cases) {
  if (!inherits(model, "lpaport_model")) model <- lpa_read(model)
  if (is.character(cases)) cases <- jsonlite::fromJSON(cases, simplifyVector = FALSE)
  tol <- num(cases$tolerance)
  same <- function(got, want) {
    if (is.null(want)) is.na(got) else isTRUE(got == unlist(want))
  }
  compare <- function(r, e) {
    p_got <- unlist(r[1L, paste0("p_", seq_len(model$G))])
    diff <- max(abs(p_got - num(e$posterior)))
    if (!is.null(e$noise)) diff <- max(diff, abs(r$p_noise - num(e$noise)))
    decisions <- same(r$profile, e$profile) && same(r$borderline, e$borderline) &&
      same(r$second_profile, e$second_profile) &&
      (is.null(e$out_of_range) || same(r$out_of_range, e$out_of_range)) &&
      (is.null(e$atypical) || same(r$atypical, e$atypical))
    list(diff = diff, decisions = decisions)
  }
  result <- function(id, diff, decisions) {
    data.frame(id = id, max_diff = diff, decisions_match = decisions,
               pass = diff <= tol && decisions, stringsAsFactors = FALSE)
  }
  rows <- lapply(cases$cases, function(cs) {
    x <- matrix(num(cs$input[model$dims]), nrow = 1L, dimnames = list(NULL, model$dims))
    r <- lpa_score(model, x, input = "dims", verify = FALSE)
    cm <- compare(r, cs$expected)
    result(cs$id, cm$diff, cm$decisions)
  })
  rows <- c(rows, lapply(cases$raw_cases, function(cs) {
    raw <- lapply(cs$raw, function(v) if (is.null(v)) NA_real_ else unlist(v))
    r <- lpa_score(model, as.data.frame(raw, optional = TRUE), input = "raw", verify = FALSE)
    e <- cs$expected
    if (r$status != e$status) return(result(cs$id, Inf, FALSE))
    if (e$status != "ok") return(result(cs$id, 0, is.na(r$profile)))
    cm <- compare(r, e)
    d_got <- unlist(r[1L, model$dims])
    result(cs$id, max(cm$diff, abs(d_got - num(e$dims))), cm$decisions)
  }))
  structure(do.call(rbind, rows), tolerance = tol,
            class = c("lpaport_conformance", "data.frame"))
}

#' @export
print.lpaport_conformance <- function(x, ...) {
  n_pass <- sum(x$pass)
  cat(sprintf("%d/%d cases passed (tolerance %g, largest difference %.3g)\n",
              n_pass, nrow(x), attr(x, "tolerance"), max(x$max_diff)))
  if (n_pass < nrow(x)) print(as.data.frame(x)[!x$pass, ], row.names = FALSE)
  invisible(x)
}

#' Check an exported model against the original fit
#'
#' Scores data with [lpa_score()] (which reads only the exported model) and
#' with `predict()` in 'mclust', and compares the posterior probabilities.
#'
#' @param fit The 'Mclust' object or 'tidyLPA' result that was exported.
#' @param model The exported model (`"lpaport_model"` or file path).
#' @param data Data to score; defaults to the data stored in `fit`.
#' @param which For 'tidyLPA' results holding several models, the model to use.
#' @return An object of class `"lpaport_check"` with the largest absolute
#'   difference in posteriors and the agreement of the assigned profiles.
#' @examplesIf requireNamespace("mclust", quietly = TRUE)
#' library(mclust)
#' fit <- Mclust(iris[, 1:4], G = 3, modelNames = "VVV", verbose = FALSE)
#' lpa_check(fit, lpa_export(fit))
#' @export
lpa_check <- function(fit, model, data = NULL, which = 1L) {
  mc <- as_mclust(fit, which)
  if (!inherits(model, "lpaport_model")) model <- lpa_read(model)
  perm <- vapply(model$classes, `[[`, integer(1), "mclust_class")
  X <- if (!is.null(data)) as_score_matrix(data, model$dims) else
    as_score_matrix(as.matrix(mc$data), model$dims)
  X <- X[stats::complete.cases(X), , drop = FALSE]
  ref <- mclust_posterior(mc, X, perm)
  got <- lpa_score(model, X, input = "dims")
  P <- as.matrix(got[, paste0("p_", seq_len(model$G))])
  diff <- max(abs(P - ref$post))
  if (!is.null(ref$noise)) diff <- max(diff, abs(got$p_noise - ref$noise))
  map_ref <- max.col(ref$post, ties.method = "first")
  map_got <- max.col(P, ties.method = "first")
  structure(list(n = nrow(X), max_abs_diff = diff,
                 agreement = mean(map_ref == map_got),
                 mclust_model = mc$modelName, G = model$G),
            class = "lpaport_check")
}

#' @export
print.lpaport_check <- function(x, ...) {
  cat(sprintf("lpaport vs mclust::predict, model %s with %d profiles, n = %d\n",
              x$mclust_model, x$G, x$n))
  cat(sprintf("  largest posterior difference: %.3g\n", x$max_abs_diff))
  cat(sprintf("  same assigned profile:        %.4f\n", x$agreement))
  invisible(x)
}

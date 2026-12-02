#' Classify new respondents with a portable model
#'
#' Reference scorer. It reads only the exported model (never the 'mclust'
#' object) and follows exactly the arithmetic that scorers in other languages
#' must follow:
#'
#' \preformatted{
#' z_k      = W_k (x - mean_k)                 (W_k = inverse Cholesky factor)
#' logdens_k = log(p_k) - 0.5 * (d log(2 pi) + log_det_k + sum(z_k^2))
#' logdens_0 = log(p_0) + log_density_0       (noise component, if present)
#' posterior = exp(logdens - max(logdens)) / sum(exp(logdens - max(logdens)))
#' }
#'
#' @param model An `"lpaport_model"` object or the path to a model file.
#' @param newdata Raw responses (if the model carries a preprocessing recipe;
#'   columns named after the recipe inputs) or dimension scores (data frame,
#'   matrix, or numeric vector, matched by name to the model dimensions when
#'   names are present).
#' @param input What `newdata` holds: `"raw"` responses or `"dims"` scores.
#'   Defaults to `"raw"` for models with a recipe and `"dims"` otherwise.
#' @param verify Run the self-check cases embedded in the model before
#'   scoring and stop if they fail.
#' @return A data frame with one row per respondent: `status` (`"ok"`,
#'   `"incomplete"`, or `"invalid"`), `profile` (0 = noise component), `label`, `confidence`,
#'   `borderline`, `second_profile` (only when borderline), `out_of_range`
#'   (a score outside the calibration range), `atypical` (Mahalanobis distance
#'   to the assigned profile above the calibration quantile), and the
#'   posterior probabilities `p_1`, ..., `p_G` (and `p_noise`). For raw input
#'   the dimension scores computed by the recipe and a `note` naming the
#'   offending variables are appended.
#' @examplesIf requireNamespace("mclust", quietly = TRUE)
#' library(mclust)
#' fit <- Mclust(iris[, 1:4], G = 3, modelNames = "VVV", verbose = FALSE)
#' model <- lpa_export(fit)
#' lpa_score(model, iris[c(1, 51, 101), 1:4])
#'
#' # a model with a preprocessing recipe scores raw responses
#' items <- paste0("I", 1:18)
#' category <- sapply(items, function(i) {
#'   1 + inquiry_sim[[paste0(i, "_reason")]] + 2 * inquiry_sim[[paste0(i, "_answer")]]
#' })
#' scores <- sapply(0:5, function(k) category[, 3 * k + 1:3] %*% c(1.2, 0.8, 1) / 3)
#' colnames(scores) <- c("PROBLEM", "QUESTION", "HYPOTHESIS",
#'                       "DESIGN", "ANALYSIS", "CONCLUSION")
#' fit2 <- Mclust(scores, G = 4, modelNames = "EEI", verbose = FALSE)
#' model2 <- lpa_export(fit2, preprocess = lpa_example_recipe(),
#'                      raw_data = inquiry_sim)
#' lpa_score(model2, inquiry_sim[1:3, ])
#' @export
lpa_score <- function(model, newdata, input = NULL, verify = TRUE) {
  if (!inherits(model, "lpaport_model")) model <- lpa_read(model)
  if (is.null(input)) input <- if (is.null(model$preprocess)) "dims" else "raw"
  input <- match.arg(input, c("raw", "dims"))
  if (input == "raw" && is.null(model$preprocess)) {
    stop("This model has no preprocessing recipe; supply dimension scores.", call. = FALSE)
  }
  if (verify) {
    chk <- lpa_selfcheck(model)
    if (!chk$pass) {
      stop("Model self-check failed (max difference ", format(chk$max_diff), "). ",
           "The model file is corrupted or was edited by hand.", call. = FALSE)
    }
  }
  if (input == "raw") {
    pre <- apply_recipe(model$preprocess, newdata, model$dims)
    x <- pre$dims
    status <- pre$status
  } else {
    x <- as_score_matrix(newdata, model$dims)
    status <- ifelse(stats::complete.cases(x), "ok", "incomplete")
  }
  n <- nrow(x)
  G <- model$G
  ok <- status == "ok"

  res <- if (any(ok)) score_core(model, x[ok, , drop = FALSE]) else NULL

  post <- matrix(NA_real_, n, G, dimnames = list(NULL, paste0("p_", seq_len(G))))
  if (any(ok)) post[ok, ] <- res$post
  out <- data.frame(
    status = status,
    profile = NA_integer_, label = NA_character_, confidence = NA_real_,
    borderline = NA, second_profile = NA_integer_,
    out_of_range = NA, atypical = NA,
    stringsAsFactors = FALSE
  )
  if (any(ok)) {
    out$profile[ok] <- res$profile
    out$label[ok] <- ifelse(res$profile == 0L, "noise",
                            model$profiles$label[pmax(res$profile, 1L)])
    out$confidence[ok] <- res$confidence
    out$borderline[ok] <- res$borderline
    out$second_profile[ok] <- res$second
    out$out_of_range[ok] <- res$out_of_range
    out$atypical[ok] <- res$atypical
  }
  out <- cbind(out, as.data.frame(post))
  if (!is.null(model$noise)) {
    out$p_noise <- NA_real_
    if (any(ok)) out$p_noise[ok] <- res$noise
  }
  if (input == "raw") {
    out <- cbind(out, as.data.frame(x, optional = TRUE), note = pre$note,
                 stringsAsFactors = FALSE)
  }
  out
}

# Arithmetic shared by lpa_score() and the self-check. x: complete n x d matrix.
score_core <- function(model, x) {
  n <- nrow(x)
  d <- model$d
  G <- model$G
  logdens <- matrix(0, n, G)
  quad <- matrix(0, n, G)
  for (k in seq_len(G)) {
    cl <- model$classes[[k]]
    D <- x - matrix(cl$mean, n, d, byrow = TRUE)
    Z <- if (model$form == "diagonal") D * matrix(cl$inv, n, d, byrow = TRUE) else
      D %*% t(cl$inv)
    quad[, k] <- rowSums(Z^2)
    logdens[, k] <- log(cl$proportion) - 0.5 * (d * log(2 * pi) + cl$log_det + quad[, k])
  }
  has_noise <- !is.null(model$noise)
  all_ld <- if (has_noise) cbind(logdens, log(model$noise$proportion) + model$noise$log_density)
            else logdens
  m <- apply(all_ld, 1L, max)
  w <- exp(all_ld - m)
  p <- w / rowSums(w)
  post <- p[, seq_len(G), drop = FALSE]
  noise <- if (has_noise) p[, G + 1L] else NULL

  best <- max.col(post, ties.method = "first")
  best_p <- post[cbind(seq_len(n), best)]
  profile <- if (has_noise) ifelse(noise > best_p, 0L, best) else best
  confidence <- if (has_noise) pmax(best_p, noise) else best_p
  borderline <- confidence < model$threshold

  post2 <- post
  post2[cbind(seq_len(n), best)] <- -Inf
  runner_up <- max.col(post2, ties.method = "first")
  second <- if (G > 1L) ifelse(profile == 0L, best, runner_up) else rep(NA_integer_, n)
  second <- ifelse(borderline, second, NA_integer_)

  if (is.null(model$region)) {
    out_of_range <- rep(NA, n)
    atypical <- rep(NA, n)
  } else {
    lo <- matrix(model$region$min, n, d, byrow = TRUE)
    hi <- matrix(model$region$max, n, d, byrow = TRUE)
    out_of_range <- rowSums(x < lo | x > hi) > 0
    atypical <- quad[cbind(seq_len(n), best)] > model$region$mahalanobis2_max
  }
  list(post = post, noise = noise, profile = as.integer(profile),
       confidence = confidence, borderline = borderline,
       second = as.integer(second), out_of_range = out_of_range,
       atypical = atypical)
}

#' Run the self-check cases embedded in a model file
#'
#' Checks the classification arithmetic and, when the model carries a
#' preprocessing recipe, the recipe as well.
#'
#' @param model An `"lpaport_model"` object or the path to a model file.
#' @param tolerance Largest acceptable absolute difference in posterior
#'   probabilities.
#' @return A list with `pass` and `max_diff`.
#' @examplesIf requireNamespace("mclust", quietly = TRUE)
#' library(mclust)
#' fit <- Mclust(iris[, 1:4], G = 3, modelNames = "VVV", verbose = FALSE)
#' lpa_selfcheck(lpa_export(fit))
#' @export
lpa_selfcheck <- function(model, tolerance = 1e-8) {
  if (!inherits(model, "lpaport_model")) model <- lpa_read(model)
  if (length(model$selfcheck) == 0L) return(list(pass = FALSE, max_diff = Inf))
  x <- do.call(rbind, lapply(model$selfcheck, `[[`, "input"))
  x <- matrix(x, ncol = model$d)
  res <- score_core(model, x)
  expected <- do.call(rbind, lapply(model$selfcheck, `[[`, "posterior"))
  diff <- max(abs(res$post - expected))
  if (!is.null(model$noise)) {
    diff <- max(diff, abs(res$noise - vapply(model$selfcheck, `[[`, numeric(1), "noise")))
  }
  if (!is.null(model$preprocess)) {
    for (s in model$preprocess$selfcheck) {
      r <- run_raw_case(model$preprocess, s$raw, model$dims)
      if (r$status != s$status) diff <- Inf
      else if (r$status == "ok") diff <- max(diff, abs(r$dims - s$dims))
    }
  }
  list(pass = is.finite(diff) && diff <= tolerance, max_diff = diff)
}

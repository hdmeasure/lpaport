#' Export a latent profile model to a portable JSON file
#'
#' Writes every quantity needed to classify new respondents into a JSON file
#' that can be scored in any language with elementary arithmetic. All matrix
#' algebra is done here: each class stores the inverse of the lower Cholesky
#' factor of its covariance matrix (or inverse standard deviations for
#' diagonal models) and the log-determinant, so a scorer only needs
#' matrix-vector products, `log()` and `exp()`. This covers all fourteen
#' 'mclust' covariance structures, univariate models, and models with a
#' uniform noise component.
#'
#' The file also embeds three self-check cases whose posteriors were computed
#' by 'mclust' itself. Scorers evaluate them on loading and refuse to run if
#' they disagree, which catches corrupted files and faulty implementations.
#'
#' @param fit An 'Mclust' object or a 'tidyLPA' result estimated with mclust.
#' @param file Path of the JSON file to write. `NULL` writes nothing.
#' @param order Profile order: an ordering rule passed to [lpa_order()]
#'   (`"mean"`, `"size"`) or a permutation vector returned by it.
#' @param labels,descriptions Optional character vectors, one per profile,
#'   in the final profile order.
#' @param borderline Confidence below which a classification is flagged as
#'   borderline and the second most likely profile is reported.
#' @param data Calibration data used to define the calibration region.
#'   Defaults to the data stored in `fit`.
#' @param region_quantile Quantile of the calibration Mahalanobis distances
#'   above which a new response is flagged as atypical.
#' @param model_version Version string of this calibration, e.g. `"1.0.0"`.
#' @param description Free text describing the model.
#' @param preprocess Optional [lpa_recipe()] describing how raw responses
#'   become the model dimensions.
#' @param raw_data Raw responses of the calibration respondents, row-aligned
#'   with the calibration data. When given, the recipe is applied to them and
#'   must reproduce the calibration dimension scores.
#' @param recipe_tolerance Largest acceptable absolute difference in that
#'   comparison.
#' @param which For 'tidyLPA' results holding several models, the model to use.
#' @param digits Significant digits written for numbers. The default, 17,
#'   reproduces every double exactly.
#' @return An object of class `"lpaport_model"` (invisibly when `file` is
#'   given), identical to what [lpa_read()] returns for the written file.
#' @examplesIf requireNamespace("mclust", quietly = TRUE)
#' library(mclust)
#' fit <- Mclust(iris[, 1:4], G = 3, modelNames = "VVV", verbose = FALSE)
#' path <- tempfile(fileext = ".json")
#' model <- lpa_export(fit, path, labels = c("Low", "Middle", "High"))
#' model
#' @export
lpa_export <- function(fit, file = NULL, order = "mean", labels = NULL,
                       descriptions = NULL, borderline = 0.70, data = NULL,
                       region_quantile = 0.999, model_version = "1.0.0",
                       description = NULL, preprocess = NULL, raw_data = NULL,
                       recipe_tolerance = 1e-8, which = 1L, digits = 17L) {
  mc <- as_mclust(fit, which)
  par <- mixture_params(mc)
  G <- par$G
  d <- par$d

  perm <- if (is.character(order)) lpa_order(mc, by = order) else as.integer(order)
  if (!setequal(perm, seq_len(G)) || length(perm) != G) {
    stop("`order` must be a permutation of 1:", G, ".", call. = FALSE)
  }
  if (is.null(labels)) labels <- paste("Profile", seq_len(G))
  if (length(labels) != G) stop("`labels` needs ", G, " entries.", call. = FALSE)
  if (!is.null(descriptions) && length(descriptions) != G) {
    stop("`descriptions` needs ", G, " entries.", call. = FALSE)
  }
  if (!is.numeric(borderline) || borderline <= 0 || borderline >= 1) {
    stop("`borderline` must lie strictly between 0 and 1.", call. = FALSE)
  }

  parts <- lapply(seq_len(G), function(k) chol_parts(par$sigma[, , k, drop = TRUE] |>
                                                       matrix(nrow = d)))
  diagonal <- all(vapply(seq_len(G), function(k) {
    is_diagonal(matrix(par$sigma[, , k], nrow = d))
  }, logical(1)))

  classes <- lapply(seq_len(G), function(j) {
    k <- perm[j]
    entry <- list(
      profile = j,
      mclust_class = k,
      proportion = par$pro[k],
      mean = I(par$mean[, k]),
      log_det = parts[[k]]$log_det
    )
    if (diagonal) {
      entry$inv_sd <- I(diag(parts[[k]]$inv))
    } else {
      W <- parts[[k]]$inv
      entry$inv_chol <- lapply(seq_len(d), function(r) I(W[r, ]))
    }
    entry
  })

  noise <- if (is.null(par$noise_pro)) NULL else
    list(proportion = par$noise_pro, log_density = par$noise_logdens)

  profiles <- lapply(seq_len(G), function(j) list(
    id = j, label = labels[j],
    description = if (is.null(descriptions)) NULL else descriptions[j],
    mclust_class = perm[j]
  ))

  recipe_check <- NULL
  if (!is.null(preprocess)) {
    if (!inherits(preprocess, "lpaport_recipe")) {
      stop("`preprocess` must be built with lpa_recipe().", call. = FALSE)
    }
    check_recipe(preprocess, par$dims)
    clash <- intersect(par$dims, reserved_names(G))
    if (length(clash)) {
      stop("Dimension name(s) reserved by the scorer output: ",
           paste(clash, collapse = ", "), call. = FALSE)
    }
    if (!is.null(raw_data)) {
      recipe_check <- verify_recipe(preprocess, raw_data, mc, par$dims, data,
                                    recipe_tolerance)
    }
  } else if (!is.null(raw_data)) {
    stop("`raw_data` is only used together with `preprocess`.", call. = FALSE)
  }

  # Calibration region and self-check cases.
  X <- if (!is.null(data)) as_score_matrix(data, par$dims) else {
    if (is.null(mc$data)) NULL else as_score_matrix(as.matrix(mc$data), par$dims)
  }
  region <- NULL
  sc_points <- NULL
  if (!is.null(X)) {
    X <- X[stats::complete.cases(X), , drop = FALSE]
    pc <- mclust_posterior(mc, X, perm)
    map <- max.col(pc$post, ties.method = "first")
    keep <- if (is.null(pc$noise)) rep(TRUE, nrow(X)) else
      apply(pc$post, 1L, max) >= pc$noise
    d2 <- vapply(seq_len(nrow(X)), function(i) {
      k <- perm[map[i]]
      stats::mahalanobis(X[i, ], par$mean[, k], matrix(par$sigma[, , k], nrow = d))
    }, numeric(1))
    region <- list(
      min = I(unname(apply(X, 2L, min))),
      max = I(unname(apply(X, 2L, max))),
      mahalanobis2_max = unname(stats::quantile(d2[keep], region_quantile)),
      quantile = region_quantile,
      n = nrow(X)
    )
    conf <- apply(pc$post, 1L, max)
    sc_points <- rbind(
      colMeans(X),
      X[which.min(conf), ],
      apply(X, 2L, max) + 6 * sqrt(apply(class_variances(par), 1L, max))
    )
  } else {
    centre <- drop(par$mean %*% (par$pro / sum(par$pro)))
    sd_max <- sqrt(apply(class_variances(par), 1L, max))
    sc_points <- rbind(centre, par$mean[, perm[1]], apply(par$mean, 1L, max) + 6 * sd_max)
  }
  colnames(sc_points) <- par$dims
  sc_post <- mclust_posterior(mc, sc_points, perm)
  selfcheck <- lapply(seq_len(nrow(sc_points)), function(i) list(
    input = I(unname(sc_points[i, ])),
    posterior = I(unname(sc_post$post[i, ])),
    noise = if (is.null(sc_post$noise)) NULL else sc_post$noise[i]
  ))

  raw <- list(
    lpaport = SCHEMA_VERSION,
    meta = list(
      model_version = model_version,
      description = description,
      created = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
      generator = paste0("lpaport ", utils::packageVersion("lpaport"), " (R)"),
      source = paste0("mclust ", utils::packageVersion("mclust")),
      mclust_model = par$model_name,
      n_calibration = if (is.null(mc$n)) NULL else mc$n,
      loglik = mc$loglik,
      bic = mc$bic,
      recipe_check = recipe_check
    ),
    dims = I(par$dims),
    preprocess = if (is.null(preprocess)) NULL else recipe_to_json(preprocess, par$dims),
    model = list(
      type = "gaussian_mixture",
      covariance_form = if (diagonal) "diagonal" else "full",
      classes = classes,
      noise = noise
    ),
    profiles = profiles,
    decision = list(borderline_threshold = borderline),
    region = region,
    selfcheck = selfcheck
  )

  json <- jsonlite::toJSON(raw, auto_unbox = TRUE, null = "null", na = "null",
                           digits = I(digits), pretty = TRUE)
  model <- normalize_model(jsonlite::fromJSON(json, simplifyVector = FALSE))
  if (!is.null(file)) {
    writeLines(json, file, useBytes = TRUE)
    return(invisible(model))
  }
  model
}

#' Read a portable latent profile model
#'
#' @param file Path to a JSON file written by [lpa_export()], or a JSON string.
#' @return An object of class `"lpaport_model"`.
#' @examplesIf requireNamespace("mclust", quietly = TRUE)
#' library(mclust)
#' fit <- Mclust(iris[, 1:4], G = 3, modelNames = "VVV", verbose = FALSE)
#' path <- tempfile(fileext = ".json")
#' lpa_export(fit, path)
#' lpa_read(path)
#' @export
lpa_read <- function(file) {
  raw <- jsonlite::fromJSON(file, simplifyVector = FALSE)
  normalize_model(raw)
}

#' Path to the JSON Schema of the model file
#'
#' @return File path of the JSON Schema (draft 2020-12) describing files
#'   written by [lpa_export()].
#' @examples
#' schema <- lpa_schema()
#' basename(schema)
#' @export
lpa_schema <- function() {
  system.file("schema", "lpaport-1.0.schema.json", package = "lpaport")
}

num <- function(x) as.numeric(unlist(x, use.names = FALSE))

# Column names of lpa_score() output that dimension names may not reuse.
reserved_names <- function(G) {
  c("status", "profile", "label", "confidence", "borderline", "second_profile",
    "out_of_range", "atypical", "note", "p_noise", paste0("p_", seq_len(G)))
}

# The recipe applied to the raw calibration responses must give back the
# dimension scores the model was estimated on.
verify_recipe <- function(recipe, raw_data, mc, dims, data, tolerance) {
  X <- if (!is.null(data)) as_score_matrix(data, dims) else {
    if (is.null(mc$data)) {
      stop("The fit carries no data; supply `data` to verify the recipe.", call. = FALSE)
    }
    as_score_matrix(as.matrix(mc$data), dims)
  }
  res <- apply_recipe(recipe, raw_data, dims)
  if (nrow(res$dims) != nrow(X)) {
    stop("`raw_data` has ", nrow(res$dims), " rows but the calibration data have ",
         nrow(X), "; they must be row-aligned.", call. = FALSE)
  }
  use <- stats::complete.cases(X)
  failed <- use & res$status != "ok"
  if (any(failed)) {
    stop("The recipe does not score ", sum(failed), " calibration respondent(s); ",
         "first problem (row ", which(failed)[1L], "): ", res$note[which(failed)[1L]],
         call. = FALSE)
  }
  diff <- max(abs(res$dims[use, , drop = FALSE] - X[use, , drop = FALSE]))
  if (!(diff <= tolerance)) {
    stop("The recipe does not reproduce the calibration scores (largest difference ",
         format(diff), ").", call. = FALSE)
  }
  list(n = sum(use), max_abs_diff = diff)
}

normalize_model <- function(raw) {
  fail <- function(...) stop("Invalid lpaport model file: ", ..., call. = FALSE)
  if (is.null(raw$lpaport)) fail("missing 'lpaport' version field.")
  if (sub("\\..*$", "", raw$lpaport) != sub("\\..*$", "", SCHEMA_VERSION)) {
    fail("schema version ", raw$lpaport, " is not supported (expected ", SCHEMA_VERSION, ").")
  }
  dims <- as.character(unlist(raw$dims))
  d <- length(dims)
  if (d < 1L) fail("no dimensions.")
  m <- raw$model
  if (!identical(m$type, "gaussian_mixture")) fail("model type must be 'gaussian_mixture'.")
  form <- m$covariance_form
  if (!form %in% c("diagonal", "full")) fail("unknown covariance_form '", form, "'.")
  classes <- lapply(m$classes, function(k) {
    mu <- num(k$mean)
    if (length(mu) != d) fail("class ", k$profile, " has a mean of wrong length.")
    inv <- if (form == "diagonal") num(k$inv_sd) else
      matrix(num(k$inv_chol), nrow = d, byrow = TRUE)
    if (length(inv) != if (form == "diagonal") d else d * d) {
      fail("class ", k$profile, " has a covariance factor of wrong size.")
    }
    list(profile = as.integer(k$profile), mclust_class = as.integer(k$mclust_class),
         proportion = num(k$proportion), mean = mu, inv = inv, log_det = num(k$log_det))
  })
  G <- length(classes)
  if (!identical(vapply(classes, `[[`, integer(1), "profile"), seq_len(G))) {
    fail("classes must be listed in profile order 1..", G, ".")
  }
  profiles <- data.frame(
    id = vapply(raw$profiles, function(p) as.integer(p$id), integer(1)),
    label = vapply(raw$profiles, function(p) as.character(p$label), character(1)),
    description = vapply(raw$profiles, function(p) {
      if (is.null(p$description)) NA_character_ else as.character(p$description)
    }, character(1)),
    stringsAsFactors = FALSE
  )
  noise <- if (is.null(m$noise)) NULL else
    list(proportion = num(m$noise$proportion), log_density = num(m$noise$log_density))
  region <- if (is.null(raw$region)) NULL else list(
    min = num(raw$region$min), max = num(raw$region$max),
    mahalanobis2_max = num(raw$region$mahalanobis2_max),
    quantile = num(raw$region$quantile), n = num(raw$region$n)
  )
  selfcheck <- lapply(raw$selfcheck, function(s) list(
    input = num(s$input), posterior = num(s$posterior),
    noise = if (is.null(s$noise)) NULL else num(s$noise)
  ))
  structure(list(
    version = raw$lpaport, meta = raw$meta, dims = dims, d = d, G = G,
    form = form, classes = classes, noise = noise, profiles = profiles,
    threshold = num(raw$decision$borderline_threshold), region = region,
    selfcheck = selfcheck,
    preprocess = if (is.null(raw$preprocess)) NULL else recipe_from_json(raw$preprocess)
  ), class = "lpaport_model")
}

#' @export
print.lpaport_model <- function(x, ...) {
  cat("<lpaport model> schema ", x$version, ", model version ",
      x$meta$model_version, "\n", sep = "")
  cat("  mclust model: ", x$meta$mclust_model, " (", x$form, " covariance), ",
      x$G, " profiles, ", x$d, " dimensions\n", sep = "")
  cat("  dimensions:  ", paste(x$dims, collapse = ", "), "\n", sep = "")
  if (!is.null(x$preprocess)) {
    cat("  preprocessing: ", length(x$preprocess$inputs), " raw inputs, ",
        length(x$preprocess$steps), " steps\n", sep = "")
  }
  if (!is.null(x$noise)) cat("  with uniform noise component\n")
  cat("  borderline below confidence ", x$threshold, "\n", sep = "")
  props <- vapply(x$classes, `[[`, numeric(1), "proportion")
  for (j in seq_len(x$G)) {
    cat(sprintf("  %d  %-30s  %.3f\n", j, x$profiles$label[j], props[j]))
  }
  invisible(x)
}

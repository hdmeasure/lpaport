#' Describe how raw responses become dimension scores
#'
#' A preprocessing recipe travels inside the model file, so that every scorer
#' turns raw responses into dimension scores in exactly the same way. A recipe
#' consists of declared raw inputs (with their allowed values and the rule for
#' missing answers) followed by steps applied in order.
#'
#' * `lpa_input()` declares one or more raw variables.
#' * `lpa_combine()` maps a tuple of variables to one value through a lookup
#'   table, e.g. the two tiers of a two-tier item to a partial credit
#'   category.
#' * `lpa_recode()` maps the values of one variable.
#' * `lpa_weighted_mean()` forms `sum(w * x) / sum(w)`.
#' * `lpa_standardize()` forms `(x - center) / scale`.
#' * `lpa_recipe()` assembles inputs and steps.
#'
#' A raw value that is absent, `NA`, or an empty string is replaced by the
#' input's `missing` value if one is declared; otherwise the respondent gets
#' status `"incomplete"`. A value that is not a number, is outside the
#' allowed values, or has no entry in a lookup table gives status
#' `"invalid"`, never a silent profile.
#'
#' @param name Character vector of raw variable names.
#' @param values Allowed values (exact match). Give either `values` or
#'   `min`/`max`.
#' @param min,max Allowed range, inclusive.
#' @param missing Value substituted for a missing answer; `NULL` means a
#'   missing answer makes the respondent incomplete.
#' @return `lpa_input()` returns a list of input declarations, the step
#'   functions return a step, and `lpa_recipe()` returns an object of class
#'   `"lpaport_recipe"`.
#' @examples
#' recipe <- lpa_recipe(
#'   inputs = lpa_input(c("q1_answer", "q1_reason", "q2"), values = c(0, 1),
#'                      missing = 0),
#'   lpa_combine("q1", c("q1_answer", "q1_reason"),
#'               rbind(c(0, 0, 1), c(0, 1, 2), c(1, 0, 3), c(1, 1, 4))),
#'   lpa_weighted_mean("score", c("q1", "q2"), c(1.5, 0.5))
#' )
#' @name lpa_recipe
NULL

#' @rdname lpa_recipe
#' @export
lpa_input <- function(name, values = NULL, min = NULL, max = NULL, missing = NULL) {
  if (!is.character(name) || !length(name) || any(!nzchar(name))) {
    stop("`name` must be a non-empty character vector.", call. = FALSE)
  }
  if (!is.null(values) && (!is.null(min) || !is.null(max))) {
    stop("Give either `values` or `min`/`max`, not both.", call. = FALSE)
  }
  for (v in list(values, min, max, missing)) {
    if (!is.null(v) && (!is.numeric(v) || any(!is.finite(v)))) {
      stop("`values`, `min`, `max`, and `missing` must be finite numbers.", call. = FALSE)
    }
  }
  if (length(min) > 1L || length(max) > 1L || length(missing) > 1L) {
    stop("`min`, `max`, and `missing` must be single numbers.", call. = FALSE)
  }
  lapply(name, function(n) {
    list(name = n, values = if (is.null(values)) NULL else as.numeric(values),
         min = min, max = max, missing = missing)
  })
}

#' @rdname lpa_recipe
#' @param output Name of the variable the step creates.
#' @param inputs Names of the variables the step reads.
#' @param table For `lpa_combine()`: a matrix with one column per input plus a
#'   last column with the resulting value.
#' @export
lpa_combine <- function(output, inputs, table) {
  table <- as.matrix(table)
  if (ncol(table) != length(inputs) + 1L || !is.numeric(table) || any(!is.finite(table))) {
    stop("`table` must be numeric with one column per input plus the result.", call. = FALSE)
  }
  keys <- apply(table[, seq_along(inputs), drop = FALSE], 1L, paste, collapse = "|")
  if (anyDuplicated(keys)) stop("`table` lists a combination twice.", call. = FALSE)
  list(op = "combine", output = output, inputs = as.character(inputs),
       table = unname(table))
}

#' @rdname lpa_recipe
#' @param input Name of the variable the step reads.
#' @param from,to Values to be replaced and their replacements.
#' @export
lpa_recode <- function(output, input, from, to) {
  if (length(from) != length(to) || !is.numeric(from) || !is.numeric(to) ||
      anyDuplicated(from) || any(!is.finite(c(from, to)))) {
    stop("`from` and `to` must be equal-length numeric vectors with unique `from`.",
         call. = FALSE)
  }
  list(op = "recode", output = output, input = as.character(input),
       from = as.numeric(from), to = as.numeric(to))
}

#' @rdname lpa_recipe
#' @param weights One weight per input.
#' @export
lpa_weighted_mean <- function(output, inputs, weights = rep(1, length(inputs))) {
  if (length(weights) != length(inputs) || !is.numeric(weights) ||
      any(!is.finite(weights)) || sum(weights) == 0) {
    stop("`weights` needs one finite number per input with a non-zero sum.", call. = FALSE)
  }
  list(op = "weighted_mean", output = output, inputs = as.character(inputs),
       weights = as.numeric(unname(weights)))
}

#' @rdname lpa_recipe
#' @param center,scale Centering and scaling constants.
#' @export
lpa_standardize <- function(output, input, center, scale) {
  if (!is.numeric(center) || !is.numeric(scale) || length(center) != 1L ||
      length(scale) != 1L || !is.finite(center) || !is.finite(scale) || scale <= 0) {
    stop("`center` must be finite and `scale` positive.", call. = FALSE)
  }
  list(op = "standardize", output = output, input = as.character(input),
       center = center, scale = scale)
}

#' @rdname lpa_recipe
#' @param ... Steps, in the order in which they are applied.
#' @export
lpa_recipe <- function(inputs, ...) {
  if (length(inputs) && !is.null(inputs[["name"]])) inputs <- list(inputs)
  # Accept a list of lpa_input() results as well as one combined list.
  flat <- list()
  for (el in inputs) {
    if (!is.null(el$name)) flat <- c(flat, list(el)) else flat <- c(flat, el)
  }
  steps <- list(...)
  recipe <- structure(list(inputs = flat, steps = steps), class = "lpaport_recipe")
  check_recipe(recipe)
  recipe
}

step_sources <- function(s) {
  if (s$op %in% c("combine", "weighted_mean")) s$inputs else s$input
}

check_recipe <- function(recipe, dims = NULL) {
  names_in <- vapply(recipe$inputs, `[[`, character(1), "name")
  if (!length(names_in)) stop("A recipe needs at least one input.", call. = FALSE)
  if (anyDuplicated(names_in)) {
    stop("Duplicated input name(s): ", paste(names_in[duplicated(names_in)], collapse = ", "),
         call. = FALSE)
  }
  defined <- names_in
  for (s in recipe$steps) {
    if (!isTRUE(s$op %in% c("combine", "recode", "weighted_mean", "standardize"))) {
      stop("Unknown preprocessing step '", s$op, "'.", call. = FALSE)
    }
    unknown <- setdiff(step_sources(s), defined)
    if (length(unknown)) {
      stop("Step '", s$output, "' reads undefined variable(s): ",
           paste(unknown, collapse = ", "), call. = FALSE)
    }
    if (s$output %in% defined) {
      stop("Step output '", s$output, "' is already defined.", call. = FALSE)
    }
    defined <- c(defined, s$output)
  }
  if (!is.null(dims)) {
    miss <- setdiff(dims, defined)
    if (length(miss)) {
      stop("The recipe does not produce the model dimension(s): ",
           paste(miss, collapse = ", "), call. = FALSE)
    }
  }
  invisible(TRUE)
}

# Grammar for numbers given as text; identical in every scorer.
NUMBER_PATTERN <- "^[+-]?([0-9]+(\\.[0-9]*)?|\\.[0-9]+)([eE][+-]?[0-9]+)?$"

# One raw column -> list(value, missing, invalid).
parse_column <- function(v) {
  n <- length(v)
  if (is.factor(v)) v <- as.character(v)
  value <- rep(NA_real_, n)
  invalid <- rep(FALSE, n)
  if (is.numeric(v)) {
    miss <- is.na(v)
    invalid <- !miss & !is.finite(v)
    value[!miss & !invalid] <- v[!miss & !invalid]
  } else if (is.character(v)) {
    s <- trimws(v)
    miss <- is.na(v) | !nzchar(s)
    good <- !miss & grepl(NUMBER_PATTERN, s)
    value[good] <- as.numeric(s[good])
    good[good] <- is.finite(value[good])
    invalid <- !miss & !good
    value[invalid] <- NA_real_
  } else {
    miss <- is.na(v)
    invalid <- !miss
  }
  list(value = value, missing = miss, invalid = invalid)
}

# Apply a recipe to raw data. Returns list(dims = n x d matrix, status, note).
apply_recipe <- function(recipe, raw, dims) {
  if (is.null(dim(raw))) {
    raw <- as.data.frame(as.list(raw), optional = TRUE, stringsAsFactors = FALSE)
  }
  raw <- as.data.frame(raw, optional = TRUE, stringsAsFactors = FALSE)
  names_in <- vapply(recipe$inputs, `[[`, character(1), "name")
  absent <- setdiff(names_in, names(raw))
  if (length(absent) == length(names_in)) {
    stop("New data contain none of the raw input variables (",
         paste(utils::head(names_in, 5L), collapse = ", "), ", ...).", call. = FALSE)
  }
  n <- nrow(raw)
  env <- list()
  bad <- rep("", n)
  gap <- rep("", n)
  add <- function(x, i, what) {
    x[i] <- ifelse(nzchar(x[i]), paste(x[i], what, sep = ", "), what)
    x
  }
  for (inp in recipe$inputs) {
    col <- if (inp$name %in% names(raw)) raw[[inp$name]] else rep(NA_real_, n)
    p <- parse_column(col)
    v <- p$value
    ok <- !p$missing & !p$invalid
    allowed <- rep(TRUE, n)
    if (!is.null(inp$values)) allowed <- v %in% inp$values
    if (!is.null(inp$min)) allowed <- allowed & v >= inp$min
    if (!is.null(inp$max)) allowed <- allowed & v <= inp$max
    out_of_domain <- ok & !(allowed %in% TRUE)
    inv <- p$invalid | out_of_domain
    if (any(inv)) {
      bad <- add(bad, inv, inp$name)
      v[inv] <- NA_real_
    }
    if (any(p$missing)) {
      if (is.null(inp$missing)) gap <- add(gap, p$missing, inp$name)
      else v[p$missing] <- inp$missing
    }
    env[[inp$name]] <- v
  }
  for (s in recipe$steps) {
    src <- step_sources(s)
    M <- matrix(vapply(src, function(nm) env[[nm]], numeric(n)), nrow = n)
    known <- stats::complete.cases(M)
    y <- rep(NA_real_, n)
    if (s$op == "weighted_mean") {
      y[known] <- drop(M[known, , drop = FALSE] %*% s$weights) / sum(s$weights)
    } else if (s$op == "standardize") {
      y[known] <- (M[known, 1L] - s$center) / s$scale
    } else {
      tab <- if (s$op == "recode") cbind(s$from, s$to) else s$table
      k <- ncol(tab) - 1L
      hit <- rep(NA_integer_, n)
      for (r in seq_len(nrow(tab))) {
        match_r <- known
        for (j in seq_len(k)) match_r <- match_r & (M[, j] == tab[r, j]) %in% TRUE
        hit[match_r] <- r
      }
      found <- known & !is.na(hit)
      y[found] <- tab[hit[found], k + 1L]
      lost <- known & is.na(hit)
      if (any(lost)) bad <- add(bad, lost, paste0("no rule for ", s$output))
    }
    env[[s$output]] <- y
  }
  D <- matrix(vapply(dims, function(nm) env[[nm]], numeric(n)), nrow = n,
              dimnames = list(NULL, dims))
  status <- ifelse(nzchar(bad), "invalid", ifelse(nzchar(gap), "incomplete", "ok"))
  note <- ifelse(status == "invalid", paste("invalid:", bad),
                 ifelse(status == "incomplete", paste("missing:", gap), NA_character_))
  D[status != "ok", ] <- NA_real_
  list(dims = D, status = status, note = note)
}

# Deterministic synthetic raw cases built from the declared inputs only, so
# that no respondent data are written into the model file.
synthetic_raw <- function(recipe) {
  domain <- lapply(recipe$inputs, function(i) {
    if (!is.null(i$values)) i$values else {
      lo <- if (is.null(i$min)) 0 else i$min
      hi <- if (is.null(i$max)) lo + 1 else i$max
      unique(c(lo, (lo + hi) / 2, hi))
    }
  })
  nm <- vapply(recipe$inputs, `[[`, character(1), "name")
  pick <- function(f) stats::setNames(as.list(vapply(seq_along(domain), function(j) f(domain[[j]], j),
                                                     numeric(1))), nm)
  cases <- list(
    first_values = pick(function(v, j) v[1L]),
    last_values = pick(function(v, j) v[length(v)]),
    cycle_1 = pick(function(v, j) v[(j - 1L) %% length(v) + 1L]),
    cycle_2 = pick(function(v, j) v[(2L * j) %% length(v) + 1L]),
    cycle_3 = pick(function(v, j) v[(j %/% 2L) %% length(v) + 1L])
  )
  missing_one <- cases$cycle_1
  missing_one[[1L]] <- NA_real_
  invalid_one <- cases$cycle_1
  invalid_one[[1L]] <- max(domain[[1L]]) + 1000
  has_domain <- !is.null(recipe$inputs[[1L]]$values) || !is.null(recipe$inputs[[1L]]$max)
  cases$first_missing <- missing_one
  if (has_domain) cases$first_invalid <- invalid_one
  cases
}

# One raw case (named list) -> list(status, dims or NULL).
run_raw_case <- function(recipe, case, dims) {
  res <- apply_recipe(recipe, as.data.frame(case, optional = TRUE), dims)
  list(status = res$status, dims = if (res$status == "ok") unname(res$dims[1L, ]) else NULL)
}

# JSON representation (vectors kept as arrays).
recipe_to_json <- function(recipe, dims) {
  inputs <- lapply(recipe$inputs, function(i) {
    out <- list(name = i$name)
    if (!is.null(i$values)) out$values <- I(i$values)
    if (!is.null(i$min)) out$min <- i$min
    if (!is.null(i$max)) out$max <- i$max
    if (!is.null(i$missing)) out$missing <- i$missing
    out
  })
  steps <- lapply(recipe$steps, function(s) {
    switch(s$op,
      combine = list(op = s$op, output = s$output, inputs = I(s$inputs),
                     table = lapply(seq_len(nrow(s$table)), function(r) I(s$table[r, ]))),
      recode = list(op = s$op, output = s$output, input = s$input,
                    from = I(s$from), to = I(s$to)),
      weighted_mean = list(op = s$op, output = s$output, inputs = I(s$inputs),
                           weights = I(s$weights)),
      standardize = list(op = s$op, output = s$output, input = s$input,
                         center = s$center, scale = s$scale))
  })
  checks <- lapply(synthetic_raw(recipe), function(cs) {
    r <- run_raw_case(recipe, cs, dims)
    list(raw = cs, status = r$status, dims = if (is.null(r$dims)) NULL else I(r$dims))
  })
  list(inputs = inputs, steps = steps, selfcheck = unname(checks))
}

# Parsed JSON -> recipe object plus its self-check cases.
recipe_from_json <- function(p) {
  inputs <- lapply(p$inputs, function(i) {
    list(name = as.character(i$name),
         values = if (is.null(i$values)) NULL else num(i$values),
         min = if (is.null(i$min)) NULL else num(i$min),
         max = if (is.null(i$max)) NULL else num(i$max),
         missing = if (is.null(i$missing)) NULL else num(i$missing))
  })
  steps <- lapply(p$steps, function(s) {
    chr <- function(x) as.character(unlist(x))
    switch(as.character(s$op),
      combine = lpa_combine(s$output, chr(s$inputs), do.call(rbind, lapply(s$table, num))),
      recode = lpa_recode(s$output, s$input, num(s$from), num(s$to)),
      weighted_mean = lpa_weighted_mean(s$output, chr(s$inputs), num(s$weights)),
      standardize = lpa_standardize(s$output, s$input, num(s$center), num(s$scale)),
      stop("Invalid lpaport model file: unknown preprocessing step '", s$op, "'.",
           call. = FALSE))
  })
  recipe <- structure(list(inputs = inputs, steps = steps), class = "lpaport_recipe")
  recipe$selfcheck <- lapply(p$selfcheck, function(s) list(
    raw = lapply(s$raw, function(v) if (is.null(v)) NA_real_ else num(v)),
    status = as.character(s$status),
    dims = if (is.null(s$dims)) NULL else num(s$dims)
  ))
  recipe
}

#' @export
print.lpaport_recipe <- function(x, ...) {
  cat("<lpaport recipe> ", length(x$inputs), " raw inputs, ", length(x$steps),
      " steps\n", sep = "")
  ops <- table(vapply(x$steps, `[[`, character(1), "op"))
  for (o in names(ops)) cat("  ", o, ": ", ops[[o]], "\n", sep = "")
  invisible(x)
}

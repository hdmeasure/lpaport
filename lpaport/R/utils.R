# Internal helpers: turning fitted objects into one uniform parameter list.

SCHEMA_VERSION <- "1.0"

# Accept an 'Mclust' object or a 'tidyLPA' result and return the 'Mclust' fit.
as_mclust <- function(fit, which = 1L) {
  if (inherits(fit, "Mclust")) return(fit)
  if (inherits(fit, "tidyLPA")) {
    if (length(fit) > 1L && missing(which)) {
      stop("This tidyLPA object holds ", length(fit), " models (",
           paste(names(fit), collapse = ", "), "). Choose one with `which`.",
           call. = FALSE)
    }
    el <- fit[[which]]
    if (!is.null(el$model) && inherits(el$model, "Mclust")) return(el$model)
    stop("The selected tidyLPA model was not estimated with mclust. ",
         "Only package = \"mclust\" results can be exported.", call. = FALSE)
  }
  if (inherits(fit, "tidyProfile")) {
    if (!is.null(fit$model) && inherits(fit$model, "Mclust")) return(fit$model)
  }
  stop("`fit` must be an 'Mclust' object or a 'tidyLPA' result estimated with mclust.",
       call. = FALSE)
}

# Uniform view of a Gaussian mixture:
#   d, G, dims, mean (d x G), sigma (d x d x G), pro (G),
#   noise_pro, noise_logdens (NULL when the model has no noise component).
mixture_params <- function(fit) {
  p <- fit$parameters
  G <- fit$G
  d <- if (is.null(fit$d)) NCOL(fit$data) else fit$d

  mu <- matrix(p$mean, nrow = d, ncol = G)

  if (d == 1L) {
    s2 <- rep_len(p$variance$sigmasq, G)
    sigma <- array(s2, dim = c(1L, 1L, G))
  } else {
    sigma <- p$variance$sigma
    if (is.null(sigma)) stop("Model parameters carry no covariance array.", call. = FALSE)
    sigma <- array(sigma, dim = c(d, d, G))
  }

  pro <- p$pro
  noise_pro <- NULL
  noise_logdens <- NULL
  if (!is.null(p$Vinv)) {
    if (length(pro) != G + 1L) stop("Unexpected proportions for a noise model.", call. = FALSE)
    noise_pro <- pro[G + 1L]
    noise_logdens <- log(p$Vinv)
    pro <- pro[seq_len(G)]
  } else if (length(pro) == 1L && G == 1L) {
    pro <- 1
  }

  dims <- colnames(fit$data)
  if (is.null(dims)) dims <- if (d == 1L) "x" else paste0("V", seq_len(d))

  list(d = d, G = G, dims = dims, mean = mu, sigma = sigma, pro = pro,
       noise_pro = noise_pro, noise_logdens = noise_logdens,
       model_name = fit$modelName)
}

# Lower Cholesky factor L of S (S = L L'), its inverse, and log|S|.
chol_parts <- function(S) {
  U <- chol(S)                      # S = U'U, U upper
  L <- t(U)
  W <- forwardsolve(L, diag(nrow(S)))
  list(inv = W, log_det = 2 * sum(log(diag(L))))
}

is_diagonal <- function(S) {
  all(S[row(S) != col(S)] == 0)
}

# Posterior from mclust's own predict(), columns rearranged into profile order.
mclust_posterior <- function(fit, x, perm) {
  if (!requireNamespace("mclust", quietly = TRUE)) {
    stop("Package 'mclust' is needed for this step.", call. = FALSE)
  }
  nd <- if (fit$d == 1L) as.numeric(x[, 1]) else as.matrix(x)
  z <- stats::predict(fit, newdata = nd)$z
  z <- matrix(z, nrow = NROW(x))
  G <- fit$G
  out <- z[, perm, drop = FALSE]
  noise <- if (ncol(z) > G) z[, G + 1L] else NULL
  list(post = out, noise = noise)
}

# Coerce new data to an n x d numeric matrix in the model's dimension order.
as_score_matrix <- function(newdata, dims) {
  if (is.null(dim(newdata))) {
    if (length(dims) == 1L) newdata <- matrix(newdata, ncol = 1L, dimnames = list(NULL, dims))
    else newdata <- matrix(newdata, nrow = 1L)
  }
  nm <- colnames(newdata)
  if (!is.null(nm) && all(dims %in% nm)) {
    x <- newdata[, dims, drop = FALSE]
  } else if (ncol(newdata) == length(dims)) {
    if (!is.null(nm)) {
      warning("Column names do not match the model dimensions; columns are used in their given order: ",
              paste(dims, collapse = ", "), call. = FALSE)
    }
    x <- newdata
  } else {
    missing_dims <- setdiff(dims, nm)
    stop("New data lack the model dimension(s): ", paste(missing_dims, collapse = ", "),
         call. = FALSE)
  }
  x <- as.matrix(x)
  storage.mode(x) <- "double"
  colnames(x) <- dims
  x
}

all_permutations <- function(n) {
  if (n == 1L) return(matrix(1L, 1L, 1L))
  sub <- all_permutations(n - 1L)
  do.call(rbind, lapply(seq_len(n), function(i) {
    cbind(i, matrix(setdiff(seq_len(n), i)[sub], nrow = nrow(sub)))
  }))
}

# d x G matrix of per-class variances (diagonal of each covariance matrix).
class_variances <- function(par) {
  matrix(vapply(seq_len(par$G), function(k) diag(matrix(par$sigma[, , k], nrow = par$d)),
                numeric(par$d)), nrow = par$d)
}

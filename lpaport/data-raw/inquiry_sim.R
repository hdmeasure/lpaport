# Simulated two-tier inquiry test (no real respondents). Mimics the structure
# of a testlet two-tier instrument: 6 dimensions, 3 items each, every item with
# an answer tier and a reason tier scored 0/1. Run from the package folder:
#   Rscript data-raw/inquiry_sim.R
set.seed(2027)
n <- 800
dims <- c("PROBLEM", "QUESTION", "HYPOTHESIS", "DESIGN", "ANALYSIS", "CONCLUSION")
# Latent ability per class (rows) and dimension (columns), logit scale.
theta <- rbind(
  low      = c(-1.4, -1.5, -1.2, -1.4, -1.5, -1.4),
  high     = c( 1.4,  1.8,  1.6,  1.5,  1.1,  1.6),
  design   = c(-0.4, -1.2,  0.5,  1.5,  0.3,  0.7),
  question = c(-0.2,  1.7,  0.6, -0.7, -0.8, -0.6)
)
colnames(theta) <- dims
prop <- c(0.42, 0.26, 0.18, 0.14)
class <- sample(rownames(theta), n, replace = TRUE, prob = prop)
ability <- theta[class, ] + matrix(rnorm(n * 6, 0, 0.55), n, 6)
items <- paste0("I", 1:18)
dim_of <- rep(dims, each = 3)
difficulty <- rep(c(-0.5, 0, 0.5), 6)
out <- data.frame(row.names = seq_len(n))
for (j in seq_along(items)) {
  a <- ability[, dim_of[j]]
  answer <- rbinom(n, 1, plogis(1.3 * (a - difficulty[j] + 0.3)))
  reason <- rbinom(n, 1, plogis(1.3 * (a - difficulty[j] - 0.4) + 1.2 * (answer - 0.5)))
  out[[paste0(items[j], "_answer")]] <- answer
  out[[paste0(items[j], "_reason")]] <- reason
}
inquiry_sim <- out
save(inquiry_sim, file = "data/inquiry_sim.rda", compress = "xz")

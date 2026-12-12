localRobustFixtureSeed <- function(seed) {
  testEnv <- parent.frame()
  # Older jaspBase selected the legacy sampler when these references were generated.
  withr::local_preserve_seed(.local_envir = testEnv)
  withr::local_options(list(jaspLegacyRngKind = FALSE), .local_envir = testEnv)
  suppressWarnings(set.seed(seed, sample.kind = "Rounding"))
}

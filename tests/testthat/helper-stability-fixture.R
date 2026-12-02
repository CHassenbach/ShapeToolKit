# Small compute_morphospace_stability()-shaped result for plotting tests.
# nb.h = 3 harmonics, so each coefficient vector has 12 entries (a, b, c, d blocks).
make_stability_fixture <- function(n_runs = 3, nb_h = 3, seed = 1) {
  set.seed(seed)
  p <- 4 * nb_h
  base <- rep(0, p)
  base[1] <- 1
  base[3 * nb_h + 1] <- 1

  noise <- matrix(rnorm(20 * p, sd = 0.05), nrow = 20, ncol = p)
  pca <- stats::prcomp(sweep(noise, 2, base, "+"), center = TRUE, scale. = FALSE)

  reference_model <- list(
    center = base,
    rotation = pca$rotation,
    sdev = pca$sdev,
    n_harmonics = nb_h
  )

  run_models <- lapply(seq_len(n_runs), function(i) {
    reference_model$center <- base + rnorm(p, sd = 0.01)
    reference_model
  })

  mean_coe_per_run <- do.call(rbind, lapply(run_models, `[[`, "center"))

  list(
    run_results = data.frame(
      run = seq_len(n_runs),
      realized_n = rep(20L, n_runs)
    ),
    run_models = run_models,
    mean_coe_per_run = mean_coe_per_run,
    reference_mean_coe = base,
    reference_model = reference_model,
    summary_table = NULL
  )
}

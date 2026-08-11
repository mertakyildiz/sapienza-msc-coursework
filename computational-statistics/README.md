# Computational Statistics

Lab exercises, organized roughly by textbook chapter. (The larger clustering project built on top of this material — PkM and PkM-R — has its own repo: [PkM-PkM-R-Clustering](https://github.com/mertakyildiz/PkM-PkM-R-Clustering).)

## Resampling methods
- `8.1_bootstrap.R` — bootstrap basics
- `8.2_jackknife.R` — jackknife estimation
- `8.3_bootstrap_confidence_intervals.R` — bootstrap CIs
- `9.1 Jackknife-after-bootstrap.R` — jackknife-after-bootstrap

## Monte Carlo methods
- `ch6_MC_integration.R` — Monte Carlo integration
- `Ch7_MC_methods_in_inference.R` — MC methods for statistical inference
- `ch3_methods_for_gen_rv.R` — random variable generation methods

## Testing & visualization
- `nn_and_energy_tests.R` — nearest-neighbor and energy distance tests
- `perm_intro.R` — permutation tests
- `vis_mv_data.R` — multivariate data visualization
- `delta2.R` — delta method exercise
- `nonlinear_optim_ch2.R` — nonlinear optimization

## Clustering algorithm variants
Practice implementations of classical clustering algorithms — precursors to the PkM/PkM-R project:
- `FKmeans.R` — standard Fuzzy k-Means (also reused as the initializer in the PkM-R repo)
- `FKmeans.GK.R` — Gustafson-Kessel fuzzy k-Means (adaptive distance metric)
- `FKmeans.noise.R` — noise-clustering fuzzy k-Means (explicit noise cluster for outliers)
- `FKmedoids.R` — fuzzy k-Medoids
- `HKM.R` / `HKMnoRS.R` — hard k-Means, with and without random restarts
- `kmeans_iris_example.R` — worked example on the Iris dataset

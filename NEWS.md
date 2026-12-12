# ktools 0.1.3

- `add_stat_test_dodge()`:
  - `paired = TRUE` now works with more than two groups (e.g. `ref_group` vs.
    several conditions). Paired IDs are kept when observed in every group of
    their test unit (complete cases). Before, only IDs with exactly two groups
    were kept, so designs with more groups lost all rows and rstatix stopped
    with "reference group not present". Two-group results are unchanged.
  - New `p_label = c("p", "p.adj")`: label the unadjusted (default, as before)
    or the adjusted p-value (rstatix default: Holm, within each facet/test unit).
  - New `p_max`: label only comparisons with p < `p_max`; filtered before the
    labels are positioned, so no gaps remain. The result list gains
    `data_stat_all` with every test, for source data.
  - New `p_size`: p-value label font size (pt). Default unchanged (`FontSize`
    in the scripts, `getOption("ktools.fontsize")` in the package, where the
    `FontSize` argument has no effect).
- New `format_pvalue_exact()`: exact labels ("p = 0.0084", "p < 0.0001"), never
  rounded up to the cut-off; use via `format_pvalue_dif = format_pvalue_exact`.
- `plot_summary_points()`: jitter is horizontal only. Before, points were also
  jittered vertically by up to 40% of the data resolution, so plotted y values
  differed slightly from the data and values at an axis limit (e.g. 0) could be
  dropped with "Removed rows containing missing values".
- `plot_summary_points(jitter_seed = )`: fixed seed for reproducible point
  positions, identical in every export format (default `NA`: random, as before).

# ktools 0.1.2

- The installed package now matches the scripts in `R/`. Version 0.1.1 shipped
  out-of-date package copies:
  - `add_stat_test_dodge()` now includes the paired t-test effect-size fix (exact
    noncentral-t CI, so the CI excludes 0 exactly when p < 0.05) and supports
    `lower_ylimit = NA` for data that can be negative.
  - Legacy Maxwell scripts (`legacy_file("bose_analysis/...")`) now include the
    tau lower bound of 1, the tau1/tau2 ordering and the best-fit parameters;
    the unparseable `maxwell_fit_function.R` is removed.
  - Legacy snapshot updated with the lowercase file names and source-data helpers.
- `plot_summary_points(error_type = "sd")` computes mean ± SD directly; it
  previously needed the Hmisc package, which is not a dependency, and drew no
  error bars without it.
- Smoke tests check SD/SE bar values, the paired effect-size CI, p-value
  placement with negative data, and that all legacy scripts parse.

# ktools 0.1.1

- Helper scripts synced with the versions used for Knecht et al. (Nature Communications):
  lowercase file names matching analysis scripts, added source-data export helpers,
  effect size fix in add_stat_test_dodge(), error_type option in plot_summary_points().
- Maxwell fitting scripts: tau lower bound 1, tau1/tau2 reported in ascending order,
  parameters taken from the best start. New analyses should use maxwellfit
  (https://doi.org/10.5281/zenodo.23298133).

# ktools 0.1.0

- First installable package of the central helper collection.
- Common core, plotting, statistical annotation and theme helpers exported.
- Explicit package namespace imports and independent plotting defaults.
- All existing R scripts available as versioned compatibility resources.
- Original scripts remain in place for existing analyses.

# ktools 0.1.4

- `read_flowjo_export()`: reads a FlowJo channel/scale-value export folder into one
  tidy table of cells. It strips the detector part of the column names
  ("CD11c : AF647 - Area" -> "CD11c"), drops scatter, live/dead and time columns, and
  applies the logicle transformation (`flowCore::logicleTransform`, defaults
  w = 0.5, t = 262144, m = 4.5, a = 0) so that every project transforms its exports the
  same way and the version used is pinned with the package. It assigns no donors,
  conditions or replicates: that mapping stays in the experiment project. flowCore is a
  suggested package and is only needed with `logicle = TRUE`.

# ktools 0.1.3

- `add_stat_test_dodge(show_brackets = TRUE)`: stacked brackets are now spaced by
  the visible axis span (max - `lower_ylimit`) instead of the data range within a
  facet. When all values in a facet were nearly equal (e.g. ~100 % positive cells
  in every group), the data range collapsed and brackets and p-value labels were
  drawn on top of each other. With `lower_ylimit = NA` the data range is still
  used. Bracket heights change for existing plots that use `show_brackets = TRUE`;
  p-values are unchanged. The span includes `yPosition` when given, so brackets
  placed above a fixed height (e.g. 100 %) are spaced evenly in every facet.
- `add_stat_test_dodge(FontSize = )` is respected again in the installed package.
  `dev/build_package.py` replaced every `= FontSize` with the
  `ktools.fontsize` option, including the label size inside the function body,
  so p-values were always drawn at 7 pt. Only argument defaults are replaced now.
- `add_stat_test_dodge(test = "t.test")`: facets (or other test units) in which every
  group has zero variance, e.g. 100 % positive cells in all samples, are skipped with a
  message instead of stopping with "data are essentially constant".
- `add_stat_test_dodge(lower_ylimit = NA)` with facets: the extra p-value offset per facet
  now uses that facet's data range instead of the range across all facets, which lifted
  brackets out of (and with fixed axis limits: removed them from) facets with a small range.
- Smoke tests for bracket spacing with near-identical values, for `FontSize`, for facets
  without variance, and for facets with very different ranges.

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

library(ktools)
stopifnot(identical(format_pvalue_star(c(0.00001, 0.01, 0.8)), c("****", "*", "ns")))
data <- data.frame(group = rep(c("A", "B"), each = 5), id = rep(1:5, 2), value = c(1:5, 4:8))
summary <- create_summary_table(data, "value", "group")
stopifnot(nrow(summary) == 2L, all(summary$Mean == c(3, 6)))
plot <- plot_summary_points(data, xvar = "group", yvar = "value")
plot_se_data <- ggplot2::ggplot_build(plot)$data[[2L]]
plot_sd <- plot_summary_points(data, xvar = "group", yvar = "value", error_type = "sd")
plot_sd_data <- ggplot2::ggplot_build(plot_sd)$data[[2L]]
stopifnot(isTRUE(all.equal(plot_sd_data$ymax, c(3, 6) + sd(1:5))))
stopifnot(isTRUE(all.equal(plot_sd_data$ymin, c(3, 6) - sd(1:5))))
stopifnot(isTRUE(all.equal(plot_se_data$ymax, c(3, 6) + sd(1:5) / sqrt(5))))
paired <- plot_paired_points(data, xvar = "group", yvar = "value", connectVar1 = "id")
invisible(ggplot2::ggplot_build(paired))
annotated <- add_stat_test_dodge(plot, yData = "value", Group = "group")
stopifnot(is.list(annotated), "Plot" %in% names(annotated))
invisible(ggplot2::ggplot_build(annotated$Plot))
# paired t-test effect size: exact CI excludes 0 exactly when p < 0.05
paired_data <- data.frame(group = rep(c("A", "B"), each = 6), id = rep(1:6, 2),
                          value = c(1, 2, 3, 4, 5, 6, 1.5, 2.1, 3.9, 4.2, 5.8, 6.1))
paired_plot <- plot_paired_points(paired_data, xvar = "group", yvar = "value", connectVar1 = "id")
paired_stats <- add_stat_test_dodge(paired_plot, yData = "value", Group = "group", paired = TRUE,
                                    id = "id", show_effectsize = TRUE)$data_stat
stopifnot(nrow(paired_stats) == 1L, paired_stats$CI_low < paired_stats$d, paired_stats$d < paired_stats$CI_high)
stopifnot((paired_stats$p < 0.05) == (paired_stats$CI_low > 0 || paired_stats$CI_high < 0))
# lower_ylimit = NA: p-value label sits above negative data
negative <- transform(data, value = value - 10)
negative_stats <- add_stat_test_dodge(plot_summary_points(negative, xvar = "group", yvar = "value"),
                                      yData = "value", Group = "group", lower_ylimit = NA)$data_stat
stopifnot(all(negative_stats$y.position > max(negative$value)))
stopifnot(inherits(theme_layout + theme_fontsize(7, "Arial"), "theme"))
stopifnot(file.exists(legacy_file("bose_analysis/read_units.R")))
maxwell <- readLines(legacy_file("bose_analysis/maxwell_fitting_function.R"))
stopifnot(any(grepl("lower = c(1, 1, 0, 0)", maxwell, fixed = TRUE)))
for (script in list.files(system.file("legacy", package = "ktools"), pattern = "[.][Rr]$", recursive = TRUE, full.names = TRUE)) {
  parse(script)
}
stopifnot(inherits(try(legacy_file("../DESCRIPTION"), silent = TRUE), "try-error"))
# paired = TRUE with > 2 groups and ref_group: complete-case donors kept, Holm p.adj labelled
multi <- data.frame(group = factor(rep(c("ref", "B", "C", "D"), each = 6), levels = c("ref", "B", "C", "D")),
                    id = rep(1:6, 4),
                    value = c(1:6, 1:6 + c(2.1, 1.9, 2.3, 2.0, 2.2, 1.8), 1:6 + c(0.1, -0.2, 0.3, 0, -0.1, 0.2),
                              1:6 + c(0.9, 1.2, 0.7, 1.1, 1.0, 0.8)))
multi <- multi[-24, ]   # id 6 lacks group D -> dropped from all comparisons
multi_plot <- plot_summary_points(multi, xvar = "group", yvar = "value")
res <- add_stat_test_dodge(multi_plot, yData = "value", Group = "group", paired = TRUE, id = "id",
                           ref_group = "ref", p_label = "p.adj", p_max = 0.05,
                           format_pvalue_dif = format_pvalue_exact)
stopifnot(nrow(res$data_stat_all) == 3L, all(res$data_stat_all$n1 == 5L))
ref_p <- t.test(multi$value[multi$group == "ref" & multi$id <= 5],
                multi$value[multi$group == "B" & multi$id <= 5], paired = TRUE)$p.value
stopifnot(isTRUE(all.equal(res$data_stat_all$p[res$data_stat_all$group2 == "B"], ref_p)))
stopifnot(all(res$data_stat$p.adj < 0.05), !"C" %in% res$data_stat$group2)
stopifnot(identical(res$data_stat$p_formatted, format_pvalue_exact(res$data_stat$p.adj)))
invisible(ggplot2::ggplot_build(res$Plot))
stopifnot(format_pvalue_exact(c(0.0496, 0.00835, 0.00001)) == c("p = 0.0496", "p = 0.0084", "p < 0.0001"))
# faceted: data_stat_all keeps the facet column name
multi$panel <- "x"
fac <- add_stat_test_dodge(plot_summary_points(multi, xvar = "group", yvar = "value", facet = "panel"),
                           yData = "value", Group = "group", Facet = "panel", paired = TRUE, id = "id",
                           ref_group = "ref", p_label = "p.adj", p_max = 1e-12)
stopifnot("panel" %in% names(fac$data_stat_all), nrow(fac$data_stat) == 0L)
# plot_summary_points jitters only horizontally: y values unchanged, zeros not dropped
zero <- data.frame(group = rep(c("A", "B"), each = 5), value = c(0, 1, 2, 3, 4, 0, 2, 3, 4, 5))
built <- ggplot2::ggplot_build(plot_summary_points(zero, xvar = "group", yvar = "value"))
stopifnot(nrow(built$data[[1]]) == 10L, isTRUE(all.equal(sort(built$data[[1]]$y), sort(zero$value))))
# jitter_seed: identical point positions on repeated builds
xs <- function() ggplot2::ggplot_build(plot_summary_points(zero, xvar = "group", yvar = "value", jitter_seed = 1))$data[[1]]$x
stopifnot(identical(xs(), xs()))

# Exact p-value labels, e.g. "p = 0.0084"; below `min_p`: "p < 0.0001".
# `digits` significant digits; one more digit where rounding would reach
# `cutoff` (0.0496 -> "p = 0.0496", not "p = 0.05").
# Use with add_stat_test_dodge(format_pvalue_dif = format_pvalue_exact).
format_pvalue_exact <- function(p, digits = 2, min_p = 1e-4, cutoff = 0.05) {
  d <- ifelse(!is.na(p) & p < cutoff & signif(p, digits) >= cutoff, digits + 1, digits)
  exact <- mapply(function(x, k) formatC(signif(x, k), format = "fg", digits = k), p, d)
  ifelse(is.na(p), NA_character_,
         ifelse(p < min_p, paste("p <", format(min_p, scientific = FALSE)),
                paste("p =", exact)))
}

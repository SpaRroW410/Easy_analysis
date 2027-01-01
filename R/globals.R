# Names used via tidy evaluation / gtsummary selectors; declared so R CMD check
# doesn't flag them as undefined global variables.
utils::globalVariables(c("Variable", "p.value", "stat_0", "label", "."))

# gtsummary::add_p() computes p-values through broom but lists it only as a
# suggested package; without it every p-value silently comes out NA. broom is
# in Imports so it is always installed, and referenced here so R CMD check
# sees it used.
broom_is_used <- function() broom::tidy

# Same for knitr, which gtsummary::as_kable() needs for Markdown export.
knitr_is_used <- function() knitr::kable

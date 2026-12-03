
#' ---
#' title: "Who Cares About Political Division? Listen First Project data analysis code and output"
#' author: "Cindy C. Zhang"
#' date: "2026-11-23"
#' ---

#+ setup, include = FALSE
knitr::opts_chunk$set(warning = FALSE, message = FALSE)

#+
lf_counts <- c(Liberal = 3998, Conservative = 1037) # pre-program counts from Listen First Project

gof <- chisq.test(
  x         = lf_counts,
  p         = c(28, 35), # liberal and conservative percentages from Gallup 2025 data
  rescale.p = TRUE
)
gof

sprintf("%.2f", gof$statistic)

cohens_w <- sqrt(unname(gof$statistic) / sum(lf_counts))
cohens_w

sessionInfo()
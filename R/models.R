# Simple regressions and tier summaries.

fit_relationship <- function(data, x, y, label) {
  d <- data[stats::complete.cases(data[c(x, y)]), ]
  m <- stats::lm(stats::reformulate(x, y), data = d)
  tibble::tibble(
    relationship = label, n = nrow(d),
    r = stats::cor(d[[x]], d[[y]]),
    r_squared = summary(m)$r.squared,   # = r^2; NOT the correlation itself
    slope = unname(stats::coef(m)[2]), intercept = unname(stats::coef(m)[1]),
    p_value = summary(m)$coefficients[2, 4]
  )
}

qb_tier <- function(ypg) {
  levels <- c("Elite (300+)", "Above avg (250-300)", "Average (225-250)",
              "Below avg (200-225)", "Poor (<200)")
  tier <- dplyr::case_when(ypg >= 300 ~ levels[1], ypg >= 250 ~ levels[2],
                           ypg >= 225 ~ levels[3], ypg >= 200 ~ levels[4],
                           TRUE ~ levels[5])
  factor(tier, levels = levels)
}

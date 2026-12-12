# Pair one season's team data with another season's.
#
# THE BUG THIS FIXES: the original script renamed `season` to `prev_season`
# and joined on season == prev_season, which paired every team with ITSELF
# in the SAME season. Here Year 0 rows are shifted forward by `lag` seasons
# before joining, so lag = 1 pairs 2019 with 2020. lag = 0 reproduces the
# original same-season behaviour, kept only for the before/after comparison.

pair_seasons <- function(year0, year1, lag = 1) {
  y0 <- year0 |>
    dplyr::mutate(y0_season = season, season = season + lag) |>
    dplyr::rename_with(\(n) paste0("y0_", n), -c(season, team, y0_season))
  dplyr::inner_join(y0, year1, by = c("season", "team"))
}

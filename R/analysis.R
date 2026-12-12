# The analyses: QB -> receivers, receivers -> QB, with a choice of season lag.

qb_to_role <- function(qbs, ranked, role, lag = 1) {
  pair_seasons(qbs, dplyr::filter(ranked, .data$role == .env$role), lag) |>
    fit_relationship("y0_pass_ypg", "rec_ppg", paste("QB YPG ->", role, "PPG"))
}

receivers_to_qb <- function(team_rec, qbs, x, y, label, lag = 1) {
  pair_seasons(team_rec, qbs, lag) |> fit_relationship(paste0("y0_", x), y, label)
}

all_relationships <- function(qbs, ranked, team_rec, roles, lag = 1) {
  qb_side <- purrr::map(roles, \(r) qb_to_role(qbs, ranked, r, lag))
  rec_side <- c(
    list(receivers_to_qb(team_rec, qbs, "top_receivers_ppg", "pass_ypg", "Receivers PPG -> QB YPG", lag),
         receivers_to_qb(team_rec, qbs, "top_receivers_ppg", "qb_ppg", "Receivers PPG -> QB PPG", lag)),
    purrr::map(roles, \(r) receivers_to_qb(team_rec, qbs, paste0(tolower(r), "_ppg"),
                                           "pass_ypg", paste(r, "PPG -> QB YPG"), lag))
  )
  dplyr::mutate(purrr::list_rbind(c(qb_side, rec_side)), lag = lag)
}

compare_joins <- function(qbs, ranked, team_rec, roles) {
  dplyr::bind_rows(
    dplyr::mutate(all_relationships(qbs, ranked, team_rec, roles, lag = 0),
                  join = "Same season (original)"),
    dplyr::mutate(all_relationships(qbs, ranked, team_rec, roles, lag = 1),
                  join = "Next season (fixed)")
  )
}

qb_effect_controlled <- function(qbs, ranked, team_rec, role) {
  # Does last season's QB volume predict this season's role PPG beyond what
  # last season's production in that role already tells you?
  col <- paste0("y0_", tolower(role), "_ppg")
  d <- pair_seasons(dplyr::inner_join(qbs, team_rec, by = c("season", "team")),
                    dplyr::filter(ranked, .data$role == .env$role), lag = 1)
  d <- d[stats::complete.cases(d[c("rec_ppg", "y0_pass_ypg", col)]), ]
  base <- stats::lm(stats::reformulate(col, "rec_ppg"), data = d)
  full <- stats::lm(stats::reformulate(c(col, "y0_pass_ypg"), "rec_ppg"), data = d)
  coefs <- summary(full)$coefficients
  tibble::tibble(role = role, n = nrow(d),
                 ppg_per_25_ypg = coefs["y0_pass_ypg", 1] * 25,
                 p_value = coefs["y0_pass_ypg", 4],
                 r_squared_role_only = summary(base)$r.squared,
                 r_squared_with_qb = summary(full)$r.squared)
}

tier_table <- function(qbs, ranked, roles) {
  pair_seasons(qbs, dplyr::filter(ranked, role %in% roles), lag = 1) |>
    dplyr::mutate(tier = qb_tier(y0_pass_ypg)) |>
    dplyr::summarise(avg_ppg = mean(rec_ppg), median_ppg = stats::median(rec_ppg),
                     n = dplyr::n(), .by = c(tier, role)) |>
    dplyr::arrange(tier, role)
}

project_receivers <- function(qbs, ranked, base_qbs, roles, level = 0.8) {
  # Fit each role on history (lag 1), then predict next season from the base
  # season's QB volume. Team-level: it can't see offseason QB or WR moves.
  out <- dplyr::transmute(base_qbs, team, qb = player, pass_ypg, qb_tier = qb_tier(pass_ypg))
  for (r in roles) {
    hist <- pair_seasons(qbs, dplyr::filter(ranked, role == r), lag = 1)
    m <- stats::lm(rec_ppg ~ y0_pass_ypg, data = hist)
    pr <- stats::predict(m, tibble::tibble(y0_pass_ypg = base_qbs$pass_ypg),
                         interval = "prediction", level = level)
    key <- tolower(r)
    out[[paste0(key, "_ppg")]] <- unname(pr[, "fit"])
    out[[paste0(key, "_lo")]]  <- unname(pr[, "lwr"])
    out[[paste0(key, "_hi")]]  <- unname(pr[, "upr"])
  }
  out
}

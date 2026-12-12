# Change analysis: when one side of the QB-WR1 pairing changes and the other
# stays, how much does the stayer change? A newcomer's quality is measured by
# his previous season ON ANOTHER TEAM, so it isn't tangled up with the
# stayer's own numbers (the same-season overlap behind the original bug).

outside_prior <- function(pairs, prior) {
  # For each Year 1 team-season, the newcomer's Year 0 value at another team.
  # If he was already on this team in Year 0 (a promotion), there is no
  # outside measure, so the value is NA.
  pairs |>
    dplyr::select(season, team, y0_season, player_id) |>
    dplyr::inner_join(prior, by = c("player_id", "y0_season" = "prior_season"),
                      relationship = "many-to-many") |>
    dplyr::summarise(inside = any(prior_team == team),
                     outside_value = dplyr::first(prior_value[prior_team != team]),
                     .by = c(season, team)) |>
    dplyr::mutate(outside_value = ifelse(inside, NA_real_, outside_value)) |>
    dplyr::select(season, team, outside_value)
}

team_qb_changes <- function(qbs) {
  q <- dplyr::select(qbs, season, team, player_id, player, pass_ypg, qb_ppg)
  pairs <- pair_seasons(q, q, lag = 1)
  prior <- dplyr::transmute(q, player_id, prior_season = season, prior_team = team,
                            prior_value = pass_ypg)
  pairs |>
    dplyr::left_join(outside_prior(pairs, prior), by = c("season", "team")) |>
    dplyr::mutate(qb_changed = player_id != y0_player_id,
                  incoming_ypg = ifelse(qb_changed, outside_value, y0_pass_ypg),
                  qb_quality_change = incoming_ypg - y0_pass_ypg) |>
    dplyr::select(-outside_value)
}

team_wr1_changes <- function(ranked, receivers) {
  w <- dplyr::filter(ranked, role == "WR1") |>
    dplyr::select(season, team, player_id, player, rec_ppg)
  pairs <- pair_seasons(w, w, lag = 1)
  prior <- receivers |>
    dplyr::filter(position == "WR") |>
    dplyr::transmute(player_id, prior_season = season, prior_team = team, prior_value = rec_ppg)
  pairs |>
    dplyr::left_join(outside_prior(pairs, prior), by = c("season", "team")) |>
    dplyr::mutate(wr1_changed = player_id != y0_player_id,
                  incoming_ppg = ifelse(wr1_changed, outside_value, y0_rec_ppg),
                  wr1_quality_change = incoming_ppg - y0_rec_ppg) |>
    dplyr::select(-outside_value)
}

wr_stayers <- function(ranked, receivers, qb_changes) {
  # Last season's WR1, followed into this season if he is still on the team
  # (in any role) and qualifies.
  w0 <- dplyr::filter(ranked, role == "WR1") |> dplyr::select(season, team, player_id, player, rec_ppg)
  w1 <- dplyr::select(receivers, season, team, player_id, rec_ppg)
  pair_seasons(w0, w1, lag = 1) |>
    dplyr::filter(player_id == y0_player_id) |>
    dplyr::transmute(season, team, player = y0_player, wr_y0 = y0_rec_ppg,
                     wr_y1 = rec_ppg, wr_change = rec_ppg - y0_rec_ppg) |>
    dplyr::inner_join(dplyr::select(qb_changes, season, team, qb_changed, qb_quality_change),
                      by = c("season", "team"))
}

qb_stayers <- function(qb_changes, wr1_changes) {
  qb_changes |>
    dplyr::filter(!qb_changed) |>
    dplyr::transmute(season, team, player, qb_y0 = y0_pass_ypg, qb_y1 = pass_ypg,
                     qb_change = pass_ypg - y0_pass_ypg) |>
    dplyr::inner_join(dplyr::select(wr1_changes, season, team, wr1_changed, wr1_quality_change),
                      by = c("season", "team"))
}

fit_change_model <- function(data, change, quality, y0, label) {
  d <- data[stats::complete.cases(data[c(change, quality, y0)]), ]
  # Controlling for the stayer's Year 0 level absorbs regression to the mean.
  m <- stats::lm(stats::reformulate(c(quality, y0), change), data = d)
  co <- summary(m)$coefficients
  q <- d[[quality]]
  typical <- stats::sd(q[q != 0])        # size of a typical actual change
  slope <- co[quality, 1]
  tibble::tibble(
    label = label, n = nrow(d), n_changes = sum(q != 0),
    slope = slope, p_value = co[quality, 4],
    typical_change = typical, typical_effect = slope * typical,
    outcome_sd = stats::sd(d[[change]]),
    std_effect = slope * typical / stats::sd(d[[change]])
  )
}

bootstrap_compare <- function(a, b, stat_a, stat_b, reps = 2000, seed = 2026) {
  # Resample each analysis's rows independently; compare the two statistics.
  boots <- withr::with_seed(seed, purrr::map(seq_len(reps), \(i) c(
    stat_a(a[sample.int(nrow(a), replace = TRUE), ]),
    stat_b(b[sample.int(nrow(b), replace = TRUE), ])
  )))
  m <- do.call(rbind, boots)
  ci <- function(x) stats::quantile(x, c(0.025, 0.975), names = FALSE)
  # Compute first: inside tibble(), a column named `a` would shadow the data.
  est_a <- stat_a(a); est_b <- stat_b(b)
  ci_a <- ci(m[, 1]); ci_b <- ci(m[, 2]); ci_d <- ci(m[, 1] - m[, 2])
  tibble::tibble(
    a = est_a, a_lo = ci_a[1], a_hi = ci_a[2],
    b = est_b, b_lo = ci_b[1], b_hi = ci_b[2],
    diff = est_a - est_b, diff_lo = ci_d[1], diff_hi = ci_d[2],
    share_a_bigger = mean(m[, 1] > m[, 2])
  )
}

change_analysis <- function(qbs, ranked, receivers, reps = 2000) {
  qc <- team_qb_changes(qbs)
  wc <- team_wr1_changes(ranked, receivers)
  ws <- wr_stayers(ranked, receivers, qc)
  qs <- qb_stayers(qc, wc)
  stat_wr <- function(d) fit_change_model(d, "wr_change", "qb_quality_change", "wr_y0", "")$std_effect
  stat_qb <- function(d) fit_change_model(d, "qb_change", "wr1_quality_change", "qb_y0", "")$std_effect
  list(
    fits = dplyr::bind_rows(
      fit_change_model(ws, "wr_change", "qb_quality_change", "wr_y0", "New QB -> returning WR1"),
      fit_change_model(qs, "qb_change", "wr1_quality_change", "qb_y0", "New WR1 -> returning QB")),
    boot = bootstrap_compare(ws, qs, stat_wr, stat_qb, reps = reps),
    reps = reps
  )
}

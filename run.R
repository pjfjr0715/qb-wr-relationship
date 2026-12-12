# Run the analysis: source("run.R")
source("config.R")
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f)

weekly <- load_weekly(c(HISTORY_SEASONS, BASE_SEASON))
totals <- season_totals(weekly)

# Fit on complete seasons only.
hist     <- dplyr::filter(totals, season %in% HISTORY_SEASONS)
qbs      <- primary_qbs(hist, MIN_GAMES, QB_MIN_ATTEMPTS)
ranked   <- ranked_receivers(hist, MIN_GAMES, REC_MIN_TARGETS)
team_rec <- team_receivers(ranked)

base_qbs <- primary_qbs(dplyr::filter(totals, season == BASE_SEASON), MIN_GAMES, QB_MIN_ATTEMPTS)
weeks    <- max(weekly$week[weekly$season == BASE_SEASON & weekly$season_type == "REG"])

res <- list(
  compare     = compare_joins(qbs, ranked, team_rec, ROLES),
  controlled  = purrr::list_rbind(purrr::map(ROLES, \(r) qb_effect_controlled(qbs, ranked, team_rec, r))),
  tiers       = tier_table(qbs, ranked, ROLES),
  changes     = change_analysis(qbs, ranked, receiver_seasons(hist, MIN_GAMES, REC_MIN_TARGETS)),
  projections = project_receivers(qbs, ranked, base_qbs, ROLES),
  history = HISTORY_SEASONS, base_season = BASE_SEASON, weeks = weeks, run_date = Sys.Date()
)

write_outputs(res)
update_readme(res)
message(sprintf("Done: %d QB team-seasons, %d receiver seasons, %d teams projected (%d through week %d).",
                nrow(qbs), nrow(ranked), nrow(res$projections), BASE_SEASON, weeks))

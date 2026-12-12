# Download weekly player stats from nflverse, cached once per day in data/.

STAT_COLUMNS <- c("season", "week", "season_type", "game_id", "team", "player_id",
                  "player_display_name", "position", "attempts", "passing_yards",
                  "passing_tds", "passing_interceptions", "rushing_yards", "rushing_tds",
                  "targets", "receptions", "receiving_yards", "receiving_tds",
                  "receiving_fumbles_lost")

load_weekly <- function(seasons, data_dir = DATA_DIR, today = Sys.Date()) {
  # The in-progress season changes weekly, so the cache is keyed by date.
  path <- file.path(data_dir, sprintf("player_stats_%d-%d_%s.rds",
                                      min(seasons), max(seasons), today))
  if (file.exists(path)) return(readRDS(path))
  # nflreadr returns a data.table; convert so ordinary [ ] column selection works.
  weekly <- tibble::as_tibble(nflreadr::load_player_stats(seasons = seasons))
  missing <- setdiff(STAT_COLUMNS, names(weekly))
  if (length(missing) > 0) stop("nflreadr data is missing columns: ", paste(missing, collapse = ", "),
                                ". Update nflreadr (>= 1.5).")
  weekly <- weekly[STAT_COLUMNS]
  dir.create(data_dir, recursive = TRUE, showWarnings = FALSE)
  saveRDS(weekly, path)
  weekly
}

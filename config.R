# Settings for the QB <-> receiver relationship analysis.

# Seasons used to fit the relationships (complete regular seasons only).
HISTORY_SEASONS <- 2015:2025

# "Year 0" season used for next-season projections. Re-run after the
# regular season ends for final numbers.
BASE_SEASON <- 2026

# Minimum workload for a player-season to count (same as the original study).
MIN_GAMES       <- 8
QB_MIN_ATTEMPTS <- 100
REC_MIN_TARGETS <- 30

# Receiver roles analysed, ranked by targets within each team-season.
ROLES <- c("WR1", "WR2", "WR3", "TE1")

# Folders: data/ is a download cache (git-ignored); output/ is committed.
DATA_DIR   <- "data"
OUTPUT_DIR <- "output"

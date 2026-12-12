# Charts, CSV tables and the generated README results section.

# Dataviz reference palette (light surface); slots 1-4 in fixed order.
INK <- list(text = "#191919", text_2 = "#666666", grid = "#e7e7e7", surface = "#ffffff")
SERIES <- c("#257de0", "#f47230", "#00b894", "#f2a600")

chart_theme <- function() {
  ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      plot.background    = ggplot2::element_rect(fill = INK$surface, colour = NA),
      panel.grid.minor   = ggplot2::element_blank(),
      panel.grid.major   = ggplot2::element_line(colour = INK$grid, linewidth = 0.25),
      plot.title         = ggplot2::element_text(colour = INK$text, face = "bold"),
      plot.subtitle      = ggplot2::element_text(colour = INK$text_2),
      plot.caption       = ggplot2::element_text(colour = INK$text_2, hjust = 0),
      axis.title         = ggplot2::element_text(colour = INK$text_2),
      axis.text          = ggplot2::element_text(colour = INK$text_2),
      legend.text        = ggplot2::element_text(colour = INK$text_2),
      legend.position    = "top", legend.justification = "left"
    )
}

chart_before_after <- function(cmp) {
  joins <- c("Next season (fixed)", "Same season (original)")
  d <- dplyr::mutate(cmp, join = factor(join, levels = joins),
                     relationship = stats::reorder(relationship, r_squared, max))
  wide <- tidyr::pivot_wider(d, id_cols = relationship, names_from = join, values_from = r_squared)
  # Label each point on its outer side so labels never sit on the connector.
  d <- dplyr::mutate(d, hi = r_squared == ave(r_squared, relationship, FUN = max),
                     hjust = ifelse(hi, -0.35, 1.35))
  ggplot2::ggplot(d, ggplot2::aes(r_squared, relationship)) +
    ggplot2::geom_segment(data = wide, ggplot2::aes(x = .data[[joins[1]]], xend = .data[[joins[2]]],
                                                    y = relationship, yend = relationship),
                          colour = "#c2c2c2", linewidth = 0.6) +
    ggplot2::geom_point(ggplot2::aes(colour = join), size = 3) +
    ggplot2::geom_text(ggplot2::aes(label = fmt(r_squared), hjust = hjust),
                       size = 3.2, colour = INK$text) +
    ggplot2::scale_colour_manual(values = stats::setNames(SERIES[1:2], joins), name = NULL) +
    ggplot2::scale_x_continuous(limits = c(-0.04, max(d$r_squared) * 1.15)) +
    ggplot2::labs(title = "Fixing the season join shrinks every relationship",
                  subtitle = "R-squared of each one-variable regression, original same-season join vs next-season join",
                  x = "R-squared (share of variance explained)", y = NULL) +
    chart_theme()
}

chart_tiers <- function(tiers) {
  d <- dplyr::mutate(tiers, tier = factor(tier, levels = rev(levels(tier))),
                     role = factor(role, levels = ROLES))
  n_lab <- dplyr::summarise(d, n = max(n), .by = tier)
  labels <- stats::setNames(paste0(n_lab$tier, "\nn = ", n_lab$n), n_lab$tier)
  ends <- dplyr::filter(d, tier == levels(d$tier)[nlevels(d$tier)])
  ggplot2::ggplot(d, ggplot2::aes(tier, avg_ppg, colour = role, group = role)) +
    ggplot2::geom_line(linewidth = 0.7, lineend = "round") +
    ggplot2::geom_point(size = 2.5) +
    ggplot2::geom_text(data = ends, ggplot2::aes(label = paste0(role, "  ", fmt(avg_ppg, 1))),
                       hjust = -0.2, size = 3.3, colour = INK$text) +
    ggplot2::scale_colour_manual(values = stats::setNames(SERIES, ROLES), name = NULL) +
    ggplot2::scale_x_discrete(labels = labels, expand = ggplot2::expansion(add = c(0.3, 1.1))) +
    ggplot2::labs(title = "Next-season receiver PPG by last season's QB passing tier",
                  subtitle = "Average Year 1 receiving PPR per game; n = team-seasons in the WR1 group",
                  x = "Year 0 QB passing yards per game", y = "Year 1 receiver PPG") +
    chart_theme()
}

chart_projections <- function(proj, base_season, weeks) {
  d <- dplyr::mutate(proj, label = paste0(team, " (", qb, ")"),
                     label = stats::reorder(label, wr1_ppg))
  ggplot2::ggplot(d, ggplot2::aes(wr1_ppg, label)) +
    ggplot2::geom_segment(ggplot2::aes(x = wr1_lo, xend = wr1_hi, yend = label),
                          colour = SERIES[1], alpha = 0.35, linewidth = 2, lineend = "round") +
    ggplot2::geom_point(colour = SERIES[1], size = 2.5) +
    ggplot2::labs(title = sprintf("Projected %d WR1 PPG from %d QB passing volume", base_season + 1, base_season),
                  subtitle = "Dot = model estimate; bar = 80% prediction interval",
                  caption = sprintf("Provisional: %d season through week %d. Team-level only: ignores offseason QB and WR moves.",
                                    base_season, weeks),
                  x = "Projected WR1 receiving PPR per game", y = NULL) +
    chart_theme()
}

chart_change_effects <- function(ch) {
  b <- ch$boot
  d <- tibble::tibble(
    label = factor(ch$fits$label, levels = rev(ch$fits$label)),
    est = c(b$a, b$b) * 100, lo = c(b$a_lo, b$b_lo) * 100, hi = c(b$a_hi, b$b_hi) * 100,
    n = ch$fits$n_changes
  )
  ggplot2::ggplot(d, ggplot2::aes(est, label)) +
    ggplot2::geom_vline(xintercept = 0, colour = INK$text_2, linewidth = 0.4, linetype = "64") +
    ggplot2::geom_segment(ggplot2::aes(x = lo, xend = hi, yend = label),
                          colour = SERIES[1], alpha = 0.35, linewidth = 3, lineend = "round") +
    ggplot2::geom_point(colour = SERIES[1], size = 3.5) +
    # Labels sit past the right end of each interval, clear of the zero line.
    ggplot2::geom_text(ggplot2::aes(x = hi, label = sprintf("%+.0f%%  (%d changes)", est, n)),
                       hjust = -0.12, size = 3.5, colour = INK$text) +
    ggplot2::annotate("text", x = 0, y = 0.45, label = "No effect", hjust = -0.1,
                      size = 3.2, colour = INK$text_2) +
    ggplot2::scale_y_discrete(expand = ggplot2::expansion(add = c(0.6, 0.6))) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0.05, 0.3))) +
    ggplot2::labs(
      # Neutral title: the result can change when the data is updated.
      title = "How much does a change at one position move the player who stayed?",
      subtitle = "Effect of a typical-sized change, as % of the stayer's typical year-to-year swing; bar = 95% bootstrap interval",
      x = "Effect of a typical change (% of a typical year-to-year swing)", y = NULL) +
    chart_theme()
}

save_chart <- function(plot, path, height = 6) {
  ggplot2::ggsave(path, plot, width = 9, height = height, dpi = 150, bg = INK$surface)
}

md_table <- function(df) {
  c(paste0("| ", paste(names(df), collapse = " | "), " |"),
    paste0("|", paste(rep("---", ncol(df)), collapse = "|"), "|"),
    apply(df, 1, \(r) paste0("| ", paste(r, collapse = " | "), " |")))
}

results_markdown <- function(res) {
  wide <- tidyr::pivot_wider(res$compare, id_cols = relationship, names_from = join,
                             values_from = r_squared)
  nxt <- dplyr::filter(res$compare, lag == 1)
  wr1 <- dplyr::filter(nxt, relationship == "QB YPG -> WR1 PPG")
  rec <- dplyr::filter(nxt, relationship == "Receivers PPG -> QB YPG")
  top <- dplyr::slice_max(res$projections, wr1_ppg, n = 5)
  c(
    sprintf("_Generated by `run.R` on %s. History: %d-%d regular seasons. Projections use the %d season through week %d (provisional)._",
            res$run_date, min(res$history), max(res$history), res$base_season, res$weeks),
    "", "### Same-season vs next-season R-squared", "",
    md_table(tibble::tibble(Relationship = wide$relationship,
                            `Same season (original)` = fmt(wide[["Same season (original)"]]),
                            `Next season (fixed)` = fmt(wide[["Next season (fixed)"]]))),
    "", paste("_Same season_ is the original join method rerun on this data; it differs slightly from the",
              "2025 write-up, which counted play-by-play rows and included playoff games._"),
    "", "![Before vs after](output/before_after.png)", "",
    "### Next-season relationships", "",
    sprintf("- **QB YPG -> WR1 PPG:** r = %s (R-squared %s), %s more WR1 PPG per 25 QB YPG, %s, n = %d.",
            fmt(wr1$r), fmt(wr1$r_squared), fmt(wr1$slope * 25), p_phrase(wr1$p_value), wr1$n),
    sprintf("- **Receivers PPG -> QB YPG:** r = %s (R-squared %s), %s more QB YPG per 1 receiver PPG, %s, n = %d.",
            fmt(rec$r), fmt(rec$r_squared), fmt(rec$slope, 1), p_phrase(rec$p_value), rec$n),
    "", "### Does QB volume add anything beyond last season's production?", "",
    md_table(dplyr::transmute(res$controlled, Role = role, n,
                              `PPG per 25 QB YPG` = fmt(ppg_per_25_ypg), `p-value` = fmt_p(p_value),
                              `R-sq, role history only` = fmt(r_squared_role_only),
                              `R-sq, + QB YPG` = fmt(r_squared_with_qb))),
    "", "![Tiers](output/tiers.png)", "",
    change_markdown(res$changes), "",
    sprintf("### %d projections (provisional)", res$base_season + 1), "",
    md_table(dplyr::transmute(top, Team = team, QB = qb, `QB YPG` = fmt(pass_ypg, 1),
                              `WR1 PPG` = fmt(wr1_ppg, 1),
                              `80% interval` = paste0(fmt(wr1_lo, 1), "-", fmt(wr1_hi, 1)))),
    "", "Full table: [output/projections.csv](output/projections.csv)", "",
    "![Projections](output/projections.png)"
  )
}

change_markdown <- function(ch) {
  f <- ch$fits; b <- ch$boot
  c(
    "### Which side drives the other? (change analysis)", "",
    md_table(tibble::tibble(
      Change = f$label, `Changes (n)` = f$n_changes, `Stayers (n)` = f$n,
      `Typical change` = c(sprintf("%s QB YPG", fmt(f$typical_change[1], 0)),
                           sprintf("%s WR1 PPG", fmt(f$typical_change[2], 1))),
      `Effect on stayer` = c(sprintf("%s WR PPG", fmt(f$typical_effect[1], 1)),
                             sprintf("%s QB YPG", fmt(f$typical_effect[2], 1))),
      `% of typical swing` = paste0(fmt(f$std_effect * 100, 0), "%"),
      `p-value` = fmt_p(f$p_value))),
    "",
    sprintf(paste("The QB direction is larger by %s points (95%% bootstrap interval %s to %s);",
                  "it came out larger in %s%% of %s resamples."),
            fmt(b$diff * 100, 0), fmt(b$diff_lo * 100, 0), fmt(b$diff_hi * 100, 0),
            fmt(b$share_a_bigger * 100, 0), format(ch$reps, big.mark = ",")),
    "", "![Change analysis](output/change_effects.png)"
  )
}

write_outputs <- function(res, dir = OUTPUT_DIR) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  readr::write_csv(res$compare, file.path(dir, "relationships.csv"))
  readr::write_csv(res$controlled, file.path(dir, "controlled.csv"))
  readr::write_csv(res$tiers, file.path(dir, "tiers.csv"))
  readr::write_csv(res$projections, file.path(dir, "projections.csv"))
  save_chart(chart_before_after(res$compare), file.path(dir, "before_after.png"), 5.5)
  save_chart(chart_tiers(res$tiers), file.path(dir, "tiers.png"), 5.5)
  readr::write_csv(dplyr::bind_cols(res$changes$fits,
                                    tibble::tibble(ci_lo = c(res$changes$boot$a_lo, res$changes$boot$b_lo),
                                                   ci_hi = c(res$changes$boot$a_hi, res$changes$boot$b_hi))),
                   file.path(dir, "changes.csv"))
  save_chart(chart_change_effects(res$changes), file.path(dir, "change_effects.png"), 4)
  save_chart(chart_projections(res$projections, res$base_season, res$weeks),
             file.path(dir, "projections.png"), 8)
}

update_readme <- function(res, path = "README.md") {
  doc <- readLines(path, warn = FALSE, encoding = "UTF-8")
  writeLines(replace_between_markers(doc, results_markdown(res)), path, useBytes = TRUE)
}

# ABS Analytics Project | Exploratory analysis and figures
# Run from the project root: source("R/08_visualizations.R")
library(tidyverse)

# 1. Load data and prepare analysis subsets -----------------------
test_abs <- readRDS("data/database/test_abs.rds")
stopifnot(all(c("abs_impact_score", "challenge_side", "batting_run_diff") %in% names(test_abs)))
dir.create("figures", showWarnings = FALSE, recursive = TRUE)

abs_all <- test_abs %>%
  mutate(challenge_side = factor(challenge_side, levels = c("Defense", "Offense")),
         # Either possible call could end the plate appearance.
         terminal_situation = if_else(balls_before_pitch == 3 | strikes_before_pitch == 2,
                                      "Potential PA-ending", "Non-terminal"))
# Apply the same score restriction to successful and failed challenges.
abs_wp <- abs_all %>%
  filter(between(batting_run_diff, -5, 5), !is.na(abs_impact_score))

min_player_challenges <- 20
min_location_challenges <- 10
side_colors <- c(Defense = "#245783", Offense = "#D88736")
wp_note <- "AIS = estimated challenging-team win probability gain (percentage points).\nWP analysis: pre-pitch score difference within 5 runs; available AIS only."

theme_set(theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 17),
        plot.subtitle = element_text(color = "grey35"),
        plot.caption = element_text(hjust = 0, size = 9, color = "grey40"),
        panel.grid.minor = element_blank(), legend.position = "bottom",
        strip.text = element_text(face = "bold"),
        plot.margin = margin(12, 20, 12, 12)))

save_figure <- function(plot, filename, width = 10, height = 6) {
  ggsave(file.path("figures", filename), plot = plot,
         width = width, height = height, dpi = 300, bg = "white")
}

# 2. Offense vs defense ------------------------------------------
side_accuracy <- abs_all %>% group_by(challenge_side) %>%
  summarise(challenges = n(), successful = sum(overturned),
            success_rate = mean(overturned) * 100,
            avg_run_value = mean(challenge_re_value), .groups = "drop")
side_impact <- abs_wp %>% group_by(challenge_side) %>%
  summarise(wp_challenges = n(), wp_success_rate = mean(overturned) * 100,
            avg_ais = mean(abs_impact_score),
            successful_ais = mean(abs_impact_score[overturned]), .groups = "drop")
side_summary <- left_join(side_accuracy, side_impact, by = "challenge_side")
print(side_summary)
fig1 <- side_summary %>%
  select(challenge_side, wp_success_rate, avg_ais, successful_ais) %>%
  pivot_longer(-challenge_side, names_to = "metric", values_to = "value") %>%
  mutate(metric = factor(metric, levels = c("wp_success_rate", "avg_ais", "successful_ais"),
                         labels = c("Success rate (%)", "AIS per attempt (pp)", "AIS per success (pp)"))) %>%
  ggplot(aes(challenge_side, value, fill = challenge_side)) +
  geom_col(width = .65) + geom_text(aes(label = sprintf("%.2f", value)), vjust = -.4) +
  facet_wrap(~metric, scales = "free_y") + scale_fill_manual(values = side_colors) +
  scale_y_continuous(expand = expansion(mult = c(0, .18))) +
  labs(title = "Accuracy and impact tell different stories", subtitle = "Offensive and defensive challenges in the same WP analysis subset",
       x = NULL, y = NULL, caption = wp_note) + theme(legend.position = "none")
save_figure(fig1, "01_offense_defense.png")

# 3. Player leaderboards -----------------------------------------
player_accuracy <- abs_all %>% filter(!is.na(challenging_player), challenging_player != "") %>%
  group_by(challenging_player) %>%
  summarise(challenges = n(), successful = sum(overturned), success_rate = mean(overturned)*100,
            total_run_value = sum(challenge_re_value), .groups = "drop")
player_impact <- abs_wp %>% filter(!is.na(challenging_player), challenging_player != "") %>%
  group_by(challenging_player) %>%
  summarise(wp_challenges = n(), wp_success_rate = mean(overturned)*100,
            total_ais = sum(abs_impact_score), avg_ais = mean(abs_impact_score), .groups = "drop")
player_leaderboard <- left_join(player_accuracy, player_impact, by = "challenging_player") %>%
  mutate(wp_coverage = coalesce(wp_challenges, 0L)/challenges*100) %>% arrange(desc(total_ais))
qualified_players <- player_leaderboard %>% filter(wp_challenges >= min_player_challenges)
print(head(player_leaderboard, 15), width = Inf)
print(head(arrange(qualified_players, desc(avg_ais)), 15), width = Inf)

fig2 <- player_leaderboard %>% filter(!is.na(total_ais)) %>% slice_max(total_ais, n = 15, with_ties = FALSE) %>%
  ggplot(aes(total_ais, reorder(challenging_player, total_ais))) +
  geom_col(fill = "#245783") + geom_text(aes(label = sprintf("%.1f", total_ais)), hjust = -.15) +
  scale_x_continuous(expand = expansion(mult = c(0, .18))) +
  labs(title = "Players generating the most cumulative ABS value", x = "Total AIS (summed pp)", y = NULL, caption = wp_note)
save_figure(fig2, "02_player_total_ais.png", height = 7)

fig3 <- qualified_players %>% slice_max(avg_ais, n = 15, with_ties = FALSE) %>%
  ggplot(aes(avg_ais, reorder(challenging_player, avg_ais))) +
  geom_col(fill = "#245783") + geom_text(aes(label = sprintf("%.2f", avg_ais)), hjust = -.15) +
  scale_x_continuous(expand = expansion(mult = c(0, .18))) +
  labs(title = "Most impactful challengers per attempt", subtitle = paste("Minimum", min_player_challenges, "eligible attempts"),
       x = "Average AIS (pp)", y = NULL, caption = wp_note)
save_figure(fig3, "03_player_average_ais.png", height = 7)

# 4. Player accuracy versus impact, separated by challenge side ---
player_side <- abs_wp %>% filter(!is.na(challenging_player), challenging_player != "") %>%
  group_by(challenging_player, challenge_side) %>%
  summarise(challenges = n(), success_rate = mean(overturned)*100,
            avg_ais = mean(abs_impact_score), .groups = "drop") %>%
  filter(challenges >= min_player_challenges)
labels <- player_side %>% group_by(challenge_side) %>% slice_max(avg_ais, n = 3, with_ties = FALSE) %>% ungroup()
fig4 <- ggplot(player_side, aes(success_rate, avg_ais, color = challenge_side)) +
  geom_vline(xintercept = mean(abs_wp$overturned)*100, linetype = "dashed", color = "grey60") +
  geom_hline(yintercept = mean(abs_wp$abs_impact_score), linetype = "dashed", color = "grey60") +
  geom_point(aes(size = challenges), alpha = .75) +
  scale_color_manual(values = side_colors) + scale_size_area(max_size = 9) +
  labs(title = "Does challenge accuracy translate into impact?", subtitle = paste("Minimum", min_player_challenges, "eligible attempts per player and side; dashed lines = overall averages"),
       x = "Challenge success rate (%)", y = "Average AIS (pp)", color = NULL, size = "Attempts", caption = wp_note)
if (requireNamespace("ggrepel", quietly = TRUE)) {
  fig4 <- fig4 + ggrepel::geom_text_repel(data = labels, aes(label = challenging_player), size = 3, show.legend = FALSE, seed = 42)
} else {
  fig4 <- fig4 + geom_text(data = labels, aes(label = challenging_player), vjust = -1, size = 3, check_overlap = TRUE, show.legend = FALSE)
}
save_figure(fig4, "04_player_accuracy_impact.png", height = 7)

# 5. Pre-pitch count heatmaps ------------------------------------
count_summary <- function(data) {
  data %>% group_by(challenge_side, balls_before_pitch, strikes_before_pitch) %>%
    summarise(challenges = n(), success_rate = mean(overturned)*100,
              avg_ais = mean(abs_impact_score, na.rm = TRUE), .groups = "drop")
}
count_all <- count_summary(abs_all)
count_wp <- count_summary(abs_wp)
count_plot <- function(data, metric, title, legend, caption) {
  ggplot(data, aes(factor(strikes_before_pitch, levels = 0:2), factor(balls_before_pitch, levels = 3:0), fill = .data[[metric]])) +
    geom_tile(color = "white", linewidth = 1) +
    geom_text(aes(label = paste0(sprintf("%.2f", .data[[metric]]), "\n(n=", challenges, ")")), size = 3.5) +
    facet_wrap(~challenge_side) + scale_fill_gradient(low = "#F3F6FA", high = "#669AC0") +
    coord_equal() + labs(title = title, x = "Strikes before pitch", y = "Balls before pitch", fill = legend, caption = caption) +
    theme(panel.grid = element_blank())
}
fig5 <- count_plot(count_all, "success_rate", "Challenge success rate by count", "Success (%)", "All recorded challenges; n = attempts in each cell.")
fig6 <- count_plot(count_wp, "avg_ais", "Challenge impact by count", "Average AIS", wp_note)
save_figure(fig5, "05_count_success.png", height = 6)
save_figure(fig6, "06_count_impact.png", height = 6)

# 6. Pitch locations ---------------------------------------------
# No exact strike-zone boundary is drawn: batter-specific ABS heights
# have not been verified. Locations are plotted as recorded.
location_data <- abs_all %>% filter(is.finite(plate_x), is.finite(plate_z)) %>%
  mutate(outcome = if_else(overturned, "Overturned", "Upheld"))
fig7 <- ggplot(location_data, aes(plate_x, plate_z, color = outcome)) +
  geom_point(alpha = .35, size = 1.3) + facet_wrap(~challenge_side) + coord_equal() +
  scale_color_manual(values = c(Overturned = "#237D65", Upheld = "#B64E48")) +
  labs(title = "Where are pitches challenged?", x = "Horizontal plate location (ft)", y = "Vertical plate location (ft)", color = NULL,
       caption = "Recorded challenged pitches only; exact batter-specific strike-zone boundaries are unavailable.")
save_figure(fig7, "07_pitch_locations.png", height = 7)

bin_width <- .25
location_bins <- location_data %>%
  mutate(x_bin = (floor(plate_x/bin_width)+.5)*bin_width,
         z_bin = (floor(plate_z/bin_width)+.5)*bin_width) %>%
  group_by(challenge_side, x_bin, z_bin) %>%
  summarise(challenges = n(), success_rate = mean(overturned)*100, .groups = "drop") %>%
  filter(challenges >= min_location_challenges)
fig8 <- ggplot(location_bins, aes(x_bin, z_bin, fill = success_rate)) +
  geom_tile(width = bin_width, height = bin_width, color = "white", linewidth = .2) +
  facet_wrap(~challenge_side) + coord_equal() +
  scale_fill_gradient(low = "#F4E5D5", high = "#245783", limits = c(0,100)) +
  labs(title = "Where do challenges succeed?", subtitle = paste("0.25-ft bins; minimum", min_location_challenges, "attempts per bin"),
       x = "Horizontal plate location (ft)", y = "Vertical plate location (ft)", fill = "Success (%)",
       caption = "Blank cells have insufficient data. Rates are conditional on a challenge being attempted.")
save_figure(fig8, "08_location_success.png", height = 7)

# 7. Team performance --------------------------------------------
team_accuracy <- abs_all %>% group_by(challenging_team) %>%
  summarise(challenges = n(), success_rate = mean(overturned)*100, .groups = "drop")
team_impact <- abs_wp %>% group_by(challenging_team) %>%
  summarise(wp_challenges = n(), total_ais = sum(abs_impact_score), avg_ais = mean(abs_impact_score), .groups = "drop")
team_leaderboard <- left_join(team_accuracy, team_impact, by = "challenging_team") %>%
  mutate(wp_coverage = coalesce(wp_challenges, 0L)/challenges*100) %>% arrange(desc(total_ais))
fig9 <- team_leaderboard %>% filter(!is.na(total_ais)) %>%
  ggplot(aes(total_ais, reorder(challenging_team, total_ais), fill = avg_ais)) +
  geom_col() + scale_fill_gradient(low = "#A9C6DF", high = "#245783") +
  labs(title = "Team-level ABS impact", subtitle = "Cumulative value and average value per eligible attempt", x = "Total AIS (summed pp)", y = NULL,
       fill = "Average AIS", caption = paste(wp_note, "\nTotals depend on challenge volume and games represented."))
save_figure(fig9, "09_team_impact.png", height = 10)

# 8. Potential plate-appearance-ending challenges -----------------
terminal_summary <- abs_wp %>% group_by(challenge_side, terminal_situation) %>%
  summarise(challenges = n(), success_rate = mean(overturned)*100,
            avg_ais = mean(abs_impact_score), .groups = "drop")
fig10 <- ggplot(terminal_summary, aes(terminal_situation, avg_ais, fill = challenge_side)) +
  geom_col(position = position_dodge(.75), width = .65) +
  geom_text(aes(label = sprintf("%.2f\n(n=%d)", avg_ais, challenges)), position = position_dodge(.75), vjust = -.25, size = 3.4) +
  scale_fill_manual(values = side_colors) + scale_y_continuous(expand = expansion(mult = c(0,.25))) +
  labs(title = "Impact when a plate appearance could end", subtitle = "Potential terminal situations: three balls or two strikes before the pitch",
       x = NULL, y = "Average AIS (pp)", fill = NULL, caption = wp_note)
save_figure(fig10, "10_terminal_impact.png")

# 9. Inning and score differential -------------------------------
inning_summary <- abs_wp %>%
  mutate(inning_group = pmin(inning, 10),
         score_group = case_when(abs(batting_run_diff) <= 1 ~ "0–1 runs",
                                 abs(batting_run_diff) <= 3 ~ "2–3 runs",
                                 TRUE ~ "4–5 runs")) %>%
  group_by(inning_group, score_group) %>%
  summarise(challenges = n(), avg_ais = mean(abs_impact_score), .groups = "drop") %>%
  mutate(avg_ais = if_else(challenges >= 20, avg_ais, NA_real_))
fig11 <- ggplot(inning_summary, aes(inning_group, avg_ais, color = score_group)) +
  geom_line(linewidth = .9, na.rm = TRUE) + geom_point(size = 2.5, na.rm = TRUE) +
  scale_x_continuous(breaks = 1:10, labels = c(as.character(1:9), "10+")) +
  scale_color_manual(values = c("0–1 runs" = "#245783", "2–3 runs" = "#D88736", "4–5 runs" = "#78838C")) +
  labs(title = "How does challenge impact change throughout a game?", subtitle = "Grouped by absolute pre-pitch score differential; minimum 20 attempts per group",
       x = "Inning", y = "Average AIS (pp)", color = "Score difference", caption = wp_note)
save_figure(fig11, "11_inning_impact.png")

# 10. Export summary tables --------------------------------------
write_csv(player_leaderboard, "figures/player_leaderboard.csv")
write_csv(team_leaderboard, "figures/team_leaderboard.csv")
write_csv(side_summary, "figures/side_summary.csv")
message("Finished. Figures and summary tables saved in figures/.")

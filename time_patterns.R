# ==== 4. TIME PATTERNS (Aria) =================================
library(tidyverse)
library(lubridate)

prep_time_data <- function(df, tz = "America/Los_Angeles") {
  df |>
    filter(is.na(source) | source == "audio") |>        # drop video-history rows
    mutate(
      played_local = with_tz(played_at, tz),            # played_at is in UTC!
      date    = as_date(played_local),
      year    = year(played_local),
      month   = month(played_local, label = TRUE),
      hour    = hour(played_local),
      weekday = wday(played_local, label = TRUE, week_start = 1),
      # newer Spotify exports often have skipped = NA, so fall back to the
      # "fwdbtn" end reason (user pressed next)
      is_skip = coalesce(skipped, reason_end == "fwdbtn")
    )
}

# ---- Heatmap: hour of day x weekday ----------------------------------------
plot_heatmap <- function(df, metric = c("minutes", "plays")) {
  metric <- match.arg(metric)
  d <- df |>
    group_by(weekday, hour) |>
    summarize(
      value = if (metric == "minutes") sum(minutes_played) else n(),
      .groups = "drop"
    )
  
  ggplot(d, aes(x = hour, y = fct_rev(weekday), fill = value)) +
    geom_tile(color = "white") +
    scale_fill_viridis_c(name = metric) +
    scale_x_continuous(breaks = seq(0, 23, 3)) +
    labs(title = "When do you listen?", x = "Hour of day", y = NULL) +
    theme_minimal()
}

# ---- Listening over time ----------------------------------------------------
plot_listening_timeline <- function(df, by = c("month", "week")) {
  by <- match.arg(by)
  d <- df |>
    mutate(period = floor_date(date, by)) |>
    group_by(period) |>
    summarize(hours = sum(minutes_played) / 60, .groups = "drop")
  
  ggplot(d, aes(period, hours)) +
    geom_area(alpha = 0.3) +
    geom_line() +
    labs(title = "Hours listened over time", x = NULL, y = "Hours") +
    theme_minimal()
}

# ---- Platform breakdown -----------------------------------------------------
plot_platform_breakdown <- function(df) {
  df |>
    group_by(platform_clean) |>
    summarize(hours = sum(minutes_played) / 60, .groups = "drop") |>
    mutate(platform_clean = fct_reorder(platform_clean, hours)) |>
    ggplot(aes(hours, platform_clean)) +
    geom_col() +
    labs(title = "Listening by platform", x = "Hours", y = NULL) +
    theme_minimal()
}

# ---- longest_streak(df) -----------------------------------------
longest_streak <- function(df) {
  days <- sort(unique(df$date))
  if (length(days) == 0) return(tibble(start = as.Date(NA), end = as.Date(NA), length = 0L))
  tibble(date = days,
         streak_id = cumsum(c(TRUE, diff(days) != 1))) |>
    group_by(streak_id) |>
    summarize(start = min(date), end = max(date), length = n(), .groups = "drop") |>
    arrange(desc(length)) |>
    select(-streak_id)
}

# ---- shuffle_vs_intentional(df) ---------------------------------
shuffle_summary <- function(df) {
  df |>
    filter(!is.na(shuffle)) |>                  
    group_by(shuffle) |>
    summarize(
      plays       = n(),
      hours       = sum(minutes_played) / 60,
      avg_minutes = mean(minutes_played),
      skip_rate   = mean(is_skip, na.rm = TRUE),
      .groups = "drop"
    ) |>
    mutate(mode = if_else(shuffle, "Shuffle", "Intentional"))
}

shuffle_vs_intentional <- function(df) {
  shuffle_summary(df) |>
    ggplot(aes(x = mode, y = skip_rate, fill = mode)) +
    geom_col(width = 0.6) +
    geom_text(aes(label = scales::percent(skip_rate, accuracy = 0.1)), vjust = -0.5) +
    scale_y_continuous(labels = scales::percent,
                       expand = expansion(mult = c(0, 0.15))) +
    labs(title = "Do you skip more on shuffle?",
         x = NULL, y = "Skip rate") +
    guides(fill = "none") +
    theme_minimal()
}

# ---- late_night_stats(df) ---------------------------------------
late_night_stats <- function(df, hours = 0:4) {
  late <- df |> filter(hour %in% hours)
  
  top <- late |>
    group_by(artist_name) |>
    summarize(minutes = sum(minutes_played), .groups = "drop") |>
    slice_max(minutes, n = 1, with_ties = FALSE)
  
  tibble(
    late_hours       = sum(late$minutes_played) / 60,
    share_of_total   = sum(late$minutes_played) / sum(df$minutes_played),
    top_artist       = if (nrow(top) > 0) top$artist_name else NA_character_,
    top_artist_hours = if (nrow(top) > 0) top$minutes / 60 else NA_real_
  )
}

# ---- plot_mood_by_hour(df) ---------------------
plot_mood_by_hour <- function(df, min_plays = 20) {
  matched <- df |> filter(!is.na(valence), !is.na(energy))
  pct <- scales::percent(nrow(matched) / nrow(df), accuracy = 1)
  
  matched |>
    group_by(hour) |>
    summarize(Valence = mean(valence), Energy = mean(energy),
              plays = n(), .groups = "drop") |>
    filter(plays >= min_plays) |>                  # skip hours with too little data
    pivot_longer(c(Valence, Energy), names_to = "feature", values_to = "value") |>
    ggplot(aes(x = hour, y = value, color = feature)) +
    geom_line(linewidth = 1) +
    geom_point() +
    scale_x_continuous(breaks = seq(0, 23, 3)) +
    labs(title = "How does the mood of your music change through the day?",
         subtitle = paste0("Based on the ", pct, " of plays with Spotify audio features"),
         x = "Hour of day", y = "Average (0 to 1)", color = NULL) +
    theme_minimal()
}

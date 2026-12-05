# 1. Packages
library("dplyr")
library("ggplot2")
library("stringr")

# Read in Data
data <- read.csv("listening_data.csv")

# 2. TOP ARTISTS & TRACKS

# top_hours & top_tracks: col can either be "artist_name" or "track_name" and n can be any int from 5-20
top_hours <- function(data, col = "artist_name", n = 10) {
  if (col == "artist_name") {
    data |>
      group_by(artist_name) |>
      summarize(hours = round(sum(minutes_played) / 60, 1)) |>
      arrange(desc(hours)) |>
      head(n)
  } else {
    data |>
      group_by(track_name) |>
      summarize(hours = round(sum(minutes_played) / 60, 1)) |>
      arrange(desc(hours)) |>
      head(n)
  }
}

plot_top_hours <- function(data, col = "artist_name", n = 10) {
  label <- ""
  if(col == "artist_name") {
    label <- "Artists"
  } else {
    label <- "Tracks"
  }

  ggplot(top_hours(data, col, n), aes(x = reorder(.data[[col]], hours), y = hours)) + 
    geom_col(fill="purple") + 
    coord_flip() + 
    labs(title = paste("Top", n, label), x = label, y = "Hours listened")
}

# for the UI: sliderInput("b_n", "How many to show:", min = 5, max = 20, value = 10)

# 3. SKIP RATES

# artist_skips & plot_artist_skips: which can either be "most" or "least" and n can be any int from 5-20
artist_skips <- function(data, which = "most", n = 10) {
  if(which == "most") {
    data |>
      filter(played_at >= "2022-10-15") |>
      group_by(artist_name) |>
      summarize(num_plays = n(),
                skip_rate = mean(skipped)) |>
      filter(num_plays >= 50) |>
      arrange(desc(skip_rate)) |>
      head(n)
  } else {
    data |>
      filter(played_at >= "2022-10-15") |>
      group_by(artist_name) |>
      summarize(num_plays = n(),
                skip_rate = mean(skipped)) |>
      filter(num_plays >= 50) |>
      arrange(skip_rate) |>
      head(n)
  }
}

plot_artist_skips <- function(data, which = "most", n = 10) {
  label <- ""
  if(which == "most") {
    label <- "Most"
  } else {
    label <- "Least"
  }
  
  ggplot(artist_skips(data, which, n), aes(x = reorder(artist_name, if(which == "most") skip_rate else -skip_rate), y = skip_rate)) + 
    geom_col(fill="cyan") + 
    coord_flip() + 
    labs(title = str_c(label, "-", "skipped Artists"), x = "Artist", y = "Skip rate")
}

# 4. Discovery vs. Repeat



# 5. Summary

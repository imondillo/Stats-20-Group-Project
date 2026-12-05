# 1. Packages
library("dplyr")
library("ggplot2")
library("stringr")

# Read in Data
#data <- read.csv("listening_data.csv")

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
    geom_col(fill="#1DB954") + 
    coord_flip() + 
    labs(title = paste("Top", n, label), x = label, y = "Hours listened")
}

# for the UI: sliderInput("b_n", "How many to show:", min = 5, max = 20, value = 10)

# 3. SKIP RATES

# artist_skips & plot_artist_skips: which can either be "most" or "least" and n can be any int from 5-20
artist_skips <- function(data, which = "most", n = 10) {
  first_skip <- min(data$played_at[data$skipped %in% TRUE])
  
  rates <- data |>
    filter(played_at >= first_skip) |>
    group_by(artist_name) |>
    summarize(num_plays = n(),
              skip_rate = mean(skipped, na.rm = TRUE)) |>
    filter(num_plays >= 50)
  
  if (which == "most") {
    rates |> arrange(desc(skip_rate)) |> head(n)
  } else {
    rates |> arrange(skip_rate) |> head(n)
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
    geom_col(fill="#1DB954") + 
    coord_flip() + 
    labs(title = str_c(label, "-", "skipped Artists"), x = "Artist", y = "Skip rate")
}

# 4. DISCOVERY VS. REPEAT

discovery_by_year <- function(data) {
  data |>
    group_by(artist_name) |>
    summarize(first_year = min(year)) |>
    left_join(data, by = "artist_name") |>
    mutate(is_new = year == first_year) |>
    group_by(year) |>
    summarize(prop_new = mean(is_new)) |>
    filter(year > min(year))
}

plot_discovery <- function(data){
  ggplot(discovery_by_year(data), aes(x = year, y = prop_new)) + geom_line(color = "#1DB954", linewidth = 1) + geom_point(color = "#1DB954", size = 1) + labs(title = "New Artist Listening Over Time", x = "Year", y = "% of plays from new artists")
}

# SUMMARY
print_summary <- function(data) {
# Top artist
  top_artist <- top_hours(data, n = 1)
# Most-skipped artist
  most_skipped <- artist_skips(data, n = 1)
# % new music per year
  new_music <- discovery_by_year(data)
  best_year <- new_music$year[which.max(new_music$prop_new)]

  cat("Top artist: ", top_artist$artist_name, "\n", sep = "")
  cat("Most-skipped artist: ", most_skipped$artist_name, "\n", sep = "")
  cat("Year of most discovery: ", best_year, "\n", sep = "")
}

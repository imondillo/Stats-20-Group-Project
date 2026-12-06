# ============================================================
# Stats 20 Group Project - Combined Spotify Wrapped Shiny App
# Combined from:
#   data_cleaning.R
#   isabella_analysis.R
#   genre_mood.R
#   time_patterns.R
#   app.R
# ============================================================



# ============================================================
# SECTION: data_cleaning.R
# ============================================================

# ============================================================
# Data Cleaning
# Author: Hannah Kim [106665360]
# Date: 2026-11-26
# ============================================================

# install.packages(c("dplyr", "readr", "stringr", "stringi",
#                    "purrr", "lubridate", "jsonlite"))

library(dplyr)
library(readr)
library(stringr)
library(stringi)
library(purrr)
library(lubridate)
library(jsonlite)

feature_cols <- c(
  "popularity", "duration_ms", "explicit", "danceability", "energy", "key",
  "loudness", "mode", "speechiness", "acousticness", "instrumentalness",
  "liveness", "valence", "tempo", "time_signature", "track_genre"
)

normalize_text <- function(x) {
  x |>
    str_to_lower() |>
    stri_trans_general("Latin-ASCII") |>
    str_remove_all("\\s*[\\(\\[].*?[\\)\\]]") |>  
    str_remove_all("\\s-\\s.*$") |>               
    str_replace_all("&", "and") |>
    str_remove_all("[^a-z0-9 ]") |>
    str_squish()
}

make_key <- function(track, artist) {
  paste(normalize_text(track), normalize_text(artist), sep = "||")
}

read_streaming_history <- function(paths, file_names = basename(paths)) {
  needed <- c(
    "ts", "ms_played", "master_metadata_track_name",
    "master_metadata_album_artist_name", "master_metadata_album_album_name",
    "spotify_track_uri", "skipped", "shuffle", "platform",
    "reason_start", "reason_end"
  )
  map2_dfr(paths, file_names, function(p, nm) {
    d <- as_tibble(fromJSON(p, flatten = TRUE))
    d |>
      select(any_of(needed)) |>
      mutate(
        across(everything(), as.character),
        source = if_else(str_detect(nm, "Video"), "video", "audio")
      )
  })
}

clean_history <- function(raw) {
  raw |>
    mutate(
      played_at    = ymd_hms(ts, tz = "UTC"),
      track_name   = master_metadata_track_name,
      artist_name  = master_metadata_album_artist_name,
      album_name   = master_metadata_album_album_name,
      track_id     = str_extract(spotify_track_uri, "(?<=spotify:track:)[A-Za-z0-9]+"),
      ms_played    = as.numeric(ms_played),
      skipped      = as.logical(skipped),
      shuffle      = as.logical(shuffle),
      platform     = platform,
      reason_start = reason_start,
      reason_end   = reason_end,
      source       = source,
      .keep = "none"
    ) |>
    filter(!is.na(track_name), !is.na(artist_name), !is.na(played_at)) |>
    distinct(played_at, track_name, artist_name, ms_played, .keep_all = TRUE) |>
    mutate(
      platform_clean = case_when( 
        str_detect(str_to_lower(platform), "^ios")        ~ "iOS",
        str_detect(str_to_lower(platform), "^android")    ~ "Android",
        str_detect(str_to_lower(platform), "^windows")    ~ "Windows",
        str_detect(str_to_lower(platform), "^(os x|osx|mac)") ~ "macOS",
        str_detect(str_to_lower(platform), "^web_player") ~ "Web player",
        str_detect(str_to_lower(platform), "^partner")    ~ "Partner device",
        TRUE                                              ~ "Other"
      ), 
      minutes_played = ms_played / 60000,
      is_stream = ms_played >= 30000,   
      date    = as_date(played_at),
      year    = year(played_at),
      month   = month(played_at, label = TRUE),
      hour    = hour(played_at),
      weekday = wday(played_at, label = TRUE, week_start = 1),
      match_key = make_key(track_name, artist_name)
    ) |>
    arrange(played_at) |>
    mutate(row_id = row_number(), .before = 1)
}

prep_kaggle <- function(path) {
  k <- read_csv(path, show_col_types = FALSE) |>
    select(-any_of(c("...1", "")))
  
  genres <- k |>
    distinct(track_id, track_genre) |>
    group_by(track_id) |>
    summarise(track_genre = str_c(track_genre, collapse = "; "), .groups = "drop")
  
  k_by_id <- k |>
    distinct(track_id, .keep_all = TRUE) |>
    select(-track_genre) |>
    left_join(genres, by = "track_id") |>
    mutate(match_key = make_key(track_name, str_split_i(artists, ";", 1)))
  
  lookup_id <- k_by_id |> select(track_id, all_of(feature_cols))
  
  lookup_name <- k_by_id |>
    arrange(desc(popularity)) |>
    distinct(match_key, .keep_all = TRUE) |>
    select(match_key, all_of(feature_cols))
  
  list(by_id = lookup_id, by_name = lookup_name)
}

merge_history <- function(history, lookups) {
  by_id <- history |>
    inner_join(lookups$by_id, by = "track_id") |>
    mutate(match_type = "track_id")
  
  rest <- history |> anti_join(by_id, by = "row_id")
  
  by_name <- rest |>
    inner_join(lookups$by_name, by = "match_key") |>
    mutate(match_type = "name")
  
  unmatched <- rest |>
    anti_join(by_name, by = "row_id") |>
    mutate(match_type = "unmatched")
  
  bind_rows(by_id, by_name, unmatched) |>
    arrange(row_id) |>
    select(-match_key)
}

build_listening_dataset <- function(history_paths, kaggle_path = NULL,
                                    file_names = basename(history_paths),
                                    lookups = NULL, verbose = TRUE) {
  keep <- str_detect(file_names, "Streaming_History_(Audio|Video).*\\.json$")
  history_paths <- history_paths[keep]
  file_names    <- file_names[keep]
  
  history <- read_streaming_history(history_paths, file_names) |> clean_history()
  if (is.null(lookups)) lookups <- prep_kaggle(kaggle_path)
  out <- merge_history(history, lookups)
  
  if (verbose) {
    message("Plays after cleaning: ", nrow(out))
    print(count(out, match_type) |> mutate(pct = round(100 * n / sum(n), 1)))
  }
  out
}

# ------------------------------------------------------------
# Manual run (commented out so it does not run when app.R
# source()s this file; remove the leading "# " to run it by hand)
# ------------------------------------------------------------

# files <- list.files(
#   "Spotify Extended Streaming History",
#   pattern = "Streaming_History_(Audio|Video).*\\.json$",
#   full.names = TRUE,
#   recursive = TRUE
# )
#
# length(files)
#
# df <- build_listening_dataset(files, "dataset.csv")
#
# head(df)
#
# write.csv(df, "listening_data.csv", row.names = FALSE)

# ============================================================
# SECTION: isabella_analysis.R
# ============================================================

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
    scale_y_continuous(labels = scales::percent) +
    labs(title = str_c(label, "-", "skipped Artists"), x = "Artist", y = "Skip rate (%)")
}

# 4. DISCOVERY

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
  ggplot(discovery_by_year(data), aes(x = year, y = prop_new)) + 
    geom_line(color = "#1DB954", linewidth = 1) + geom_point(color = "#1DB954", size = 2) + 
    scale_y_continuous(labels = scales::percent) +
    labs(title = "New Artist Listening Over Time", x = "Year", y = "% of plays from new artists")
}

# ARTIST LOYALTY
artist_loyalty <- function(data, n = 10) {
  data |>
    group_by(artist_name) |>
    summarize(total_plays = n(),
              unique_listening_days = length(unique(substr(played_at, 1, 10)))) |>
    arrange(desc(unique_listening_days)) |>
    head(n)
}

plot_artist_loyalty <- function(data, n = 10) {
  ggplot(artist_loyalty(data, n), aes(x=reorder(artist_name, unique_listening_days), y=unique_listening_days)) +
    geom_col(fill="#1DB954") + 
    coord_flip() + 
    labs(title = "Most Consistently Listened-To Artists", x = "Artist", y = "Unique listening days")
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
  best_prop <- new_music$prop_new[which.max(new_music$prop_new)]
# Most Consistently Listened-To artist
  fav_artist <- artist_loyalty(data, n=1)

  cat("Top artist: ", top_artist$artist_name, ", with ", round(top_artist$hours, 0), " hours of listening time\n", sep = "")
  cat("Most-skipped artist: ", most_skipped$artist_name, ", with a skip rate of ", round(most_skipped$skip_rate * 100, 1), "%\n", sep = "")
  cat("Year of most discovery: ", best_year, ", with ", round(best_prop * 100, 1), "% of listening coming from new artists\n", sep = "")
  cat("Most consistently listened-to artist: ", fav_artist$artist_name, ", with ", fav_artist$unique_listening_days, " unique listening days\n", sep = "")
}


# ============================================================
# SECTION: genre_mood.R - (LIVIA.RMD converted into R)
# ============================================================

# ============================================================
# Person_C_Group_Project
# Author: Livia Roder
# Date: 2026-11-30
# ============================================================

# Person C Genre & Mood

# ============================================================
# Stats 20 Group Project - Spotify Shiny App
# Role: Genre & Mood
# Livia Roder
# ============================================================

## Overview
#
# Analyzes the genre and mood of the music in the listening CSV.
#
# Packages needed: dplyr, tidyr, ggplot2, ggrepel, shiny

## Functions
#
# Data
# - load_genre_data(path, local_tz = "America/Los_Angeles")
#     - Returns: a data frame of plays with genre/mood data
#
# Genre
# - top_genres(df, n = 10)
#     - Returns: table of the top n genres by hours played
# - plot_top_genres(df)
#     - Returns: bar chart of the top 10 genres by hours
# - plot_genre_by_year(df)
#     - Returns: line chart of the % of each year's listening from the top 5 genres
#
# Mood
# - add_mood(df)
#     - Returns: df with a new "mood" column (Happy / Energetic, Angry / Tense,
#       Sad / Calm, Chill / Peaceful), using 0.5 as the cutoff for valence and energy
# - mood_table(df)
#     - Returns: table of hours and % of listening in each mood
# - plot_mood_map(df)
#     - Returns: scatterplot (one dot per song, valence vs. energy, split into the 4 mood quadrants)
# - genre_fingerprint(df, n = 8)
#     - Returns: table of average valence and energy for the top n genres
# - plot_genre_fingerprint(df)
#     - Returns: scatterplot (one labeled dot per top genre on the mood map)
#
# Shiny
# - genre_mood_tab
#     - The "Genre & Mood" tab (UI object, not a function - no parentheses)
#     - Add it to the app's navbarPage(...) next to the other tabs
# - genre_mood_server(input, output, genre_data)
#     - genre_data = a reactive with the loaded data,
#       e.g. genre_data <- reactive(load_genre_data(data_path()))
#     - Call it inside the app's server function
#     - Fills in all 6 outputs on the tab and updates the slider/dropdown
#       to match the uploaded data

## Outside Functions Used
#
# separate_rows(), reorder(), coord_flip(), geom_vline() / geom_hline(),
# xlim() / ylim(), labs(), theme_minimal(), geom_text_repel(), as.POSIXct(),
# attr(), format(), nchar(), strsplit(), unlist(), unique() / sort(), range(),
# sapply(), tabPanel(), sidebarLayout(), sidebarPanel(), mainPanel(),
# sliderInput(), selectInput(), plotOutput(), tableOutput(), reactive(),
# observe(), updateSliderInput(), updateSelectInput(), renderPlot(), renderTable()
#
# Sources: tidyr.tidyverse.org, ggplot2.tidyverse.org, ggrepel.slowkow.com,
# shiny.posit.co, R documentation (?function_name)

library(dplyr)
library(shiny)
library(tidyr)
library(ggplot2)
library(ggrepel)

# Goal: Analyzing genre and mood of music

# Load and Clean the Data

load_genre_data <- function(path, local_tz = "America/Los_Angeles") {
  df <- read.csv(path)
  
  
  df <- df |>
    # only keep the plays that have genre / audio-feature / mood data
    filter(match_type != "unmatched") |>
    select(played_at, track_name, artist_name, minutes_played, year, 
           track_genre, valence, energy, danceability)
  
  # Data Cleaning - songs played at exactly midnight don't have a corresponding time, so add the time back
  
  # a date with no time is exactly 10 characters long
  df$played_at <- ifelse(nchar(df$played_at) == 10,
                         paste(df$played_at, "00:00:00"), df$played_at) # append "00:00:00" to the date it is played at
  
  # convert the played_at column from text into real date-times
  
  df$played_at <- as.POSIXct(df$played_at, format = "%Y-%m-%d %H:%M:%S", tz = "UTC")
  
  
  # change the time zone that played_at is displayed in (UTC) to the local time zone
  
  attr(df$played_at, "tzone") <- local_tz 
  
  # create a new hour column
  df$hour <- as.numeric(format(df$played_at, "%H"))
  df
}


# Identify Top Genres

top_genres <- function(df, n = 10) {
  
  df |>
    # some rows have several genres, so split it into one row per genre. all the other columns are copied onto each new row
    separate_rows(track_genre, sep = "; ") |>
    
    group_by(track_genre) |>
    summarize(hours = sum(minutes_played) / 60) |>
    arrange(desc(hours)) |>
    head(n)
}

# Plot top genres

plot_top_genres <- function(df) {
  ggplot( data = top_genres(df), mapping = aes(x = reorder(track_genre, hours), y = hours)) +
    geom_col(fill = "#1DB954") + 
    coord_flip() +
    labs(title = "Top 10 Genres by Hours Played", x = NULL, y = "Hours played") + 
    theme_minimal()
}

# Genre Over Time
# Q: For each year, what share of my listening came from each of my top 5 genres?

# % of each year's listening that. came from each of the top 5 genres

plot_genre_by_year <- function(df) {
  # FILTER DATA
  # creates a df called by_year
  
  # returns a table for the 5 biggest genres and pulls out just the names
  top5 <- top_genres(df, 5)$track_genre
  
  by_year <- df |>
    separate_rows(track_genre, sep = "; ") |>
    group_by(year, track_genre) |>
    # collapses each group to one row with its total minutes
    summarize(minutes = sum(minutes_played), .groups = "drop") |> # .groups = "drop" removes the grouping afterward, so you can regroup by year only
    group_by(year) |>
    
    # add a pct column to find the percentage of minutes listened per genre out of the overall year
    mutate(pct = minutes / sum(minutes) * 100) |>
    filter(track_genre %in% top5)
  
  # PLOT:
  ggplot( data = by_year, mapping = aes(x = year, y = pct, color = track_genre)) +
    geom_line(linewidth = 1) +
    labs(title = "How My Top Genres Changed Over Time", 
         x = "Year", 
         y = "% of listening time",
         color = "Genre") +
    theme_minimal()
}


# Mood
#
# Valence = How happy a song sounds (scale = 0 to 1)
#
# Energy = how intense it feels (scale = 0 to 1)
#
# add_mood() Gives each play (row) a mood label

add_mood <- function(df) {
  df |>
    mutate(mood = ifelse(valence >= 0.5 & energy >= 0.5, "Happy / Energetic",
                         ifelse(valence < 0.5 & energy >= 0.5, "Angry / Tense",
                                ifelse(valence < 0.5 & energy < 0.5, "Sad / Calm", "Chill / Peaceful"))))
  
}

# moode_table() give the percantage of listening for each mood

mood_table <- function(df) {
  add_mood(df) |>
    group_by(mood) |>
    summarize(hours = sum(minutes_played) / 60) |>
    mutate(pct = round(hours / sum(hours) * 100, 1)) |>
    arrange(desc(pct))
}

# Creates a scatter plot, based on the song's valence and energy

plot_mood_map <- function(df) {
  
  songs <- add_mood(df) |> 
    # keeps one row per song
    distinct(track_name, artist_name, .keep_all = TRUE)
  
  ggplot(songs, aes(x = valence, y = energy, color = mood)) +
    geom_point(alpha = 0.5) +
    
    # plot the two lines that split the plot into the 4 mood quadrants
    geom_vline(xintercept = 0.5, linetype = "dashed") +
    geom_hline(yintercept = 0.5, linetype = "dashed") +
    labs(title = "Mood Map of My Music",
         x = "Valence (sad -> happy)", y = "Energy (calm -> intense)") +
    theme_minimal()
}

# Genre Mood Fingerprint
# Q: What does each of my top genres "feel like"?

# average valence and energy for each of the top genres
genre_fingerprint <- function(df, n = 8) {
  
  df |>
    separate_rows(track_genre, sep = "; ") |> # split multi-genre plays
    filter(track_genre %in% top_genres(df, n)$track_genre) |>   # keep only the top genres
    group_by(track_genre) |>
    summarize(valence = round(mean(valence), 2),
              energy  = round(mean(energy), 2)) |>
    arrange(desc(valence))                            # happiest genre first
}

# PLOT IT

# each genre is one labeled dot on the mood map
plot_genre_fingerprint <- function(df) {
  
  ggplot(genre_fingerprint(df), aes(x = valence, y = energy, label = track_genre)) +
    
    geom_point(color = "#1DB954", size = 3) +
    geom_text_repel(size = 4) +                                   # genre names that do not overlap
    
    geom_vline(xintercept = 0.5, linetype = "dashed") +
    geom_hline(yintercept = 0.5, linetype = "dashed") +
    
    xlim(0.3, 0.8) + ylim(0.3, 0.9) +                             # zoom in so the dots spread out
    
    labs(title = "Mood Fingerprint of My Top Genres",
         x = "Average valence (sad -> happy)", y = "Average energy (calm -> intense)") +
    theme_minimal()
}




# Shiny Tab

# Creates one tab in the app called "Genre & Mood"

genre_mood_tab <- tabPanel("Genre & Mood",
                           
                           sidebarLayout(
                             
                             sidebarPanel(
                               
                               # Year range slider
                               sliderInput("c_years", "Years",
                                           min = 2019, max = 2026,
                                           value = c(2019, 2026), sep = ""),
                               
                               # Genre dropdown
                               selectInput("c_genre",
                                           "Pick a genre for the mood charts",
                                           choices = "All genres")
                             ),
                             mainPanel(
                               # Create subtabs for each graph
                               tabsetPanel(
                                 #Subtab 1 -  top Genres
                                 tabPanel("Top Genres",
                                          plotOutput("c_top_genres") ),
                                 # Subtab 2: Genre Trends Over Time
                                 tabPanel("Genre Trends",
                                          plotOutput("c_genre_time")),
                                 #Subtab 3: Mood Map
                                 tabPanel("Mood Map",
                                          plotOutput("c_mood_map"),
                                          tableOutput("c_mood_table")),
                                 # Subtab 4 Genre fingerprint
                                 tabPanel("Genre Fingerprint",
                                          plotOutput("c_fingerprint"),
                                          tableOutput("c_fingerprint_table")
                                 )))))

# build the server
# input = holds the current value of every slider and drop down
# output = where you send charts and tables
# genre_data is the loaded data, passed in as a reactive

genre_mood_server <- function(input, output, genre_data) {
  # after the data is laoded, set the year slider and genre drop down
  observe({
    years <- range(genre_data()$year)   # earliest and latest year in the data
    updateSliderInput(inputId = "c_years", min = years[1], max = years[2], value = years)
    
    # build the list of genres for the drop down
    genre_lists <- strsplit(genre_data()$track_genre, "; ")
    all_genres <- unlist(genre_lists) # turn into a vector
    all_genres <-  sort(unique(all_genres)) # remove repeats and alphabetical order
    updateSelectInput(inputId = "c_genre", choices = c("All genres", all_genres))
  })
  
  
  
  # filter the data by the chosen years chosen on the slider
  # by using a reactive variable, the data updates and recalculates by itself every the the slider moves
  year_data <- reactive(
    genre_data() |> 
      
      # keeps only the plays between teh sldier's two handles
      filter(year >= input$c_years[1], year <= input$c_years[2]))
  
  # create another reactive variable that reruns whenever the dropdown, the slider, or the data changes
  mood_data <- reactive({
    
    # if all genres are selected there is nothing to filer
    if (input$c_genre == "All genres") 
      return(year_data())
    
    # runs only when a specific genre is picked
    
    # split each play's genres:
    genre_lists <- strsplit(year_data()$track_genre, "; ")
    
    # for one plays genres, check if the chosen genre is one of them
    check_genre <- function(genres) {
      input$c_genre %in% genres
    }
    
    # run that check on every play -> TRUE / FALSE for each row
    has_genre <- sapply(genre_lists, check_genre)
    
    # only return the data that belongs to that genre
    year_data()[has_genre, ]
  })
  
  # take the function, run them on the filtered data, and send the results to the screen
  output$c_top_genres <- renderPlot(plot_top_genres(year_data()))
  output$c_genre_time <- renderPlot(plot_genre_by_year(year_data()))
  output$c_mood_map <- renderPlot(plot_mood_map(mood_data()))
  output$c_mood_table <- renderTable(mood_table(mood_data()))
  output$c_fingerprint <- renderPlot(plot_genre_fingerprint(year_data()))
  output$c_fingerprint_table <- renderTable(genre_fingerprint(year_data()))
}


# Demo Results Chunk
# (commented out so it does not run every time this file is source()d by app.R;
#  remove the leading "# " on each line to run it on its own)

# Results

# genre_data <- load_genre_data("listening_data.csv")
#
# plot_top_genres(genre_data)
#
# plot_genre_by_year(genre_data)
#
# plot_mood_map(genre_data)
#
# mood_table(genre_data)
#
# plot_genre_fingerprint(genre_data)
#
# genre_fingerprint(genre_data)

# ============================================================
# SECTION: time_patterns.R
# ============================================================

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


# ============================================================
# SECTION: app.R - Kyle Seshiki
# ============================================================

# installing necessary libraries
library(shiny)
library(bslib)
library(dplyr)
library(tidyr)
library(ggplot2)
library(ggrepel)
library(stringr)
library(forcats)
library(lubridate)

# increasing storage size for uploading
options(shiny.maxRequestSize = 200 * 1024^2)

# sourcing other files 

# START of ui
ui <- navbarPage("My Spotify Wrapped",
  # setting theme
  theme = bs_theme(
    version = 5,
    bg = "#1E2028",
    fg = "#ECECEC",
    primary = "#1DB954",
    base_font = font_google("Montserrat")
  ),
  inverse = TRUE,
  # uploading feature?
  tabPanel("Upload",
           fluidRow(
             column(6, offset = 3,
                    h3("Load your data"),
                    p("Upload your spotify listening data (JSON). If you skip this,",
                      "the app uses the default file in the project folder."),
                    fileInput("json_files", "Choose JSON file", multiple = TRUE,
                              accept = ".json"),
                    textOutput("data_status")
             )
           )
  ),
  # artists & tracks
  tabPanel("Artists & Tracks",
    sidebarLayout(
    sidebarPanel(
      conditionalPanel("input.b_tabs == 'Top Listened'",
        selectInput("b_col", "Show top: ",
        choices = c("Artists" = "artist_name", "Tracks" = "track_name"))
        ),
      conditionalPanel("input.b_tabs == 'Top Listened' || input.b_tabs == 'Skip Rates' || input.b_tabs == 'Loyalty'",
        sliderInput("b_n", "How many to show:", min = 5, max = 20, value = 10)
        ),
      conditionalPanel("input.b_tabs == 'Skip Rates'",
        radioButtons("b_which", "Skip rates:",
        choices = c("Most skipped" = "most", "Least skipped" = "least"))
            )
        ),
  mainPanel(
    tabsetPanel(id = "b_tabs",
    tabPanel("Top Listened",
      plotOutput("b_top_hoursPL"),
      tableOutput("b_top_hoursTB")),
    tabPanel("Skip Rates",
      plotOutput("b_skipPL"),
      tableOutput("b_skipTB")),
    tabPanel("Discovery",
      plotOutput("b_discoveryPL")),
    tabPanel("Loyalty",
      plotOutput("b_loyaltyPL"),
      tableOutput("b_loyaltyTB")),
    tabPanel("Summary",
      verbatimTextOutput("b_summary"))
               )
             )
           )
  ),
  
  # time patterns
  tabPanel("Time Patterns",
   sidebarLayout(
     sidebarPanel(
       conditionalPanel("input.t_tabs == 'When I listen'",
       radioButtons("t_metric", "Heatmap shows:",
                    choices = c("Minutes" = "minutes", "Plays" = "plays")),
       selectInput("t_by", "Timeline grouped by: ",
                    choices = c("Month" = "month", "Week" = "week")),
       ),
       conditionalPanel("input.t_tabs == 'Late Night'",
          sliderInput("t_hours", "Late-night hours: ",
                   min = 0, max = 23, value = c(0,4))
       ),
       conditionalPanel("input.t_tabs == 'Mood by hour'",
          sliderInput("t_minplays", "minimum plays per hour (mood chart):",
                   min = 5, max = 100, value = 20)
       )
     ),
   mainPanel(
     tabsetPanel(id = "t_tabs",
       tabPanel("When I listen",
                plotOutput("t_heatmap"),
                plotOutput("t_timeline")),
       tabPanel("Platforms & streaks",
                plotOutput("t_platform"),
                tableOutput("t_streak")),
       tabPanel("Shuffle",
                plotOutput("t_shufflePL"),
                tableOutput("t_shuffleTB")),
       tabPanel("Late Night",
                tableOutput("t_late")),
       tabPanel("Mood by hour",
                plotOutput("t_mood"))
     )
   )
   )
   
  ),
  genre_mood_tab
           
) #END of ui 


# server (data stuff)
server <- function(input, output) {
  data_path <- reactive({
    if (is.null(input$json_files)) {
      "https://raw.githubusercontent.com/imondillo/Stats-20-Group-Project/refs/heads/main/listening_data.csv"
    } else {
      shiny::validate(need(
        any(grepl("Streaming_History_(Audio|Video).*\\.json$", input$json_files$name)),
        "Please select the Streaming_History_Audio_....json files from Spotify."))
      
      withProgress(message = "cleaning your data...", {
        # load the Kaggle data only now, when it is needed
        lookups <- prep_kaggle("https://raw.githubusercontent.com/imondillo/Stats-20-Group-Project/refs/heads/main/dataset.csv")
        
        # skip Video history files, which cost memory
        keep <- grepl("Streaming_History_Audio.*\\.json$", input$json_files$name)
        
        df <- build_listening_dataset(
          input$json_files$datapath[keep],
          file_names = input$json_files$name[keep],
          lookups = lookups,
          verbose = FALSE)
        
        tmp <- tempfile(fileext = ".csv")
        write.csv(df, tmp, row.names = FALSE)
        
        # free memory before the tabs load their own copies
        rm(df, lookups)
        gc()
        tmp
      })
    }
  })
  
  data <- reactive(read.csv(data_path()))
  
  output$data_status <- renderText({
    paste("Currently using", nrow(data()), "plays.")
  })

  # top artists/tracks
  output$b_top_hoursPL  <- renderPlot(plot_top_hours(data(), input$b_col, input$b_n) + theme_minimal())
  output$b_top_hoursTB <- renderTable(top_hours(data(), input$b_col, input$b_n))
  output$b_skipPL  <- renderPlot(plot_artist_skips(data(), input$b_which, input$b_n) + theme_minimal())
  output$b_skipTB <- renderTable(artist_skips(data(), input$b_which, input$b_n))
  output$b_discoveryPL <- renderPlot(plot_discovery(data()) + theme_minimal() )
  output$b_loyaltyPL  <- renderPlot(plot_artist_loyalty(data(), input$b_n)+ theme_minimal())
  output$b_loyaltyTB<- renderTable(artist_loyalty(data(), input$b_n))
  output$b_summary <- renderPrint(print_summary(data()))
  
  #time patterns
  time_data <- reactive({
    d <- data()
    d$played_at <- ymd_hms(d$played_at, tz = "UTC", truncated = 3)
    prep_time_data(d)
  })
  
  output$t_heatmap  <- renderPlot(plot_heatmap(time_data(), input$t_metric))
  output$t_timeline <- renderPlot(plot_listening_timeline(time_data(), input$t_by))
  output$t_platform <- renderPlot(plot_platform_breakdown(time_data()))
  output$t_streak   <- renderTable(head(longest_streak(time_data()), 5))
  output$t_shufflePL  <- renderPlot(shuffle_vs_intentional(time_data()))
  output$t_shuffleTB <- renderTable(shuffle_summary(time_data()))
  output$t_late <- renderTable(
    late_night_stats(time_data(), input$t_hours[1]:input$t_hours[2])
  )
  
  output$t_mood <- renderPlot(plot_mood_by_hour(time_data(), input$t_minplays))
  
  #livia part 
  genre_data <- reactive(load_genre_data(data_path()))
  genre_mood_server(input, output, genre_data)
}

shinyApp(ui, server)

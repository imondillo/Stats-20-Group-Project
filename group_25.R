###############################################################################
# STATS 20 GROUP PROJECT: SPOTIFY LISTENING EXPLORER (R Shiny)
# Group 25: Aria, Isabella, Hannah, Kyle, Liv
#
# HOW TO RUN: open this file in RStudio (inside the project) and click
#             "Run App", or run: shiny::runApp("group_25.R")
#
# FILE LAYOUT (each person edits ONLY their own section):
#   0. SETUP ................ 
#   1. DATA PIPELINE ........ Hannah
#   2. LISTENING ANALYSIS ... Aria and Isabella
#   3. UI / APP DEV ......... Kyle and Liv
#   
#
# AI USAGE LOG (update as you go; copy into the report's AI Usage Statement):
#   - Person 1: ...
#   - Person 2: ...
#   - Person 3: ...
#   - Person 4: ...
#   - Person 5: ...
#
# SOURCES / CITATIONS: (list APIs, tutorials, packages, StackOverflow links)
#   - ...
###############################################################################


# ==== 0. SETUP (shared) ======================================================
library(shiny)
library(tidyverse)
library(jsonlite)
library(lubridate)
library(bslib)
# Add any extra packages here, and note them in the report.

DATA_DIR <- "data/"   # relative path only, never "C:/Users/..."


# ==== 1. DATA PIPELINE (Hannah) ======================================
# Output contract: load_history() returns ONE data frame with these columns:
#   ts (POSIXct, local time), artist, track, album, ms_played, minutes,
#   skipped (logical), shuffle (logical), platform, reason_start, reason_end,
#   year, month, hour, weekday, date, is_skip (logical)
# Rules: drop incognito rows, drop IP columns, drop NA artist/track (podcasts),
#        drop plays under ~30 seconds (decide as a group).

load_history <- function(path = DATA_DIR) {
  # 1. list.files(path, pattern = "Streaming_History_Audio.*\\.json$", full.names = TRUE)
  # 2. read each with jsonlite::fromJSON(), bind_rows()
  # 3. rename: ts, master_metadata_track_name -> track,
  #            master_metadata_album_artist_name -> artist,
  #            master_metadata_album_album_name -> album
  # 4. filter: incognito_mode != TRUE, !is.na(artist), ms_played >= 30000
  # 5. mutate: minutes, ts to local time, year, month, hour, weekday, date, is_skip
  # 6. select(-starts_with("ip_addr"))
}


# ==== 2. Listening Analysis (Aria and Isabella) ==========================================
# Input: df from load_history(), plus n and a date range. Return data frames.

filter_dates <- function(df, start, end) { }

top_artists <- function(df, n = 10, by = c("minutes", "plays")) { }

top_tracks  <- function(df, n = 10, by = c("minutes", "plays")) { }

top_albums  <- function(df, n = 10, by = c("minutes", "plays")) { }

skip_rate_by_artist <- function(df, min_plays = 20) { }

plot_top_bar <- function(top_df, title) { }   # reusable ggplot bar chart


# ==== 3. GENRES =============================================
# Cache results in data/artist_genres.csv (columns: artist, genre) so the API
# is NOT called every time the app starts. Never hard-code API keys in the
# submitted file; read them from Sys.getenv() or a separate file, and explain
# in the report how to set them.

get_artist_genres <- function(artists, cache = file.path(DATA_DIR, "artist_genres.csv")) {
  # 1. read cache if it exists
  # 2. find artists NOT in cache
  # 3. call API (Last.fm artist.getTopTags or Spotify) for the new ones
  # 4. append to cache, return artist/genre table
}

add_genres <- function(df, genre_table) { }   # left_join genre onto df

top_genres <- function(df, n = 10) { }

plot_genre_over_time <- function(df, top_n = 5) { }


# ==== 4. TIME PATTERNS ======================================

plot_heatmap <- function(df) { }              # hour x weekday

plot_listening_timeline <- function(df, by = c("month", "week")) { }

longest_streak <- function(df) { }            # most consecutive days listened

shuffle_vs_intentional <- function(df) { }

plot_platform_breakdown <- function(df) { }

late_night_stats <- function(df) { }          # e.g. share of minutes 12am-5am


# ==== 5. UI / SERVER (Kyle and Liv) ========================================
# Shared sidebar filters feed every tab through one reactive: filtered().
# Stretch: fileInput so anyone can upload their own history.

ui <- page_sidebar(
  title = "Our Listening History",
  theme = bs_theme(bootswatch = "darkly"),   # pick any theme
  sidebar = sidebar(
    dateRangeInput("dates", "Date range"),
    sliderInput("n", "Top N", min = 5, max = 25, value = 10),
    radioButtons("metric", "Rank by", c("minutes", "plays"))
    # fileInput("upload", "Upload your own history (.json)", multiple = TRUE)
  ),
  navset_card_tab(
    nav_panel("Overview"),       # total hours, unique artists/tracks, Wrapped-style summary
    nav_panel("Top Stats"),      # Person 2 outputs
    nav_panel("Genres"),         # Person 3 outputs
    nav_panel("Time Patterns"),  # Person 4 outputs
    nav_panel("About")           # data source, how built, AI usage note
  )
)

server <- function(input, output, session) {
  
  history <- reactive({
    # load_history(DATA_DIR)  (or from input$upload)
  })
  
  filtered <- reactive({
    # filter_dates(history(), input$dates[1], input$dates[2])
  })
  
  # Overview outputs ..........................................................
  
  # Top Stats outputs (Person 2) ..............................................
  
  # Genres outputs (Person 3) .................................................
  
  # Time Patterns outputs (Person 4) ..........................................
}

shinyApp(ui, server)
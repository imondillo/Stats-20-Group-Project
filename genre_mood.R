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
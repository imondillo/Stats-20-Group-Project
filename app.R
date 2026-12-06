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
source("isabella_analysis.R")
source("genre_mood.R")
source("time_patterns.R")
source("data_cleaning.R")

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
      "listening_data.csv"
    } else {
      shiny::validate(need(
        any(grepl("Streaming_History_(Audio|Video).*\\.json$", input$json_files$name)),
        "Please select the Streaming_History_Audio_....json files from Spotify."))
      
      withProgress(message = "cleaning your data...", {
        # load the Kaggle data only now, when it is needed
        lookups <- prep_kaggle("dataset.csv")
        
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
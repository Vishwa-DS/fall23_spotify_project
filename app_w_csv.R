library(shiny)
library(bslib)
library(thematic)
library(tidyverse)
library(spotifyr)
library(tree)

# Business Logic ---------------------------------------------------------------
## Read in Data ------------------ 
song_features <- read_csv("all_features.csv")
## Call thematic

thematic_shiny(font = "auto")

## Set API key
# 
# Sys.setenv(SPOTIFY_CLIENT_ID = "fcf2b0ff3a1e4afba6aee1f18f468790")
# Sys.setenv(SPOTIFY_CLIENT_SECRET = "29c4c89369344dc89bec9cd07b151f15")
# 
# access_token <- get_spotify_access_token()
# # check write_csv
# 
# # Scraping Spotify Data
# 
# # ## Artists of Interest
# artist_list <- c("Taylor Swift")
# 
# ## Artist Audio Features
# artist_audio <- get_artist_audio_features("taylor swift")
# 
# ## Artist ID
# artist_id <- artist_audio %>%
#   group_by(artist_id) %>%
#   summarise()
# 
# ## Pull out all track_ids in artist_audio
# song_ids <- artist_audio %>%
#   select(track_id) %>%
#   as_vector()
# 
# ## Get Popularity of Songs + Merge with artist_audio
# 
# get_pop <- function(x) {
#   pop <- get_track(x)[c("id","popularity")]
#   pop
# }
# 
# popularity <- map(.x = song_ids, .f = get_pop) %>%
#   as_tibble() %>%
#   t() %>%
#   as_tibble() %>%
#   rename("track_id" = V1,
#          "popularity" = V2) %>%
#   mutate("track_id" = as.character(track_id),
#          "popularity" = as.numeric(popularity))
# 
# artist_audio %>%
#   left_join(popularity, by = "track_id") -> artist_audio
# 
# # ## Top 10 Tracks by Artist - might not be necessary since artist_audio includes popularity
# # top_tracks <- get_artist_top_tracks(artist_id) %>%
# #   hoist(artists, artist = "name")
# #
# ## Recommendations ?
# #recs <- get_recommendations(limit = 20, seed_artists = artist_id, seed_genres = "rock")
# 
# 
# song_features <- artist_audio %>%
#   select(danceability, energy, key, loudness, mode, speechiness, acousticness,
#          instrumentalness, liveness, valence, tempo, duration_ms, explicit,
#          track_name, album_name, key_name, mode_name, key_mode, popularity)
# 

# User Interface ---------------------------------------------------------------

ui <- fluidPage(
  # Application title
  titlePanel("Spotify Artist Analysis"),
  tabsetPanel(
    type = "pills",
    tabPanel(
      "Artist Top Tracks",
      sidebarLayout(
        sidebarPanel(
          selectInput("artist", "Select Artist",
                      choices = artist_list,
                      selected = "Taylor Swift"
          )
        ),
        mainPanel(
          tableOutput("song_table")
        )
      )
    ),
    tabPanel(
      "Song Features",
      sidebarLayout(
        sidebarPanel(
          selectInput("artist", "Select Artist",
                      choices = artist_list,
                      selected = "Taylor Swift"
          ),
          varSelectInput("x", "Select Feature 1", data = song_features),
          varSelectInput("y", "Select Feature 2", data = song_features)
        ),
        mainPanel(
          plotOutput("song_features")
        )
      ),
    ),
    tabPanel(
      "Statistical Analysis",
      sidebarLayout(
        sidebarPanel(
          selectInput("artist", "Select Artist",
                      choices = artist_list,
                      selected = "Taylor Swift"
          ), 
          checkboxGroupInput("d_c", "Which Variables?", selected = c("danceability", "energy"), choices =c("danceability", "energy", "key", "loudness", "speechiness", "acousticness", "instrumentalness", "liveness", "valence", "tempo", "duration_ms"))
        ),
        mainPanel(
          plotOutput("models")
        )
      ),
    ),
    tabPanel(
      "Song Recommendations (?)",
      sidebarLayout(
        sidebarPanel(
          selectInput("artist", "Select Artist",
                      choices = artist_list,
                      selected = "Taylor Swift"
          )
        ),
        mainPanel(
        )
      )
    )
  ) # tabsetPanel end
) # uifluid page end



# Server -----------------------------------------------------------------------

server <- function(input, output, session) {
  
  ## Tab One - Top Tracks
  output$song_table <- renderTable({
    
    song_table <- song_features  |> 
      #filter(artist %in% !!input$artist) %>%
      select(track_name, popularity, duration_ms, album_name)  |> 
      arrange(desc(popularity))
    
    song_table
  })
  
  ## Tab Two - Song Features
  
  output$song_features <- renderPlot({
    
    song_features %>%
      ggplot(aes(x = !!input$x, y = !!input$y)) +
      facet_wrap(~ album_name) +
      geom_point() +
      stat_smooth(method = "lm")
    
  })
  
  
  
  ## Tab Three - Statisitcal Analysis 
  
  output$models <- renderPlot({
    selected_vars <- input$d_c
    
    # error checking (but u already will be)
    if (length(selected_vars) == 0) {
      return(NULL)
    }
    
    #create formula for tree 
    formula <- as.formula(paste("popularity ~", paste(selected_vars, collapse = " + ")))
    
    #fit the regression tree
    reg_tree <- tree(formula, data = song_features)
    
    #plot the tree
    # plot(reg_tree)
    # text(reg_tree)
    
    cv_r <- cv.tree(reg_tree)
    
    tr_opt_r <- prune.tree(reg_tree, best = which.min(cv_r$dev))
    
    plot(tr_opt_r)
    text(tr_opt_r)
  })
  
  
  
} # server END

# Run Application --------------------------------------------------------------

shinyApp(ui = ui, server = server)
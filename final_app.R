library(shiny)
library(bslib)
library(thematic)
library(tidyverse)
library(spotifyr)
library(broom)
library(corrplot)
library(tree)

# Business Logic ---------------------------------------------------------------

## Source Data
artist_audio <- read_csv("./data/all_features.csv")

## Call thematic
thematic_shiny(font = "auto")

## Artists of Interest
artist_list <- c("Taylor Swift")

## Selecting Song Features of Interest
song_features <- artist_audio %>%
  select(danceability, energy, loudness, speechiness, acousticness,
         instrumentalness, liveness, valence, tempo, duration_ms, explicit,
         key_name, mode_name, key_mode, popularity)

## Source Introduction
source("./data/intro_html.R")


## NOTE: removed key and mode since its the same thing as key_mode
# User Interface ---------------------------------------------------------------
ui <- fluidPage(
  # Application title
  titlePanel("Spotify Artist Analysis"),
  tags$style(HTML("
      body {
        background-color: #20CA5C;
        font-family: 'Georgia', sans-serif;
      }
       .nav-pills > li.active > a,
       .nav-pills > li.active > a:focus,
       .nav-pills > li.active > a:hover {
        background-color: #D3D3D3;
        color: #FFFFFF;
      }
      .nav-pills > li > a {
        background-color: #A9A9A9;
        color: #FFFFFF;
        padding: 20px 20px;
      }
      .tab-panel {
        padding: 50px;
      }
      .sidebar-panel {
        padding: 50px;
        margin-top: 20px;
      }
      .tab-introduction {
        color: #FFFFFF;
        font-family: 'Georgia', sans-serif;
      }
    ")),
  tabsetPanel(
    type = "pills",
    tabPanel(
      "Introduction",
      intro
    ),
    tabPanel(
      "Artist's Tracks",
      sidebarLayout(
        sidebarPanel(
          selectInput("artist", "Select Artist",
                      choices = artist_list,
                      selected = "Taylor Swift"),
          varSelectInput("var", "Select Sorting Song Feature",
                         data = song_features,
                         selected = "popularity"),
          checkboxInput("top", "Top Songs?", value = TRUE),
          sliderInput("count", "Number of Tracks?",
                      value = 10,
                      min = 1,
                      max = 50)),
        mainPanel(
          tableOutput("song_table")
        )
      )
    ),
    tabPanel(
      "Song Feature Analysis",
      sidebarLayout(
        sidebarPanel(
          selectInput("artist", "Select Artist",
                      choices = artist_list,
                      selected = "Taylor Swift"),
          varSelectInput("feature", "Select Summary Feature", data = song_features,
                         selected = "popularity"),
          varSelectInput("x", "Select Plot Feature 1", data = song_features,
                         selected = "danceability"),
          varSelectInput("y", "Select Plot Feature 2", data = song_features,
                         selected = "energy"),
          checkboxInput("facet", "Facet by Albums?", value = TRUE),
          checkboxInput("lm", "Add OLS Line?", value = TRUE),
        ),
        mainPanel(
          tableOutput("average_features"),
          h4("Bivariate Feature Plot"),
          plotOutput("song_features")
        )
      ),
    ),
    tabPanel(
      "Feature Correlations",
      sidebarLayout(
        sidebarPanel(
          selectInput("artist", "Select Artist",
                      choices = artist_list,
                      selected = "Taylor Swift"
          ), 
          varSelectInput("xlm", "Select X Variable", data = artist_audio, 
                         selected="valence"),
          checkboxInput("transformx", "Log Tranform X?"),
          varSelectInput("ylm", "Select Y Variable", data = artist_audio, 
                         selected="duration_ms"), 
          checkboxInput("transformy", "Log Tranform Y?"),
        ),
        mainPanel(
          textOutput("text_lm"),
          verbatimTextOutput("lmresults"),
          textOutput("text_corr"),
          plotOutput("corr_matrix")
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
          sliderInput("bins", "Number of Bins?", value = 30, min = 1, max = 80), 
          checkboxGroupInput("d_c", "Which Variables?", 
                             selected = c("danceability", "energy"), 
                             choices = c("danceability", "energy", "key", "loudness", "speechiness", "acousticness", "instrumentalness", "liveness", "valence", "tempo", "duration_ms")) 
        ),
        mainPanel(
          textOutput("text"),
          plotOutput("popH"), 
          textOutput("text2"), 
          plotOutput("models")
        )
      ),
    )
  ) # tabsetPanel end
) # uifluid page end

# Server -----------------------------------------------------------------------

server <- function(input, output, session) {
  ## Tab One - Top Tracks
  output$song_table <- renderTable({
    if (!!input$top) {
      song_table <- artist_audio %>%
        select(track_name, !!input$var, popularity, duration_ms, explicit, album_name) %>%
        arrange(desc(!!input$var))
    } else {
      song_table <- artist_audio %>%
        select(track_name, !!input$var, popularity, duration_ms, explicit, album_name) %>%
        arrange(!!input$var)
    }
    head(song_table, n = input$count)
  })
  ## Tab Two - Song Features
  ### Table of Artist's Average Features
  output$average_features <- renderTable({
    artist_audio %>%
      select(!!input$feature) %>%
      summary() %>%
      tibble("Feature Summary" = .)
  })
  ### Bivariate Plot with Selected Features
  output$song_features <- renderPlot({
    audio_graph <- ggplot(artist_audio, aes(x = !!input$x, y = !!input$y)) +
      theme_minimal() +
      theme(
        plot.background = element_rect(fill = "#1db954"),  # Background color
        panel.background = element_rect(fill = "#FAF9F6"),  # Panel color
        text = element_text(color = "#000000")  # Text color
      ) +
      scale_color_manual(values = c("#541DB9", "#B91D34", "#B91D82")) +
      scale_fill_manual(values = c("#1DB92A", "#A21DB9", "#00A9FF"))
    
    if (is.numeric(artist_audio[[input$x]]) & is.numeric(artist_audio[[input$y]])) {
      audio_graph <- audio_graph +
        geom_point()
      if (!!input$lm) {
        audio_graph <- audio_graph +
          stat_smooth(method = "lm")
      }
    } else if (is.numeric(artist_audio[[input$x]])) {
      audio_graph <- audio_graph +
        geom_boxplot()
    } else if (is.numeric(artist_audio[[input$y]])) {
      audio_graph <- audio_graph +
        geom_boxplot()
    } else {
      audio_graph <- audio_graph +
        geom_jitter()
    }
    if (!!input$facet) {
      audio_graph <- audio_graph +
        facet_wrap(~album_name)
    }
    audio_graph
  })
  
  ## Tab Three - Statistical Analysis Linear Modeling and Correlation
  output$text_lm <- renderText({
    "The following is a summary output from a linear model. Choose an X and Y 
    variable from the sidebar panel to determine whether or not the explanatory 
    X variable has a significant effect on the Y variable and what that effect 
    is. Make sure to choose continuous variables for both X and Y or you may 
    encounter an error. Please be advised that the assumptions for a linear 
    model have not been validated for each combination of numerical variables, 
    and should be considered before analyzing the model results."
  })
  
  lmout <- reactive ({
    
    lmx <- artist_audio[[input$xlm]]
    lmy <- artist_audio[[input$ylm]]
    
    if (input$transformx) {
      lmx <- log10(lmx)
    }
    
    if (input$transformy) {
      lmy <- log10(lmy)
    }
    
    lmresults <- lm(formula = lmy~lmx, data = artist_audio)
    
    return(lmresults)
    
  })
  
  
  output$lmresults <- renderPrint({
    
    summary(lmout())
  })
  
  output$text_corr <- renderText({
    "Below is a correlation matrix of all the numerical song features. Reference
    this matrix when building linear models in order to first determine which 
    variables seem to have the strongest correlations and which relationships 
    will be most useful to explore."
  })
  
  output$corr_matrix <- renderPlot({
    
    cor_matrix <- cor(artist_audio[, c("danceability", "energy", "key", "loudness", 
                                       "speechiness", "acousticness", "instrumentalness", 
                                       "liveness", "valence", "tempo", "duration_ms")])
    
    corrplot(cor_matrix, type = "upper")
    
  })
  
  ## Tab Four - Statistical Analysis Tree
  
  output$text <- renderText({"The following histogram shows the distribution of an artist's popularity. Popularity is measured between 0 and 100. By analyzing the graph, you can see the distribution of an artist's popularity, a helpful metric to learn more about. Use the number of bins slider on the left to change the number of bins to see how that impacts the histogram when viewing for clarity."})
  
  output$text2 <- renderText({"The following plot is a regression decision tree predicting an artist's popularity as the quantitative response. Use the checkbox options on the left to see how the different variables impact the prediction of popularity. The tree has been programmed to show the optimal level of branches. At each node a variable and threshold predict the next branch, eventually showing the output of popularity."})
  
  output$popH <- renderPlot({
    plott <- ggplot(song_features, aes(x=popularity)) + 
      geom_histogram(bins = input$bins) +
      theme_minimal() +
      theme(
        plot.background = element_rect(fill = "#1db954"),  # Background color
        panel.background = element_rect(fill = "#FAF9F6"),  # Panel color
        text = element_text(color = "#000000")  # Text color
      ) +
      scale_color_manual(values = c("#541DB9", "#B91D34", "#B91D82")) +
      scale_fill_manual(values = c("#1DB92A", "#A21DB9", "#00A9FF"))
    plott
  })
  
  output$models <- renderPlot({
    selected_vars <- input$d_c
    
    # error checking (but u already will be)
    if (length(selected_vars) == 0) {
      return(NULL)
    }
    
    #create formula for tree 
    formula <- as.formula(paste("popularity ~", paste(selected_vars, collapse = " + ")))
    
    #fit the regression tree
    reg_tree <- tree(formula, data = artist_audio)
    
    #plot the tree
    # plot(reg_tree)
    # text(reg_tree)
    
    cv_r <- cv.tree(reg_tree)
    
    tr_opt_r <- prune.tree(reg_tree, best = which.min(cv_r$dev))
    
    plot(tr_opt_r)
    text(tr_opt_r)
  })
  
}# server END

# Run Application --------------------------------------------------------------

shinyApp(ui = ui, server = server)
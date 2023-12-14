intro <- tags$div(
  h3("Shiny App for Spotify Song Analysis"),
  p("The purpose of this app is to assist music analysts and businesses in
    exploring the music data of a given artist on Spotify. With millions of 
    listeners all over the world and the rise of digital streaming, analyzing 
    what makes songs popular is beneficial to any artist or major label."),
  p("For this analysis, we will be using song data from Spotify's API, with a 
    focus on one specific artist given Spotify API's request limit. The artist
    chosen for this analysis was Taylor Swift."),
  p(a("Spotify for Developers",
    href = "https://developer.spotify.com/")),
  
  
  h3("Song Features"),
  p("Spotify's song data includes interesting metrics on each track in their
          platform. These features, calculated by Spotify's streaming algorithm,
          can give us some interesting insights on how each track by an artist 
          can vary. Some features of interest we considered are the following:"),
  p(strong("Popularity:"),"The popularity of the track. The value will be between 
    0 and 100, with 100 being the most popular. Popularity is calculated by algorithm
    and is based, in the most part, on the total number of plays the track has 
    had and how recent those plays are."),
  p(strong("Danceability:"),"Describes how suitable a track is for dancing based
    on a combination of musical elements including tempo, rhythm stability, 
    beat strength, and overall regularity."),
  p(strong("Energy:"),"Energy is a measure from 0.0 to 1.0 and represents a 
    perceptual measure of intensity and activity."),
  p(strong("Loudness"),"The overall loudness of a track in decibels (dB). 
    Values typically range between -60 and 0 db."),
  p(strong("Acousticness:"),"A confidence measure from 0.0 to 1.0 of whether 
    the track is acoustic."),
  p(strong("Instrumentalness:"),"Measure from 0.0 to 1.0 predicting whether a
    track contains no vocals."),
  p(strong("Liveness:"),"Detects the presence of an audience in the recording. 
    Higher liveness values represent an increased probability that the track 
    was performed live."),
  p(strong("Valence:"),"A measure from 0.0 to 1.0 describing the musical positiveness 
    conveyed by a track."),
  p(strong("Speechiness:"),"Speechiness detects the presence of spoken words in 
    a track."),
  p("Additional information about these features and other variables can be found
    on the API documentation.")
  # https://developer.spotify.com/documentation/web-api/reference/get-several-audio-features)
)



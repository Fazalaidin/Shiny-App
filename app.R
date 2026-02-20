  library(shiny)
  library(shinydashboard)
  library(tidyverse)
  library(plotly)
  library(DT)
  library(lubridate)
  library(scales)
  library(leaflet)
  library(countrycode)
  library(treemapify)
  library(viridis)
  
  # Load Data
  df <- read.csv("Most Streamed Spotify Songs 2024.csv", encoding = "latin1")
  
  # Bersihkan data numerik
  clean_number <- function(x) as.numeric(gsub(",", "", x))
  df$Spotify.Streams <- clean_number(df$Spotify.Streams)
  df$Spotify.Playlist.Count <- clean_number(df$Spotify.Playlist.Count)
  df$YouTube.Views <- clean_number(df$YouTube.Views)
  df$TikTok.Views <- clean_number(df$TikTok.Views)
  df$Soundcloud.Streams <- clean_number(df$Soundcloud.Streams)
  df$Release.Date <- mdy(df$Release.Date)
  
  # Simulasi data negara
  set.seed(123)
  negara_simulasi <- c("USA", "UK", "Canada", "Germany", "Brazil", "France", "South Korea", "India", "Australia", "Spain")
  df$Country <- sample(negara_simulasi, nrow(df), replace = TRUE)
  
  # UI
  ui <- dashboardPage(
    skin = "green",
    dashboardHeader(
      title = span(tagList(icon("spotify"), "Spotify 2024 Dashboard")),
      tags$li(
        class = "dropdown",
        actionButton("toggleDark", label = NULL, icon = icon("adjust"), style = "margin: 10px")
      )
    ),
    dashboardSidebar(
      sidebarMenu(
        menuItem("Overview", tabName = "overview", icon = icon("dashboard")),
        menuItem("Top Songs", tabName = "topsongs", icon = icon("music")),
        menuItem("Platform Analysis", tabName = "platform", icon = icon("chart-bar")),
        menuItem("Explicit vs Clean", tabName = "explicit", icon = icon("ban")),
        menuItem("Release Trends", tabName = "trend", icon = icon("calendar-alt")),
        menuItem("Artist Stats", tabName = "artist", icon = icon("microphone")),
        menuItem("Artist Map", tabName = "map", icon = icon("globe")),
        menuItem("Raw Data", tabName = "data", icon = icon("table")),
        menuItem("Upload + ML", tabName = "mlupload", icon = icon("upload")),
        selectInput("artistFilter", "Filter by Artist", choices = c("All", sort(unique(df$Artist))), selected = "All"),
        sliderInput("yearFilter", "Filter by Release Year", min = min(year(df$Release.Date), na.rm=TRUE),
                    max = max(year(df$Release.Date), na.rm=TRUE), value = c(2020, 2024), sep = "")
      )
    ),
    dashboardBody(
      tags$head(
        tags$style(HTML("
          body.dark-mode {
            background-color: #121212 !important;
            color: #ffffff !important;
          }
          .dark-mode .box, .dark-mode .info-box, .dark-mode .value-box, 
          .dark-mode .tab-pane, .dark-mode .content-wrapper, .dark-mode .main-header, .dark-mode .main-sidebar {
            background-color: #1e1e1e !important;
            color: #ffffff !important;
          }
          .dark-mode .sidebar-menu > li > a {
            color: #ffffff !important;
          }
        ")),
        tags$script(HTML("
          Shiny.addCustomMessageHandler('toggleDarkMode', function(message) {
            document.body.classList.toggle('dark-mode');
          });
        "))
      ),
      
      tabItems(
        tabItem("overview",
                fluidRow(
                  valueBoxOutput("totalSongs"),
                  valueBoxOutput("topArtist"),
                  valueBoxOutput("avgScore")
                ),
                plotlyOutput("scoreDist")
        ),
        
        tabItem("topsongs",
                DTOutput("top10Songs"),
                plotlyOutput("top10Plot")
        ),
        
        tabItem("platform",
                fluidRow(
                  box(title = "Spotify vs YouTube", width = 6, plotlyOutput("spotifyYoutube")),
                  box(title = "TikTok vs Soundcloud", width = 6, plotlyOutput("tiktokSoundcloud"))
                )
        ),
        
        tabItem("explicit",
                plotlyOutput("explicitCompare")
        ),
        
        tabItem("trend",
                plotlyOutput("releaseTrend")
        ),
        
        tabItem("artist",
                plotlyOutput("topArtists")
        ),
        
        tabItem("map",
                plotOutput("countryTreemap", height = "600px")
        ),
        
        tabItem("data",
                DTOutput("rawTable")
        ),
        
        tabItem("mlupload",
                fluidRow(
                  box(title = "Upload Dataset", width = 6,
                      fileInput("upload_csv", "Upload CSV file", accept = ".csv")
                  )
                ),
                fluidRow(
                  box(title = "Prediksi Lagu Populer", width = 6, status = "primary",
                      plotlyOutput("mlResult")
                  ),
                  box(title = "Tabel Dataset Upload", width = 6,
                      DTOutput("uploadTable")
                  )
                )
        )
      )
    )
  )
  
  # SERVER
  server <- function(input, output, session) {
    
    observeEvent(input$toggleDark, {
      session$sendCustomMessage("toggleDarkMode", list())
    })
    
    filtered_df <- reactive({
      data <- df
      if (input$artistFilter != "All") {
        data <- data %>% filter(Artist == input$artistFilter)
      }
      data <- data %>%
        filter(year(Release.Date) >= input$yearFilter[1] & year(Release.Date) <= input$yearFilter[2])
      return(data)
    })
    
    output$totalSongs <- renderValueBox({
      valueBox(nrow(filtered_df()), "Total Songs", icon = icon("music"), color = "red")
    })
    
    output$topArtist <- renderValueBox({
      top_artist <- filtered_df() %>%
        group_by(Artist) %>%
        summarise(total_streams = sum(Spotify.Streams, na.rm = TRUE)) %>%
        arrange(desc(total_streams)) %>%
        slice(1) %>%
        pull(Artist)
      valueBox(top_artist, "Top Artist by Streams", icon = icon("star"), color = "yellow")
    })
    
    output$avgScore <- renderValueBox({
      valueBox(round(mean(filtered_df()$Track.Score, na.rm = TRUE), 1), "Average Track Score", icon = icon("chart-line"), color = "blue")
    })
    
    output$scoreDist <- renderPlotly({
      plot_ly(filtered_df(), x = ~Track.Score, type = "histogram", nbinsx = 40) %>%
        layout(title = "Track Score Distribution", xaxis = list(title = "Score"), yaxis = list(title = "Count"))
    })
    
    output$top10Songs <- renderDT({
      filtered_df() %>%
        select(Track, Artist, Spotify.Streams) %>%
        arrange(desc(Spotify.Streams)) %>%
        slice(1:10)
    })
    
    output$top10Plot <- renderPlotly({
      top10 <- filtered_df() %>%
        arrange(desc(Spotify.Streams)) %>%
        slice(1:10)
      
      plot_ly(top10, x = ~reorder(Track, Spotify.Streams), y = ~Spotify.Streams,
              type = "bar", orientation = "v", text = ~Artist) %>%
        layout(title = "Top 10 Songs by Spotify Streams", xaxis = list(title = "Track"), yaxis = list(title = "Streams"))
    })
    
    output$spotifyYoutube <- renderPlotly({
      plot_ly(filtered_df(), x = ~Spotify.Streams, y = ~YouTube.Views, type = "scatter", mode = "markers",
              text = ~Track, marker = list(size = 10)) %>%
        layout(title = "Spotify vs YouTube Views", xaxis = list(title = "Spotify Streams"), yaxis = list(title = "YouTube Views"))
    })
    
    output$tiktokSoundcloud <- renderPlotly({
      plot_ly(filtered_df(), x = ~TikTok.Views, y = ~Soundcloud.Streams, type = "scatter", mode = "markers",
              text = ~Track, marker = list(size = 10)) %>%
        layout(title = "TikTok vs SoundCloud Streams", xaxis = list(title = "TikTok Views"), yaxis = list(title = "SoundCloud Streams"))
    })
    
    output$explicitCompare <- renderPlotly({
      filtered_df() %>%
        mutate(Type = ifelse(Explicit.Track == 1, "Explicit", "Clean")) %>%
        group_by(Type) %>%
        summarise(Avg_Score = mean(Track.Score, na.rm = TRUE)) %>%
        plot_ly(x = ~Type, y = ~Avg_Score, type = "bar", color = ~Type) %>%
        layout(title = "Average Track Score by Type")
    })
    
    output$releaseTrend <- renderPlotly({
      filtered_df() %>%
        mutate(Year = year(Release.Date)) %>%
        group_by(Year) %>%
        summarise(Count = n()) %>%
        plot_ly(x = ~Year, y = ~Count, type = "bar") %>%
        layout(title = "Number of Songs Released by Year")
    })
    
    output$topArtists <- renderPlotly({
      filtered_df() %>%
        group_by(Artist) %>%
        summarise(Total = sum(Spotify.Streams, na.rm = TRUE)) %>%
        arrange(desc(Total)) %>%
        slice(1:10) %>%
        plot_ly(x = ~reorder(Artist, Total), y = ~Total, type = "bar") %>%
        layout(title = "Top 10 Artists by Spotify Streams", xaxis = list(title = "Artist"), yaxis = list(title = "Total Streams"))
    })
    
    output$countryTreemap <- renderPlot({
      artist_country <- filtered_df() %>%
        group_by(Country) %>%
        summarise(Count = n(), .groups = "drop") %>%
        filter(!is.na(Country))
      
      ggplot(artist_country, aes(area = Count, label = Country, fill = Count)) +
        geom_treemap() +
        geom_treemap_text(colour = "white", place = "centre", grow = TRUE) +
        scale_fill_viridis(option = "C", direction = -1) +
        labs(title = "Treemap: Distribusi Artis per Negara") +
        theme_minimal()
    })
    
    output$rawTable <- renderDT({
      datatable(filtered_df())
    })
    
    # === Upload Dataset + ML ===
    uploaded_data <- reactive({
      req(input$upload_csv)
      read.csv(input$upload_csv$datapath, encoding = "latin1")
    })
    
    output$mlResult <- renderPlotly({
      df_ml <- uploaded_data()
      
      clean_number <- function(x) as.numeric(gsub(",", "", x))
      df_ml$Spotify.Streams <- clean_number(df_ml$Spotify.Streams)
      df_ml$Track.Score <- clean_number(df_ml$Track.Score)
      
      df_ml <- df_ml %>%
        mutate(Stream.Class = ifelse(Spotify.Streams > median(Spotify.Streams, na.rm = TRUE), "High", "Low")) %>%
        group_by(Stream.Class) %>%
        summarise(Avg_Score = mean(Track.Score, na.rm = TRUE), Count = n(), .groups = "drop")
      
      plot_ly(df_ml, x = ~Stream.Class, y = ~Avg_Score, type = "bar", text = ~paste("Jumlah:", Count),
              marker = list(color = c("orange", "green"))) %>%
        layout(title = "Prediksi Skor Rata-rata Lagu Berdasarkan Stream Class",
               xaxis = list(title = "Stream Class"), yaxis = list(title = "Average Track Score"))
    })
    
    output$uploadTable <- renderDT({
      datatable(uploaded_data())
    })
  }
  
  # Run app
  shinyApp(ui, server)
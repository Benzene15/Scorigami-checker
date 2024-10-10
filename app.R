library(RMySQL)
library(rjson)
library(dplyr)
library(tidyr)
library(DT)
library(plotly)

color1 <- "#7A0019"
color2 <- "#FFCC33"

killDbConnections <- function () {
  all_cons <- dbListConnections(MySQL())
  print(all_cons)
  for(con in all_cons)
    +  dbDisconnect(con)
  print(paste(length(all_cons), " connections killed."))
}
killDbConnections()

get_win_lose_score <- function (score1, score2){
  if(score1 > score2){
    winScore <- score1
    loseScore <- score2
  } else{
    winScore <- score2
    loseScore <- score1
  }
  
  return(list(winScore=winScore, loseScore=loseScore))
}


# drv <- RMySQL::MySQL()
# db_creds <- rjson::fromJSON(file="database-creds.json")
# mydbrPi = dbConnect(drv, user=db_creds$user, password=db_creds$password, dbname="COLLEGEFOOTBALL", host=db_creds$host, local_infile = TRUE)
# 
# 
# # Create the SQL query
# getScores <- sprintf(
#   "SELECT COUNT(*) as numGames, 
#           GREATEST(home_points, away_points) as winnerScore, 
#           LEAST(home_points, away_points) as loserScore
#    FROM GAMES
#    GROUP BY winnerScore, loserScore;"
# )
# scores <- dbGetQuery(mydbrPi, getScores)
# 
# query <-"SELECT home_team, away_team, start_date, home_points, away_points
#              FROM GAMES
#              ORDER BY start_date DESC;"
# past_games <- dbGetQuery(mydbrPi, query)
# 
# dbDisconnect(mydbrPi)
# killDbConnections()

library(shiny)

# Define UI for application that draws a histogram
ui <- fluidPage(

    # Application title
    titlePanel("Scorigami Checker"),

    # Sidebar with a slider input for number of bins 
    sidebarLayout(
        sidebarPanel(
            numericInput(
              "score1",
              "Score 1",
              0,
              min = 0,
              max = NA,
              step = 1,
              width = NULL
            ),
            numericInput(
              "score2",
              "Score 2",
              0,
              min = 0,
              max = NA,
              step = 1,
              width = NULL
            )
        ),

        # Show a plot of the generated distribution
        mainPanel(
          textOutput("textOutput"),
          DT::dataTableOutput("tableScores"),
          plotlyOutput("plotScores")
        )
    )
)

# Define server logic required to draw a histogram
server <- function(input, output) {
    drv <- RMySQL::MySQL()
    db_creds <- rjson::fromJSON(file="database-creds.json")
    mydbrPi = dbConnect(drv, user=db_creds$user, password=db_creds$password, dbname="COLLEGEFOOTBALL", host=db_creds$host, local_infile = TRUE)
    
    
    # Create the SQL query
    getScores <- sprintf(
      "SELECT COUNT(*) as numGames, 
            GREATEST(home_points, away_points) as winnerScore, 
            LEAST(home_points, away_points) as loserScore
     FROM GAMES
     GROUP BY winnerScore, loserScore;"
    )
    scores <- dbGetQuery(mydbrPi, getScores)
    
    query <-"SELECT home_team, away_team, start_date, home_points, away_points
               FROM GAMES
               ORDER BY start_date DESC;"
    past_games <- dbGetQuery(mydbrPi, query)
    
    dbDisconnect(mydbrPi)
    killDbConnections()
    
    output$textOutput <- renderText({
      # Output the text of how many times a score has happened
      if(is.na(input$score1) | is.na(input$score2)){
        ""
      } else{
        result <- get_win_lose_score(input$score1, input$score2)
        winScore <- result$winScore
        loseScore <- result$loseScore
        scores_number <- scores %>% filter(winnerScore == winScore & loserScore == loseScore)
        
        if(nrow(scores_number)){
          paste0(winScore, "-", loseScore, " has happened ",scores_number$numGames, " times")
        
        } else{
          paste0(winScore, "-", loseScore, " is a Scorigami!")
        }
      }
    })
    
    output$tableScores <-DT::renderDataTable({
      # Generate your table data here
      if(is.na(input$score1) | is.na(input$score2)){
        winScore <- -1
        loseScore <- -1
      }
      else{
        result <- get_win_lose_score(input$score1, input$score2)
        winScore <- result$winScore
        loseScore <- result$loseScore
      }
      
      # Show past games in table
      past <- past_games %>%
        filter(
          (home_points == winScore & away_points == loseScore) | (home_points == loseScore & away_points == winScore)
        )
      # print(past)
      
      DT::datatable(past, options = list(pageLength = 5), rownames = FALSE)
    })
    
    output$plotScores <- renderPlotly({
      # Find the win and lose scores and make colors
      if(is.na(input$score1) | is.na(input$score2)){
        winScore <- -1
        loseScore <- -1
        colorScale <- colorRamp(c("white", color1))
      }
      else{
        result <- get_win_lose_score(input$score1, input$score2)
        winScore <- result$winScore + 1
        loseScore <- result$loseScore + 1
        colorScale <- colorRamp(c("white", color1, color2))
      }
      
      # Find size of plot to make
      maxLose <- max(loseScore, max(scores$loserScore + 1, na.rm = TRUE))
      maxWin <- max(winScore, max(scores$winnerScore + 1, na.rm = TRUE))
      
      # Make scores matrix for heatmap
      gradient <- FALSE
      scores_matrix <- matrix(0, maxLose, maxWin)
      for(i in 1:nrow(scores)) {
        row <- scores[i,]
        if(!is.na(row$loserScore) & !is.na(row$winnerScore) & !is.na(row$numGames)){
          r <- as.integer(row$loserScore) + 1
          c <- as.integer(row$winnerScore) + 1
          v <- as.integer(row$numGames)
          scores_matrix[r, c] <- ifelse(gradient, v, 1)
        }
      }
      colnames(scores_matrix) <- as.character(0:(ncol(scores_matrix) - 1))
      rownames(scores_matrix) <- as.character(0:(nrow(scores_matrix) - 1))
      
      # Use this to show where you are currently looking
      if(winScore >= 1 & loseScore >= 1){
        scores_matrix[loseScore, winScore] <- 2
      }
      
      # Make the actual plot
      p <- plot_ly(z=scores_matrix,
              type="heatmap",
              colors = colorScale,
              showscale = FALSE 
      ) %>%
        layout(
          title = "Scorigami Plot",
          yaxis = list(title = 'Loser Score', autorange = "reversed"),
          xaxis = list(title = 'Winner Score')
        )
      
      p
    })
}

# Run the application 
shinyApp(ui = ui, server = server, options = list(host = "0.0.0.0", port = 1234))

library(RMySQL)
library(rjson)
library(dplyr)
library(tidyr)
library(DT)

killDbConnections <- function () {
  all_cons <- dbListConnections(MySQL())
  print(all_cons)
  for(con in all_cons)
    +  dbDisconnect(con)
  print(paste(length(all_cons), " connections killed."))
}

killDbConnections()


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
          DT::dataTableOutput("tableScores")
        )
    )
)

# Define server logic required to draw a histogram
server <- function(input, output) {
    killDbConnections()
    output$textOutput <- renderText({
      # print(input$score1)
      # print(input$score2)
      winScore <- 0
      loseScore <- 0
      if(is.na(input$score1) | is.na(input$score2)){
        ""
      } else{
        if(input$score1 > input$score2){
          winScore <- input$score1
          loseScore <- input$score2
        } else{
          winScore <- input$score2
          loseScore <- input$score1
        }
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
        if(input$score1 > input$score2){
          winScore <- input$score1
          loseScore <- input$score2
        } else{
          winScore <- input$score2
          loseScore <- input$score1
        }
      }
      
      past <- past_games %>%
        filter(
          (home_points == winScore & away_points == loseScore) | (home_points == loseScore & away_points == winScore)
        )
      # print(past)
      
      DT::datatable(past, options = list(pageLength = 5), rownames = FALSE)
    })
}

# Run the application 
shinyApp(ui = ui, server = server, options = list(host = "0.0.0.0", port = 1234))

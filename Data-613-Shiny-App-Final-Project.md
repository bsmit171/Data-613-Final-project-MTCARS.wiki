#Bohannon Smith
#Data 613 Final Project Shiny App
4/19/2018


#install.packages("googlesheets")
library(googlesheets)
install.packages('rsconnect')
library(rsconnect)
library(shiny)

# Here I determine if the current working directory has a data folder.  If not,I'll make one.
if(!file.exists("./data")) {dir.create("./data")}

#Get urls for Mtcars from Google Drive. 

read.csv("https://drive.google.com/file/d/1ZW0rORoB3uuuDgB434MskUEh2uZR2D9X/view?usp=sharing")
library(shiny)
library(datasets)

data("mtcars")


mtcars$cyl<-factor(mtcars$cyl, 
                   labels = c("4 cylinders", "6 cylinders", "8 cylinders"))

mtcars$am<-factor(mtcars$am, 
                  labels = c("Automatic", "Manual"))

mtcars$vs<-factor(mtcars$vs, 
                  labels = c(" V-shaped Engine", "Stright Shape"))

mtcars$gear<-factor(mtcars$gear, 
                    labels = c("3 gears", "4 gears", "5 gears"))

mtcars$Carbs<-cut(mtcars$carb, breaks = c(1, 3, 9), 
                  labels = c("1-2 carburetors", "3 or more carburetors"), right = FALSE)

mtcars$efficiency<-cut(mtcars$mpg, breaks = c(10.30, 15.43, 19.20, 20.09 , 22.80, 33.9), 
                  labels = c("Low Mileage", "Below Average", "Average Mileage", 
                             "Above Average", "Highest Mileage"), right = TRUE)

ui <- fluidPage(
   
   # Application title
   titlePanel("Final Project: Exploring The Motor Trend Car Road Tests"),
   
   # Sidebar with a slider input for number of bins 
   sidebarLayout(
      sidebarPanel(
         sliderInput("bins", "Number of bins:", min = 1, max = 10, value = 5),
         
         br(),
         
         selectInput("variable", "Choose a Variable:",
                     c( "Gross horsepower (hp)" = "hp",
                       "Engine displacement (disp)" = "disp", 
                       "Miles per gallon (mpg)" = "mpg",
                       "Rear axle ratio (drat)" = "drat", 
                       "Weight (wt)" = "wt", 
                       "Quarter Mile Time (qsec)" = "qsec")),
         br(),
         
         selectInput("category", "Choose a category to cut:",
                  c("Cylinders" = "cyl", 
                    "Transmission" = "am", 
                    "Engine Shape" = "vs",
                    "Gears" = "gear", 
                    "Number of carburetors" = "Carbs")) , 
         br(),
         
         selectInput("mycar", "Choose Efficiency Level:", levels(mtcars$efficiency)),
         
         numericInput(inputId = "obs",
                      label = "Number of observations to view:",
                      value = 6)
         
         ),
      
      
      
      # Show a plot of the generated distribution
      mainPanel(
      fluidRow(
        column(width = 5, plotOutput("distPlot")),
        column(width = 7, plotOutput("mpgPlot"))
        ),
      
      br(),
      
      fluidRow(
        column(width = 6, plotOutput("scatPlotcut"), align="center"),
        column(width = 6, tableOutput("mytable"), align="center")
      )
      
      )
         
      )
   )

# Define server logic required to draw a histogram
server <- function(input, output) {
   
   output$distPlot <- renderPlot({
     ####part one histogram 
      # generate bins based on input$bins from ui.R
      x    <- mtcars[, input$variable] 
      bins <- seq(min(x), max(x), length.out = input$bins + 1)
      
      # draw the histogram with the specified number of bins
      hist(x, breaks = bins, col="orange", border = 'white', 
           main = paste("Histogram of Mileage", input$variable), xlab =  paste(input$variable) ,
           ylab = "Frequency")
   })
     
      
      ####part two, boxplot 
      formulaText1 <- reactive({paste(input$variable , "~", input$category)})
      
      output$mpgPlot <- renderPlot({ 
        
        boxplot(as.formula(formulaText1()),
                outline = FALSE,
                data = mtcars,
                col = "#75AADB", 
                main= paste("BOXPLOT OF", input$variable, "BY", input$category),
                ylab= paste(input$variable))
        })
      
      ####Part three scaterplot 
      output$scatPlotcut <- renderPlot({
        X<-mtcars[, input$variable] 
        Y<-mtcars[, "mpg"]
        Z<-mtcars[, input$category]
        plot(x=X , y=Y, ylab = "Millage", col= Z, pch=19 , cex=1.7, xlab= paste(input$variable))
        abline(lm(Y ~ X))
      })
      
      output$mytable <- renderTable({
        mtcars[mtcars$efficiency == paste(input$mycar), c(1,3,4,5,6)]
        head(mtcars[mtcars$efficiency == paste(input$mycar), c(1,3,4,5,6)], n = input$obs)
      })
}

# Run the application 
shinyApp(ui = ui, server = server)


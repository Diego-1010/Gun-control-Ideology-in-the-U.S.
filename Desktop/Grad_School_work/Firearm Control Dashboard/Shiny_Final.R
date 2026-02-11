library(shiny)
library(tidyverse)
library(rsconnect)
library(renv)
ANES_Survey_short <- read.csv("anes_timeseries_super_short.csv")

#

#clean the data
education_data <- ANES_Survey_short %>%
  filter(VCF0110 != 0) %>%        
  select(VCF0004, VCF9238, VCF0110)

education_data_2 <- education_data %>%
  filter(
    VCF9238 %in% c(1, 2, 3), 
    VCF0004 %in% c(2000, 2004, 2008, 2012, 2016, 2020) 
  )

education_data_2 <- education_data_2 %>%
  mutate(VCF0110 = recode(VCF0110,  
                          `1` = "Grade school or less",
                          `2` = "High school",
                          `3` = "Some College",
                          `4` = "College or advanced degree"))

education_data_2$VCF0004 <- as.numeric(as.character(education_data_2$VCF0004))

# User interface 
ui <- fluidPage(
  titlePanel("The Impact of Education on Gun Control Attitudes of Voters"),
  
  sidebarLayout(
    sidebarPanel(
      sliderInput("yearRange", 
                  "Select Year Range:", 
                  min = 2000, 
                  max = 2020, 
                  value = c(2000, 2020), 
                  step = 1),
      checkboxGroupInput(
        inputId = "checked_groups",
        label = "Select Gun Control Attitudes:",
        choices = list(
          "More Difficult" = 1,
          "Keep Same" = 2,
          "Make Easier" = 3
        ),
        selected = c(1, 2, 3)
      )
    ),
    
    mainPanel(
      plotOutput("barPlot")
    )
  )
)

# The server logic
server <- function(input, output) {
  
  output$barPlot <- renderPlot({
    filtered_data <- education_data_2 %>%  
      filter(
        VCF0004 >= input$yearRange[1],
        VCF0004 <= input$yearRange[2],
        VCF9238 %in% as.numeric(input$checked_groups)  
      )
    
    
    # Bar graph
    ggplot(filtered_data, aes(x = factor(VCF0110), fill = factor(VCF9238))) +
      geom_bar(position = "dodge") + 
      labs(
        title = "Education Effect on Gun Control Opinions",
        x = "Education",
        y = "Count"
      ) +
      scale_fill_manual(
        name = "Gun Control Attitude", 
        values = c("1" = "blue", "2" = "purple", "3" = "red"),
        labels = c("1" = "More Difficult", 
                   "2" = "Keep Same", 
                   "3" = "Make Easier")
      ) +
      theme_minimal()
  })
}


# Final step
shinyApp(ui = ui, server = server)
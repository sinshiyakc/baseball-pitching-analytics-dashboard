library(shiny)
library(shinyWidgets)
library(ggplot2)
library(dplyr)
library(janitor)


ui <- fluidPage(
  titlePanel = 'Baseball Pitcher Metrics',
  sidebarLayout(
       sidebarPanel(
         pickerInput('teamPicker', 'Select Team:',
                     choices = unique(Centre_Transy_baseball$PitcherTeam),
                     multiple = T,
                     selected = unique(Centre_Transy_baseball$PitcherTeam)
         ),
         pickerInput('pitcherPicker', 'Select Pitcher:',
                     choices = NULL,
         ),
         pickerInput('pitchTypePicker', 'Select Pitch Type:',
                     choices = NULL,
                     multiple = T
         )
       ),
       mainPanel(
         navbarPage(
           title = 'Pitcher Info',
           tabPanel('Vert vs Horz Breaks',
              plotOutput('breakPlot')
           ),
           tabPanel('Pitcher Stats Table', 
              tableOutput('pitcherTable')
           ),
           tabPanel('Speed BoxPlots', 
              plotOutput('boxSpeed')
           )
         )
       )
     )         
)

server <- function(input, output, session) {
  
  filtered_data = reactive({
    filter(Centre_Transy_baseball, PitcherTeam %in% input$teamPicker)
  })
  
  observeEvent(input$teamPicker, {
    pitcherChoices <- sort(unique(filtered_data()$Pitcher)) 
    updatePickerInput(session, 'pitcherPicker',
                      choices = pitcherChoices, selected = pitcherChoices)
  })
  
  filtered_data2 = reactive({
    filter(filtered_data(), Pitcher %in% input$pitcherPicker)
  })
  
  observeEvent(input$pitcherPicker, {
    pitchTypeChoices <- sort(unique(filtered_data2()$TaggedPitchType)) 
    updatePickerInput(session, 'pitchTypePicker',
                      choices = pitchTypeChoices, selected = pitchTypeChoices)
  })
  
  output$breakPlot = renderPlot(
    ggplot(filter(Centre_Transy_baseball, Pitcher %in% input$pitcherPicker & TaggedPitchType %in% input$pitchTypePicker),
           aes(x=HorzBreak, y=InducedVertBreak, color = TaggedPitchType)) + 
      geom_point(size=3)
  )
  
  output$pitcherTable = renderTable(
    Centre_Transy_baseball %>% filter(Pitcher %in% input$pitcherPicker & TaggedPitchType %in% input$pitchTypePicker) %>% 
      group_by(TaggedPitchType) %>%
      summarize('Mean Speed' = mean(RelSpeed, na.rm=T), 'Mean Spin Rate' = mean(SpinRate, na.rm=T),
                'Mean Horz Break' = mean(HorzBreak, na.rm=T), 'Mean Vert Break' = mean(InducedVertBreak, na.rm=T))
  )
  
  output$boxSpeed = renderPlot(
    ggplot(filter(Centre_Transy_baseball, Pitcher %in% input$pitcherPicker & TaggedPitchType %in% input$pitchTypePicker),
           aes(x=TaggedPitchType, y=RelSpeed)) + geom_boxplot()
  )
  
}


shinyApp(ui, server)
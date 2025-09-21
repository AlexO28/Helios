library(shiny)
source("C:\\Helios2\\ProcessOnlineDataForShiny.R")
source("C:\\Helios2\\Comparison.R")

# Define server logic required to plot various variables against mpg
shinyServer(function(input, output, session) {
  autoInvalidate <- reactiveTimer(3600000, session)
  output$helios <- renderImage({
      if (input$OnOff == FALSE) {
         #plot(c(0, 1), c(0, 1), ann = FALSE, bty = 'n', type = "n", xaxt = "n", yaxt = "n")
         #text(x = 0.5, y = 0.5, "Тумблер выключен.", cex = 1.6, col = "black")
         list(src = "C:\\Helios2\\helios.jpg", width = 400, height = 400)
      } else {
        autoInvalidate()
        jpeg("C:\\Helios2\\lastpict.jpeg", width = 1200, height = 900)
        if (input$NoDeals) {
          Main(input$DateStart, input$DateEnd, input$Expir, input$NextDay, input$Num*748, input$Formula, 
             input$FileX, input$FileY, input$FileZ, input$SecX, input$SecY, input$SecZ, input$Spread*input$PriceStep, input$num1, input$num2)
        } else {
          MainWithDeals(input$DateStart, input$DateEnd, input$Expir, input$NextDay, input$Num*748, input$Formula, 
             input$FileX, input$FileY, input$FileZ, input$SecX, input$SecY, input$SecZ, input$Spread*input$PriceStep, input$num1, input$num2, input$Port1, input$Port2)           
        }
        dev.off()
        list(src = "C:\\Helios2\\lastpict.jpeg", width = 1200, height = 900)
      }
    }, deleteFile = FALSE)
  output$basis <- renderImage({
      if (input$OnOff == FALSE) {
         #plot(c(0, 1), c(0, 1), ann = FALSE, bty = 'n', type = "n", xaxt = "n", yaxt = "n")
         #text(x = 0.5, y = 0.5, "Тумблер выключен.", cex = 1.6, col = "black")
         list(src = "C:\\Helios2\\helios.jpg", width = 400, height = 400)
      } else {
        autoInvalidate()
        jpeg("C:\\Helios2\\lastpict.jpeg", width = 900, height = 600)
        MainGetNextBasis(input$DateStart, input$DateEnd, input$Expir, input$NextDay, input$Num*748,
             input$FileX, input$FileY, input$FileZ, input$SecX, input$SecY, input$SecZ, input$num1, input$num2, input$Formula) 
        dev.off()
        list(src = "C:\\Helios2\\lastpict.jpeg", width = 900, height = 600)
      }
    }, deleteFile = FALSE)
  output$tab <- renderTable({
    autoInvalidate()
        if (input$OnOff) {
      MainGetTab(input$DateStart, input$DateEnd, input$Expir, input$NextDay, input$Num*748, input$Formula, 
             input$FileX, input$FileY, input$FileZ, input$SecX, input$SecY, input$SecZ, input$Spread*input$PriceStep, input$num1, input$num2)
    }
  })
})

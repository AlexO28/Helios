library(shiny)

listofassets <- list("NA" = 1, "USD000UTSTOM@CETS" = 2, "SIM6@FORTS" = 3, "SIU6@FORTS" = 4, "SIZ6@FORTS" = 4.1, "SIH7@FORTS" = 4.2, "SIM7@FORTS" = 4.3,
                               "EUR_RUB__TOM@CETS" = 5, "EUM6@FORTS" = 6, "EUU6@FORTS" = 7, "EUZ6@FORTS" = 7.1, "EUH7@FORTS" = 7.2,
                               "SBER@TQBR" = 8, "SRM6@FORTS" = 9, "SRU6@FORTS" = 10, "SRZ6@FORTS" = 10.1, "SRH7@FORTS" = 10.2,
                               "GAZP@TQBR" = 11, "GZM6@FORTS" = 12, "GZU6@FORTS" = 13,
                               "LKOH@TQBR" = 14, "LKM6@FORTS" = 15, "LKU6@FORTS" = 16,
                               "VTBR@TQBR" = 17, "VBM6@FORTS" = 18, "VBU7@FORTS" = 19,
                               "MXM6@FORTS" = 20, "MXU6@FORTS" = 21, "MXZ6@FORTS" = 21.5,
                               "MMM6@FORTS" = 22, "MMU6@FORTS" = 23, "MMZ6@FORTS" = 23.5,
                               "RIM6@FORTS" = 24, "RIU6@FORTS" = 25,
                               "USD000TODTOM@CETS" = 26, "EUR000TODTOM@CETS" = 27)
listofassetsred <- list("NA" = 1, "USD000TODTOM@CETS" = 26, "EUR000TODTOM@CETS" = 27, "SBER@EQRP" = 28)

#pageWithSidebar
shinyUI(fluidPage(
	# Application title
	headerPanel("Helios"),

	sidebarPanel(width = 15,
		fluidRow(
			column(2,
				checkboxInput("OnOff", label = "Вкл.", value = FALSE),
				selectInput("Formula", label = "Формула", choices = list("Y*num1 - X*num2" = 1,
                                                                         "(Y*num1 - X*num2)/T" = 2,
                                                                         "(Y*num1 - X*num2)/(T*X)" = 3,
																		 "Y*num1 - X*num2 raised on swaps" = 4,
																		 "Adaptive regression" = -1), selected = 4),
                dateInput("NextDay", label = "Следующий день."),
                checkboxInput("NoDeals", label = "Без сделок", value = TRUE)
  			),
			column(2, numericInput("Num", label = "Размер окна в днях.", value = 0.01),
                                  numericInput("Spread", label = "Спрэд в ш.ц.", value = 18),
                                  numericInput("PriceStep", label = "Шаг цены", value = 0.0025)),
			column(2,
			          dateInput("DateStart", label = "Брать данные с", value = as.Date("2017-01-01")),
                                  dateInput("DateEnd", label = "Брать данные по", value = Sys.Date()-1),
		                  dateInput("Expir", label = "Экспирация + 1 день.", value = as.Date("2017-06-16"))
			      ),
			column(2,
				  textInput("FileX", label = "Файл X", value = "NA"),
			          textInput("FileY", label = "Файл Y", value = "NA"),
                                  textInput("FileZ", label = "Файл Z", value = "NA")
			       ),
                        column(2, selectInput("SecX", label = "Актив X", choices = listofassets, selected = 2),
                                  selectInput("SecY", label = "Актив Y", choices = listofassets, selected = 4.3),
                                  selectInput("SecZ", label = "Актив Z", choices = listofassetsred, selected = 26)),
                        column(2, numericInput("num1", label = "num1", value = 0.001),
                                  numericInput("num2", label = "num2", value = 1),
                                  textInput("Port1", label = "Portfolio1", value = NA),
                                  textInput("Port2", label = "Portfolio2", value = NA)
                        )
		)
  ),

	mainPanel(
          ###imageOutput("helios")
         tabsetPanel(
             tabPanel("Результат",
               imageOutput("helios")
             ),
             tabPanel("Таблица", 
               tableOutput("tab")
             ),
             tabPanel("Базис",
               imageOutput("basis")
             )
         )
       )
))


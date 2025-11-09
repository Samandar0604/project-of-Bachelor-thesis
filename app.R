library(shiny)
library(ggplot2)

ui <- fluidPage(
  titlePanel("Bir davlat tashqi savdosi"),
  sidebarLayout(
    sidebarPanel(
      textInput("function1", "Taklif funksiyasi(x orqali)", value = "2*x^1.5"),
      textInput("function2", "Talab funksiyasi(x orqali)", value = "20*exp(-0.5*x)-1"),
      numericInput("limit", "Yuqori limit", value = 4),
      numericInput("wprice", "Jahon narxi", value = 2),
      numericInput("priceAfter", "Notarif to'siqdan so'ng narx", value = 3),
      actionButton("calculate", "Hisoblash"),
      actionButton("toggleTable", "Jadvalni ko'rsatish"),
      downloadButton("downloadData", "Yuklab olish")
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("Avtarkiya holati", plotOutput("Integration"), textOutput("textintegral")),
        tabPanel("Tashqi savdo", plotOutput("SecondGraph"), dataTableOutput("integralTable")),
        tabPanel("Notariff to'siqdan so'ng", plotOutput("thirdgraph"), dataTableOutput("integraljadval"))
      )
    )
  )
)

server <- function(input, output) {
  showTable <- reactiveVal(FALSE)
  data_table <- reactiveVal(NULL)
  data_table3 <- reactiveVal(NULL)
  intersection_ws <- reactiveVal(NULL)
  intersection_wd <- reactiveVal(NULL)
  intersection_ps <- reactiveVal(NULL)
  intersection_pd <- reactiveVal(NULL)
  
  observeEvent(input$calculate, {
    supply <- reactive(function(x) { eval(parse(text = input$function1)) })
    demand <- reactive(function(x) { eval(parse(text = input$function2)) })
    
    x <- seq(0, input$limit, length.out = 100)
    
    y_supply <- supply()(x)
    y_demand <- demand()(x)
    
    intersection_x <- uniroot(function(x) demand()(x) - supply()(x), c(0, 100))$root
    equilibrium_price <- (supply()(intersection_x) + demand()(intersection_x)) / 2
    
    eprice <- reactive(function(x) { return(rep(equilibrium_price, length(x))) })
    wprice <- reactive(function(x) { return(rep(input$wprice, length(x))) })
    priceAfter <- reactive(function(x) { return(rep(input$priceAfter, length(x))) })
    
    y_eprice <- eprice()(x)
    y_wprice <- wprice()(x)
    y_priceAfter <- priceAfter()(x)
    
    df <- data.frame(x = x, y_supply = y_supply, y_demand = y_demand, y_eprice = y_eprice, y_wprice = y_wprice, y_priceAfter = y_priceAfter)
    
    intersection_ws_val <- df$x[min(which(df$y_supply > df$y_wprice))]
    intersection_wd_val <- df$x[max(which(df$y_demand > df$y_wprice))]
    intersection_ps_val <- df$x[min(which(df$y_supply > df$y_priceAfter))]
    intersection_pd_val <- df$x[max(which(df$y_demand > df$y_priceAfter))]
    
    intersection_ws(intersection_ws_val)
    intersection_wd(intersection_wd_val)
    intersection_ps(intersection_ps_val)
    intersection_pd(intersection_pd_val)
    
    # first graph
    output$Integration <- renderPlot({
      ggplot(df) +
        geom_ribbon(aes(x = x, ymin = pmin(y_supply), ymax = pmax(y_supply, y_eprice)), fill = "skyblue", alpha = 0.5) +
        geom_ribbon(aes(x = x, ymin = pmin(y_demand, y_eprice), ymax = pmax(y_demand)), fill = "salmon", alpha = 0.5) +
        geom_line(aes(x, y_supply), color = "blue") +
        geom_line(aes(x, y_eprice), color = "green") +
        geom_line(aes(x, y_demand), color = "red") +
        labs(title = "Tashqi savdoga kirishishdan oldin", x = "Mahsulot qiymati", y = "Mahsulot narxi") +
        theme_minimal()
    })
    
    
    # Second Graph
    output$SecondGraph <- renderPlot({
      df_subset <- df[df$x <= min(df$x[df$y_supply > df$y_eprice]), ]
      intersection_ws_val <- intersection_ws()
      intersection_wd_val <- intersection_wd()
      
      intersection_ws_y <- df$y_wprice[which.min(abs(df$x - intersection_ws_val))]
      intersection_wd_y <- df$y_wprice[which.min(abs(df$x - intersection_wd_val))]
      
      ggplot(df) +
        geom_ribbon(aes(x = x, ymin = pmin(y_supply), ymax = pmax(y_supply, y_wprice)), fill = "skyblue", alpha = 0.5) +
        geom_ribbon(aes(x = x, ymin = pmin(y_demand, y_eprice), ymax = pmax(y_demand)), fill = "salmon", alpha = 0.5) +
        geom_ribbon(data = df_subset, aes(x = x, ymin = pmax(y_wprice, y_supply), ymax = y_eprice), fill = "grey", alpha = 0.3) +
        geom_ribbon(data = df[df$x >= intersection_ws_val & df$x <= intersection_x, ], aes(x = x, ymin = y_wprice, ymax = y_supply), fill = "green", alpha = 0.5) +
        geom_ribbon(data = df[df$x >= intersection_x & df$x <= intersection_wd_val, ], aes(x = x, ymin = y_wprice, ymax = y_demand), fill = "yellow", alpha = 0.5) +
        geom_line(aes(x, y_supply), color = "blue") +
        geom_line(aes(x, y_eprice), color = "green") +
        geom_line(aes(x, y_demand), color = "red") +
        geom_line(aes(x, y_wprice), color = "black", linetype = "dashed") +
        annotate("text", x = intersection_ws_val/2.7, y = mean(c(input$wprice, min(df$y_supply))), label = "E", hjust = 0.5) +
        annotate("text", x = intersection_x/5, y = mean(c(input$wprice, max(df$y_eprice))), label = "A", hjust = 0.5) +
        annotate("text", x = intersection_x/5, y = mean(c(input$wprice, max(df$y_demand))), label = "D", hjust = 0.5) +
        annotate("text", x = mean(c(intersection_ws_val, intersection_x)), y = min(df$y_wprice)+(min(df$y_eprice)-min(df$y_wprice))/3.5, label = "B", hjust = 0.5) +
        annotate("text", x = mean(c(intersection_x, intersection_wd_val)), y = min(df$y_wprice)+(min(df$y_eprice)-min(df$y_wprice))/3.5, label = "C", hjust = 0.5) +
        annotate("text", x = 0.5, y = input$wprice + 0.5, label = "Jahon narxi", hjust = 1) +
        annotate("text", x = 0.7, y = max(df$y_eprice) + 0.5, label = "Muvozanat narx", hjust = 1) +
        labs(title = "Erkin savdo holatida", x = "Mahsulot qiymati", y = "Mahsulot narxi") +
        theme_minimal()
    })
    
    # Third Graph
    output$thirdgraph <- renderPlot({
      df_subset <- df[df$x <= min(df$x[df$y_supply > df$y_priceAfter]), ]
      intersection_ws <- df$x[min(which(df$y_supply > df$y_wprice))]
      intersection_wd <- df$x[max(which(df$y_demand > df$y_wprice))]
      intersection_ps <- df$x[min(which(df$y_supply > df$y_priceAfter))]
      intersection_pd <- df$x[max(which(df$y_demand > df$y_priceAfter))]
      
      intersection_ws_y <- df$y_wprice[which.min(abs(df$x - intersection_ws))]
      intersection_wd_y <- df$y_wprice[which.min(abs(df$x - intersection_wd))]
      intersection_ps_y <- df$y_priceAfter[which.min(abs(df$x - intersection_ps))]
      intersection_pd_y <- df$y_priceAfter[which.min(abs(df$x - intersection_pd))]
      
      ggplot(df) +
        geom_ribbon(aes(x = x, ymin = pmin(y_supply), ymax = pmax(y_supply, y_wprice)), fill = "skyblue", alpha = 0.5) +
        geom_ribbon(aes(x = x, ymin = pmin(y_demand, y_priceAfter), ymax = pmax(y_demand)), fill = "salmon", alpha = 0.5) +
        geom_ribbon(data = df_subset, aes(x = x, ymin = pmax(y_wprice, y_supply), ymax = y_priceAfter), fill = "grey", alpha = 0.3) +
        geom_ribbon(data = df[df$x >= intersection_ws & df$x <= intersection_ps, ], aes(x = x, ymin = y_wprice, ymax = y_supply), fill = "green", alpha = 0.5) +
        geom_ribbon(data = df[df$x >= intersection_pd & df$x <= intersection_wd, ], aes(x = x, ymin = y_wprice, ymax = y_demand), fill = "yellow", alpha = 0.5) +
        geom_ribbon(data = df[df$x >= intersection_ps & df$x <= intersection_pd, ], aes(x = x, ymin = y_wprice, ymax = y_priceAfter), fill = "orange", alpha = 0.5) +
        geom_line(aes(x, y_supply), color = "blue") +
        geom_line(aes(x, y_eprice), color = "green") +
        geom_line(aes(x, y_demand), color = "red") +
        geom_line(aes(x, y_wprice), color = "black", linetype = "dashed") +
        geom_hline(aes(yintercept = input$priceAfter), color = "orange", linetype = "dashed") +
        geom_segment(aes(x = intersection_ws, y = 0, xend = intersection_ws, yend = intersection_ws_y), color = "purple", linetype = "dashed") +
        geom_segment(aes(x = intersection_wd, y = 0, xend = intersection_wd, yend = intersection_wd_y), color = "orange", linetype = "dashed") +
        geom_segment(aes(x = intersection_ps, y = 0, xend = intersection_ps, yend = intersection_ps_y), color = "green", linetype = "dashed") +
        geom_segment(aes(x = intersection_pd, y = 0, xend = intersection_pd, yend = intersection_pd_y), color = "brown", linetype = "dashed") +
        annotate("text", x = 0.5, y = input$wprice + 0.5, label = "Jahon narxi", hjust = 1) +
        annotate("text", x = 0.7, y = max(df$y_eprice) + 0.5, label = "Muvozanat narx", hjust = 1) +
        annotate("text", x = 1.1, y = max(df$y_priceAfter) + 0.5, label = "Notarif to'siqdan so'ng narx", hjust = 1) +
        annotate("text", x = max(intersection_ws)/2, y = max(y_wprice)+0.7, label = "A", hjust = 0.5, vjust = 0.5) +
        annotate("text", x = mean(c(intersection_ws_val, intersection_ps)), y = input$wprice+0.5, label = "B", hjust = 0.5) +
        annotate("text", x = mean(c(intersection_pd, intersection_wd_val)), y = input$wprice+0.5, label = "C", hjust = 0.5) +
        annotate("text", x = max(intersection_ws)/2, y = mean(c(max(y_wprice), max(y_supply))), label = "D", hjust = 0.5, vjust = 0.5) +
        annotate("text", x = intersection_ws/2.7, y = mean(c(input$wprice, min(df$y_supply))), label = "E", hjust = 0.5) +
        annotate("text", x = mean(c(intersection_ps, intersection_pd)), y = mean(c(input$wprice, input$priceAfter)), label = "F", hjust = 0.5, vjust = 0.5) +
        labs(title = "Savdo cheklash holati", x = "Mahsulot qiymati", y = "Mahsulot narxi") +
        theme_minimal()
    })
    
    
    integral_eprice <- integrate(eprice(), 0, intersection_x)$value
    integral_supply <- integrate(supply(), 0, intersection_x)$value
    integral_demand <- integrate(demand(), 0, intersection_x)$value
    consumer <- integral_demand - integral_eprice
    producer <- integral_eprice - integral_supply
    
    output$textintegral <- renderText({
      paste("Ishlab chiqaruvchilar yutug'i:", round(producer, 4), "\n",
            "Iste'molchilar yutug'i:", round(consumer, 4))
    })
    
    data_table(data.frame(
      Yuza = c("A", "B", "C", "D", "E"),
      Izoh = c(
        "Erkin savdo natijasida ishlab chiqaruvchilar yutqizishi yoki iste'molchilar yutug'i",
        "Iste'molchilar yutug'i (sof foyda)",
        "Iste'molchilar yutug'i (sof foyda)",
        "savdodan oldin iste'molchilar foydasi",
        "savdodan so'ng ishlab chiqaruvchilar yutug'i"
      ),
      Qiymat = round(c(
        producer - integrate(wprice(), 0, intersection_ws_val)$value + integrate(supply(), 0, intersection_ws_val)$value,
        round((integrate(supply(), intersection_ws_val, intersection_x)$value - integrate(wprice(), intersection_ws_val, intersection_x)$value), 2),
        integrate(demand(), intersection_x, intersection_wd_val)$value - integrate(wprice(), intersection_x, intersection_wd_val)$value,
        producer,
        integrate(wprice(), 0, intersection_ws_val)$value - integrate(supply(), 0, intersection_ws_val)$value
      ), 4)
    ))
    
    eeee <- integrate(wprice(), 0, intersection_ws_val)$value - integrate(supply(), 0, intersection_ws_val)$value
    data_table3(data.frame(
      Yuza =c("A", "B", "C", "D", "E", "F"),
      Izoh=c("Notarif to'siq natijasida iste'molchilar yutqizishi yoki ishlab chiqaruvchilar yutug'i",
             "Himoya samarasi",
             "Iste'mol samarasi",
             "Iste'molchilar yutug'i",
             "Ishlab chiqaruvchilar yutug'i",
             "Iste'molchilar yuqazishi"),
      Qiymat = round(c(
        integrate(priceAfter(), 0, intersection_ps_val)$value - integrate(supply(), 0, intersection_ps_val)$value - eeee,
        integrate(supply(), intersection_ws_val, intersection_ps_val)$value - integrate(wprice(), intersection_ws_val, intersection_ps_val)$value,
        integrate(demand(), intersection_pd_val, intersection_wd_val)$value - integrate(wprice(), intersection_pd_val, intersection_wd_val)$value,
        integrate(demand(), 0, intersection_pd_val)$value- integrate(priceAfter(), 0, intersection_pd_val)$value,
        eeee,
        integrate(priceAfter(), intersection_ps_val, intersection_pd_val)$value - integrate(wprice(), intersection_ps_val, intersection_pd_val)$value
      ), 4)
    ))
  })
  
  output$integralTable <- renderDataTable({
    if (showTable()) {
      data_table()
    }
  })
  
  output$integraljadval <- renderDataTable({
    if (showTable()) {
      data_table3()
    }
  })
  
  observeEvent(input$toggleTable, {
    showTable(!showTable())
  })
}

shinyApp(ui = ui, server = server)
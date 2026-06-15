library(shiny)
library(bslib)
library(bsicons)
library(dplyr)
library(tidyr)
library(ggplot2)
library(lubridate)
library(scales)
library(DT)

raw <- read.csv("index_1.csv", stringsAsFactors = FALSE)
names(raw) <- tolower(trimws(names(raw)))

coffee <- raw %>%
  mutate(
    datetime    = ymd_hms(datetime, quiet = TRUE),
    date        = as.Date(date),
    hour        = hour(datetime),
    month       = floor_date(date, "month"),
    weekday     = wday(date, label = TRUE, week_start = 1),
    money       = as.numeric(money),
    cash_type   = tools::toTitleCase(trimws(cash_type)),
    coffee_name = trimws(coffee_name)
  ) %>%
  filter(!is.na(date), !is.na(money))

products <- sort(unique(coffee$coffee_name))
payments <- sort(unique(coffee$cash_type))
accent <- "#C8A878"
brown  <- "#7A5C3E"

plot_theme <- theme_minimal(base_size = 13) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        plot.title = element_text(face = "bold"),
        legend.position = "none")

ui <- page_sidebar(
  title = "☕ Coffee Sales Dashboard",
  theme = bs_theme(version = 5, bootswatch = "darkly",
                   primary = accent, base_font = font_google("Inter")),
  sidebar = sidebar(
    title = "Filters", width = 280,
    dateRangeInput("dates", "Date Range",
                   start = min(coffee$date), end = max(coffee$date),
                   min = min(coffee$date), max = max(coffee$date)),
    selectInput("product", "Coffee Product", c("All Products", products)),
    selectInput("payment", "Payment Type", c("All Types", payments)),
    hr(),
    helpText("R Shiny · ggplot2 · dplyr · tidyr")
  ),
  layout_columns(
    fill = FALSE,
    value_box("Total Sales", textOutput("kpi_sales"),
              showcase = bs_icon("receipt"), theme = "primary"),
    value_box("Total Revenue", textOutput("kpi_revenue"),
              showcase = bs_icon("cash-stack"), theme = "secondary"),
    value_box("Avg Transaction", textOutput("kpi_avg"),
              showcase = bs_icon("graph-up"), theme = "primary"),
    value_box("Card Payments", textOutput("kpi_card"),
              showcase = bs_icon("credit-card"), theme = "secondary")
  ),
  navset_card_tab(
    nav_panel("Overview", layout_columns(
      card(card_header("Top Products by Revenue"), plotOutput("p_top")),
      card(card_header("Monthly Revenue Trend"), plotOutput("p_trend")))),
    nav_panel("Products",
      card(card_header("Revenue & Units by Product"),
           plotOutput("p_products", height = "480px"))),
    nav_panel("Time Patterns", layout_columns(
      card(card_header("Peak Sales Hours"), plotOutput("p_hours")),
      card(card_header("Sales by Day of Week"), plotOutput("p_weekday")))),
    nav_panel("Payment", layout_columns(
      card(card_header("Payment Mix"), plotOutput("p_paymix")),
      card(card_header("Avg Transaction by Payment"), plotOutput("p_payavg")))),
    nav_panel("Data Table",
      card(card_header("Filtered Transactions"), DTOutput("tbl")))
  )
)

server <- function(input, output, session) {

  filtered <- reactive({
    d <- coffee %>% filter(date >= input$dates[1], date <= input$dates[2])
    if (input$product != "All Products") d <- filter(d, coffee_name == input$product)
    if (input$payment != "All Types")    d <- filter(d, cash_type == input$payment)
    d
  })

  output$kpi_sales   <- renderText(format(nrow(filtered()), big.mark = ","))
  output$kpi_revenue <- renderText(paste0("€", format(round(sum(filtered()$money)), big.mark = ",")))
  output$kpi_avg <- renderText({
    d <- filtered()
    if (nrow(d) == 0) return("€0")
    paste0("€", formatC(mean(d$money), format = "f", digits = 2))
  })
  output$kpi_card <- renderText({
    d <- filtered()
    if (nrow(d) == 0) return("0%")
    paste0(formatC(mean(d$cash_type == "Card") * 100, format = "f", digits = 1), "%")
  })

  output$p_top <- renderPlot({
    filtered() %>%
      group_by(coffee_name) %>%
      summarise(revenue = sum(money), .groups = "drop") %>%
      slice_max(revenue, n = 8) %>%
      ggplot(aes(reorder(coffee_name, revenue), revenue)) +
      geom_col(fill = accent) +
      geom_text(aes(label = paste0("€", format(round(revenue), big.mark = ","))),
                hjust = -0.1, size = 3.5, colour = "white") +
      coord_flip() +
      scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
      labs(x = NULL, y = "Revenue (€)") + plot_theme
  })

  output$p_trend <- renderPlot({
    filtered() %>%
      group_by(month) %>%
      summarise(revenue = sum(money), .groups = "drop") %>%
      ggplot(aes(month, revenue)) +
      geom_line(colour = accent, linewidth = 1.2) +
      geom_point(colour = accent, size = 2.5) +
      scale_x_date(date_labels = "%b '%y", date_breaks = "1 month") +
      scale_y_continuous(labels = label_comma(prefix = "€")) +
      labs(x = NULL, y = "Revenue (€)") + plot_theme +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })

  output$p_products <- renderPlot({
    filtered() %>%
      group_by(coffee_name) %>%
      summarise(Revenue = sum(money), Units = n(), .groups = "drop") %>%
      pivot_longer(c(Revenue, Units), names_to = "metric", values_to = "value") %>%
      ggplot(aes(reorder(coffee_name, value), value, fill = metric)) +
      geom_col() + coord_flip() +
      facet_wrap(~metric, scales = "free_x") +
      scale_fill_manual(values = c(Revenue = accent, Units = brown)) +
      labs(x = NULL, y = NULL) + plot_theme +
      theme(strip.text = element_text(face = "bold"))
  })

  output$p_hours <- renderPlot({
    filtered() %>%
      filter(!is.na(hour)) %>%
      count(hour) %>%
      ggplot(aes(hour, n)) +
      geom_line(colour = accent, linewidth = 1.2) +
      geom_point(colour = accent, size = 2.5) +
      scale_x_continuous(breaks = seq(0, 23, 2)) +
      labs(x = "Hour of day", y = "Transactions") + plot_theme
  })

  output$p_weekday <- renderPlot({
    filtered() %>%
      count(weekday) %>%
      ggplot(aes(weekday, n)) +
      geom_col(fill = accent) +
      labs(x = NULL, y = "Transactions") + plot_theme
  })

  output$p_paymix <- renderPlot({
    filtered() %>%
      count(cash_type) %>%
      mutate(pct = n / sum(n)) %>%
      ggplot(aes(x = "", y = pct, fill = cash_type)) +
      geom_col(width = 1) + coord_polar(theta = "y") +
      geom_text(aes(label = percent(pct, accuracy = 0.1)),
                position = position_stack(vjust = 0.5), colour = "white", size = 4) +
      scale_fill_manual(values = c(Card = accent, Cash = brown)) +
      labs(x = NULL, y = NULL, fill = NULL) +
      theme_void(base_size = 13) + theme(legend.position = "bottom")
  })

  output$p_payavg <- renderPlot({
    filtered() %>%
      group_by(cash_type) %>%
      summarise(avg = mean(money), .groups = "drop") %>%
      ggplot(aes(cash_type, avg, fill = cash_type)) +
      geom_col() +
      geom_text(aes(label = paste0("€", formatC(avg, format = "f", digits = 2))),
                vjust = -0.4, colour = "white") +
      scale_fill_manual(values = c(Card = accent, Cash = brown)) +
      labs(x = NULL, y = "Avg transaction (€)") + plot_theme
  })

  output$tbl <- renderDT({
    filtered() %>%
      transmute(Date = date, Time = format(datetime, "%H:%M"),
                Product = coffee_name, Payment = cash_type,
                `Amount (€)` = round(money, 2)) %>%
      arrange(desc(Date)) %>%
      datatable(options = list(pageLength = 15), rownames = FALSE)
  })
}

shinyApp(ui, server)

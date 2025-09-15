library(shiny)
library(ggplot2)

ui <- fluidPage(
  titlePanel("Active Share Simulations (20 Stocks, Sum = 100%)"),
  sidebarLayout(
    sidebarPanel(
      h4("Adjust Stock Weights"),
      radioButtons(
        "active_stock",
        "Choose Stock to Adjust:",
        choices = paste0("Stock", 1:20),
        selected = "Stock1"
      ),
      uiOutput("weight_slider"),
      actionButton("simulate_btn", "Simulate Compliant Portfolio")
    ),
    mainPanel(
      h4("Portfolio Weights Table"),
      tableOutput("weight_table"),
      textOutput("total_weight"),
      textOutput("sum_over_5"),
      textOutput("compliance_msg"),
      h4("Weight Distribution"),
      plotOutput("weight_plot")
    )
  )
)

server <- function(input, output, session) {
  stock_names <- paste0("Stock", 1:20)

  # ---- use a reactive data.frame instead of multiple reactiveValues
  weights_df <- reactiveVal(data.frame(
    Stock = stock_names,
    Weight = rep(round(100 / 20, 2), 20)
  ))

  # ---- Reactive: Get current stock's weight
  current_weight <- reactive({
    df <- weights_df()
    df$Weight[df$Stock == input$active_stock]
  })

  # ---- Render the correct weight slider dynamically
  output$weight_slider <- renderUI({
    sliderInput(
      "active_weight",
      "Selected Stock Weight (%)",
      min = 0,
      max = 20,
      value = current_weight(),
      step = 0.01
    )
  })

  # ---- Update weights on slider change
  observeEvent(input$active_weight, {
    df <- weights_df()
    active <- input$active_stock
    new_val <- input$active_weight
    others <- df$Stock[df$Stock != active]
    remaining <- max(0, 100 - new_val)

    current_others <- df$Weight[df$Stock != active]
    total_current_others <- sum(current_others)

    new_others <- if (total_current_others == 0) {
      rep(remaining / length(others), length(others))
    } else {
      (current_others / total_current_others) * remaining
    }

    df$Weight[df$Stock == active] <- round(new_val, 2)
    df$Weight[df$Stock != active] <- round(new_others, 2)
    weights_df(df)
  })

  # ---- Simulate a compliant portfolio
  observeEvent(input$simulate_btn, {
    simulate_compliant_weights <- function(
      n = 20,
      max_sum_over_5 = 35,
      max_per_over5 = 10
    ) {
      repeat {
        k <- sample(3:5, 1)
        over_raw <- runif(k, min = 5.01, max = max_per_over5)
        over_weights <- over_raw /
          sum(over_raw) *
          runif(1, min = 30, max = max_sum_over_5)
        over_weights <- round(over_weights, 2)
        total_over <- sum(over_weights)
        if (total_over > max_sum_over_5) {
          next
        }

        under_k <- n - k
        remaining <- 100 - total_over
        under_raw <- runif(under_k, min = 0.1, max = 5)
        under_weights <- under_raw / sum(under_raw) * remaining
        under_weights <- round(under_weights, 2)
        if (any(under_weights > 5)) {
          next
        }

        full_weights <- c(over_weights, under_weights)
        full_weights <- sample(full_weights)
        if (length(full_weights) == n && abs(sum(full_weights) - 100) < 0.01) {
          return(full_weights)
        }
      }
    }

    new_weights <- simulate_compliant_weights()
    weights_df(data.frame(Stock = stock_names, Weight = round(new_weights, 2)))
  })

  # ---- Outputs

  output$weight_table <- renderTable(
    {
      df <- weights_df()
      df$Highlight <- ifelse(df$Stock == input$active_stock, "<-- Selected", "")
      df$Weight <- paste0(df$Weight, "%")
      df
    },
    striped = TRUE,
    sanitize.text.function = identity
  )

  output$total_weight <- renderText({
    total <- sum(weights_df()$Weight)
    paste("Total Portfolio Weight:", round(total, 2), "%")
  })

  output$sum_over_5 <- renderText({
    sum_over <- sum(weights_df()$Weight[weights_df()$Weight > 5])
    paste("Sum of Weights > 5%:", round(sum_over, 2), "%")
  })

  output$compliance_msg <- renderText({
    sum_over <- sum(weights_df()$Weight[weights_df()$Weight > 5])
    if (sum_over > 40) {
      paste0(
        "⚠️ Compliance Rule Triggered: ",
        round(sum_over, 2),
        "% (must not exceed 40%)"
      )
    } else {
      paste0("✅ Portfolio is in compliance. Sum = ", round(sum_over, 2), "%")
    }
  })

  output$weight_plot <- renderPlot({
    df <- weights_df()

    # Sort data by descending weight
    df <- df[order(-df$Weight), ]
    df$Stock <- factor(df$Stock, levels = df$Stock)

    # Calculate sums
    sum_above <- round(sum(df$Weight[df$Weight > 5]), 2)
    sum_below <- round(sum(df$Weight[df$Weight <= 5]), 2)

    center_x <- length(df$Stock) / 2 + 0.5 # center of the plot

    ggplot(df, aes(x = Stock, y = Weight, fill = Stock == input$active_stock)) +
      geom_bar(stat = "identity", show.legend = FALSE) +
      geom_hline(yintercept = 5, linetype = "dashed", color = "darkgray") +
      annotate(
        "text",
        x = center_x,
        y = 5.5,
        label = paste0("Sum > 5%: ", sum_above, "%"),
        hjust = 0.5,
        size = 4.5,
        color = "black"
      ) +
      annotate(
        "text",
        x = center_x,
        y = 4.2,
        label = paste0("Sum ≤ 5%: ", sum_below, "%"),
        hjust = 0.5,
        size = 4.5,
        color = "black"
      ) +
      scale_fill_manual(values = c("TRUE" = "red", "FALSE" = "steelblue")) +
      labs(y = "Weight (%)", x = "Stock") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })
}

shinyApp(ui = ui, server = server)

library(shiny)
library(ggplot2)

ui <- fluidPage(
  titlePanel("UCITS Compliant Portfolio Simulation (20 Stocks, Sum = 100%)"),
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
    req(input$active_stock)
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
    req(input$active_weight, input$active_stock)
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
  }, ignoreInit = TRUE)

  # ---- Simulate a compliant portfolio
  observeEvent(input$simulate_btn, {
    simulate_compliant_weights <- function(
      n = 20,
      max_sum_over_5 = 35,
      max_per_stock = 10
    ) {
      # Absolutely foolproof approach: manually assign each weight

      # Step 1: Create exactly 3 weights over 5%, each between 6-9.5%
      weight1 <- runif(1, min = 6, max = 9.5)
      weight2 <- runif(1, min = 6, max = 9.5)
      weight3 <- runif(1, min = 6, max = 9.5)

      # Step 2: Scale these 3 weights so their sum is between 20-28%
      target_over_sum <- runif(1, min = 20, max = 28)
      scale_factor <- target_over_sum / (weight1 + weight2 + weight3)

      over_weight1 <- min(weight1 * scale_factor, 10)
      over_weight2 <- min(weight2 * scale_factor, 10)
      over_weight3 <- min(weight3 * scale_factor, 10)

      # Step 3: Calculate remaining for the other 17 stocks
      remaining_total <- 100 - (over_weight1 + over_weight2 + over_weight3)

      # Step 4: Create 17 weights, each exactly between 2-4.9% (never over 5%)
      under_weights <- runif(17, min = 2, max = 4.9)

      # Step 5: Scale the 17 weights to sum to remaining_total
      under_scale_factor <- remaining_total / sum(under_weights)
      under_weights <- under_weights * under_scale_factor

      # Step 6: CRITICAL - cap any under_weight that exceeds 4.9%
      under_weights[under_weights > 4.9] <- 4.9

      # Step 7: Re-adjust to maintain exact 100% total
      current_under_sum <- sum(under_weights)
      adjustment_needed <- remaining_total - current_under_sum

      # Distribute any adjustment across the under_weights
      if (abs(adjustment_needed) > 0.01) {
        # Add small adjustments to each under_weight
        under_weights <- under_weights + (adjustment_needed / 17)
        # Cap again if needed
        under_weights[under_weights > 4.9] <- 4.9
        under_weights[under_weights < 0.1] <- 0.1
      }

      # Step 8: Final assembly - NO NORMALIZATION to avoid pushing weights over 5%
      all_weights <- c(over_weight1, over_weight2, over_weight3, under_weights)
      all_weights <- sample(all_weights)  # randomize order

      # Step 9: Manual adjustment to ensure exactly 100% without breaking constraints
      current_sum <- sum(all_weights)
      if (abs(current_sum - 100) > 0.01) {
        adjustment_needed <- 100 - current_sum
        over_indices <- which(all_weights > 5)
        under_indices <- which(all_weights <= 5)

        if (adjustment_needed > 0) {
          # Need to add weight - distribute across under-5% stocks first
          for (i in under_indices) {
            if (adjustment_needed <= 0.01) break
            max_add <- min(5 - all_weights[i], adjustment_needed)
            all_weights[i] <- all_weights[i] + max_add
            adjustment_needed <- adjustment_needed - max_add
          }
          # If still need to add, distribute to over-5% stocks but cap at 10%
          if (adjustment_needed > 0.01 && length(over_indices) > 0) {
            adjustment_per_over <- adjustment_needed / length(over_indices)
            for (i in over_indices) {
              max_add <- min(10 - all_weights[i], adjustment_per_over)
              all_weights[i] <- all_weights[i] + max_add
            }
          }
        } else {
          # Need to subtract weight - distribute across over-5% stocks first
          adjustment_needed <- abs(adjustment_needed)
          for (i in over_indices) {
            if (adjustment_needed <= 0.01) break
            max_sub <- min(all_weights[i] - 5.1, adjustment_needed)
            all_weights[i] <- all_weights[i] - max_sub
            adjustment_needed <- adjustment_needed - max_sub
          }
        }

        # Final cap to ensure no weight exceeds 10%
        all_weights[all_weights > 10] <- 10
      }

      # Final validation and reporting
      actual_sum_over_5 <- sum(all_weights[all_weights > 5])
      max_weight <- max(all_weights)
      total_sum <- sum(all_weights)

      cat("Generated portfolio: Stocks > 5% =", sum(all_weights > 5),
          ", Sum > 5% =", round(actual_sum_over_5, 2),
          ", Max weight =", round(max_weight, 2),
          ", Total =", round(total_sum, 2), "%\n")

      # Ensure all constraints are met
      if (max_weight > 10.01) {
        cat("WARNING: Max weight exceeds 10%:", round(max_weight, 2), "%\n")
      }
      if (actual_sum_over_5 > 40) {
        cat("WARNING: Sum > 5% exceeds compliance threshold of 40%:", round(actual_sum_over_5, 2), "%\n")
      }

      return(round(all_weights, 2))
    }

    tryCatch({
      new_weights <- simulate_compliant_weights()
      weights_df(data.frame(Stock = stock_names, Weight = round(new_weights, 2)))
      cat("Portfolio simulation completed successfully\n")
    }, error = function(e) {
      cat("Error in portfolio simulation:", e$message, "\n")
      # Fallback portfolio
      weights_df(data.frame(Stock = stock_names, Weight = rep(5, 20)))
    })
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
    df <- weights_df()
    sum_over <- sum(df$Weight[df$Weight > 5])
    max_weight <- max(df$Weight)

    # Check both compliance conditions
    sum_violation <- sum_over > 40
    weight_violation <- max_weight > 10

    if (sum_violation && weight_violation) {
      paste0(
        "⚠️ Multiple Compliance Violations: Sum > 5% = ",
        round(sum_over, 2), "% (max 40%) AND Max weight = ",
        round(max_weight, 2), "% (max 10%)"
      )
    } else if (sum_violation) {
      paste0(
        "⚠️ Compliance Violation: Sum > 5% = ",
        round(sum_over, 2), "% (must not exceed 40%)"
      )
    } else if (weight_violation) {
      paste0(
        "⚠️ Compliance Violation: Max weight = ",
        round(max_weight, 2), "% (must not exceed 10%)"
      )
    } else {
      paste0("✅ Portfolio is in compliance. Sum > 5% = ", round(sum_over, 2),
             "%, Max weight = ", round(max_weight, 2), "%")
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

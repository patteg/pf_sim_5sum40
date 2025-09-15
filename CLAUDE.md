# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Project Overview

This is an R Shiny application for portfolio weight simulation and compliance monitoring. The app simulates active share portfolios with 20 stocks that must sum to 100%, with specific compliance rules around concentration limits.

## Running the Application

To run the Shiny app:
```r
# In R console or RStudio
shiny::runApp("app.R")
```

Or simply run the app.R file in RStudio.

## Architecture

The application is a single-file Shiny app (`app.R`) with the following key components:

### UI Structure
- **Sidebar**: Radio buttons for stock selection and dynamic weight slider
- **Main Panel**: Portfolio weights table, compliance metrics, and weight distribution chart

### Server Logic
- **Reactive Data**: Uses `reactiveVal()` with a data.frame to store stock weights
- **Dynamic UI**: Weight slider updates based on selected stock
- **Weight Adjustment**: When one stock's weight changes, remaining stocks are proportionally adjusted to maintain 100% total
- **Compliance Simulation**: `simulate_compliant_weights()` generates random portfolios that meet specific constraints

### Key Constraints
- Total portfolio weight must equal 100%
- Sum of weights > 5% must not exceed 40% (compliance rule)
- Individual stock weights > 5% are capped at 10% during simulation
- Stocks ≤ 5% are kept between 0.1% and 5%

### Dependencies
- `shiny`: Web application framework
- `ggplot2`: Data visualization

The app demonstrates reactive programming patterns, dynamic UI generation, and constraint-based portfolio optimization simulation.
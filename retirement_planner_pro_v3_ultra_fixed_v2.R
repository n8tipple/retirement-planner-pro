# ==============================================================================
# Retirement Planning Calculator v3.9 (Fixed Visuals & CSV)
# ==============================================================================

library(shiny)
library(bslib)
library(ggplot2)
library(scales)
library(dplyr)
library(tidyr)
library(plotly)

options(shiny.maxRequestSize = 30 * 1024^2)

# ==============================================================================
# HELPER FUNCTIONS
# ==============================================================================

"%||%" <- function(a, b) { if (is.null(a)) b else a }

format_currency_short <- function(x) {
  if (is.null(x) || length(x) == 0) return("$0")
  if (is.list(x)) x <- unlist(x)
  if (length(x) == 0) return("$0")
  x <- as.numeric(x[1])
  if (is.na(x)) return("$0")
  if (abs(x) >= 1e6) {
    paste0("$", round(x / 1e6, 2), " M")
  } else {
    dollar(x, accuracy = 1)
  }
}

get_portfolio_phase <- function(age, growth_end, transition_end) {
  if (age < growth_end) {
    return("growth")
  } else if (age < transition_end) {
    return("transition")
  } else {
    return("retirement")
  }
}

# ==============================================================================
# CSS (UPDATED FOR VISIBILITY)
# ==============================================================================

custom_css <- "
@import url('https://fonts.googleapis.com/css2?family=DM+Sans:ital,opsz,wght@0,9..40,300;0,9..40,400;0,9..40,500;0,9..40,600;0,9..40,700;1,9..40,400&family=JetBrains+Mono:wght@400;500&display=swap');

:root {
  --primary: #1a365d; --secondary: #319795; --accent: #ed8936;
  --bg-card: #ffffff; --text-dark: #1a202c;
}

body {
  font-family: 'DM Sans', -apple-system, sans-serif !important;
  background: linear-gradient(135deg, #f5f7fa 0%, #e4e9f2 100%) !important;
  min-height: 100vh; color: var(--text-dark);
}

.navbar {
  background: linear-gradient(135deg, var(--primary) 0%, var(--primary-light) 100%) !important;
  border: none !important; box-shadow: 0 4px 12px rgba(0,0,0,0.1);
  padding: 0.75rem 1.5rem !important;
}
.navbar-brand { font-weight: 700 !important; color: white !important; }

/* --- FIXED VALUE BOXES --- */
.bslib-value-box {
  border: none !important; border-radius: 16px !important;
  box-shadow: 0 4px 12px rgba(0,0,0,0.1) !important;
  overflow: hidden !important;
}

/* Explicit Gradient Backgrounds with forced white text */
.bslib-value-box.vb-primary {
  background: linear-gradient(135deg, #1a365d 0%, #2c5282 100%) !important;
  color: white !important;
}
.bslib-value-box.vb-success {
  background: linear-gradient(135deg, #276749 0%, #38a169 100%) !important;
  color: white !important;
}
.bslib-value-box.vb-info {
  background: linear-gradient(135deg, #285e61 0%, #319795 100%) !important;
  color: white !important;
}
.bslib-value-box.vb-warning {
  background: linear-gradient(135deg, #c05621 0%, #ed8936 100%) !important;
  color: white !important;
}
.bslib-value-box.vb-danger {
  background: linear-gradient(135deg, #c53030 0%, #e53e3e 100%) !important;
  color: white !important;
}
.bslib-value-box.vb-purple {
  background: linear-gradient(135deg, #553c9a 0%, #805ad5 100%) !important;
  color: white !important;
}

.bslib-value-box .value-box-value { color: white !important; font-family: 'JetBrains Mono', monospace !important; font-weight: 700; }
.bslib-value-box .value-box-title { color: rgba(255,255,255,0.9) !important; font-weight: 500; text-transform: uppercase; letter-spacing: 0.05em; }
.bslib-value-box .value-box-showcase i { color: rgba(255,255,255,0.8) !important; }

/* Cards */
.card {
  border: none !important; border-radius: 16px !important;
  box-shadow: 0 4px 12px rgba(0,0,0,0.05) !important; background: var(--bg-card) !important;
}
.card-header {
  background: transparent !important; border-bottom: 1px solid #e2e8f0 !important;
  font-weight: 600 !important; color: var(--primary) !important;
}

/* Phase Badges */
.phase-badge { display: inline-flex; align-items: center; gap: 0.5rem; padding: 0.5rem 1rem; border-radius: 25px; font-weight: 600; }
.phase-growth { background: rgba(49, 151, 149, 0.1); color: #319795; border: 1px solid #319795; }
.phase-transition { background: rgba(237, 137, 54, 0.1); color: #ed8936; border: 1px solid #ed8936; }
.phase-retirement { background: rgba(26, 54, 93, 0.1); color: #1a365d; border: 1px solid #1a365d; }

.allocation-bar { height: 30px; border-radius: 15px; overflow: hidden; display: flex; box-shadow: inset 0 2px 4px rgba(0,0,0,0.1); }
.allocation-segment { display: flex; align-items: center; justify-content: center; color: white; font-weight: 600; font-size: 0.75rem; }
"

portfolio_allocations <- list(
  growth = list(name = "Growth Phase", stock_pct = 90, bond_pct = 10, holdings = data.frame(asset_class = c("US Total Market", "International", "Bonds"), allocation = c(60, 30, 10), ticker = c("VTI", "VXUS", "BND"), expense_ratio = c(0.03, 0.07, 0.03), yield = c(1.5, 3.0, 3.5), type = c("Stock", "Stock", "Bond"))),
  transition = list(name = "Transition Phase", stock_pct = 70, bond_pct = 30, holdings = data.frame(asset_class = c("US Total Market", "International", "Bonds"), allocation = c(45, 25, 30), ticker = c("VTI", "VXUS", "BND"), expense_ratio = c(0.03, 0.07, 0.03), yield = c(1.5, 3.0, 3.5), type = c("Stock", "Stock", "Bond"))),
  retirement = list(name = "Retirement Phase", stock_pct = 60, bond_pct = 40, holdings = data.frame(asset_class = c("US Total Market", "Dividend Growth", "Bonds", "TIPS"), allocation = c(30, 30, 30, 10), ticker = c("VTI", "SCHD", "BND", "VTIP"), expense_ratio = c(0.03, 0.06, 0.03, 0.05), yield = c(1.5, 3.5, 3.5, 2.0), type = c("Stock", "Stock", "Bond", "Bond")))
)

# ==============================================================================
# ENGINES
# ==============================================================================

calculate_ss_benefit <- function(pia, claim_age, fra = 67) {
  if (is.null(pia) || is.na(pia)) return(0)
  months_from_fra <- (claim_age - fra) * 12
  if (months_from_fra < 0) {
    months_early <- abs(months_from_fra)
    reduction <- if (months_early <= 36) months_early * (5/9)/100 else (36 * (5/9)/100) + ((months_early - 36) * (5/12)/100)
    return(pia * (1 - reduction))
  } else {
    increase <- months_from_fra * (2/3) / 100
    return(pia * (1 + increase))
  }
}

optimize_ss_claiming <- function(pia, current_age, lifespan, other_income, expenses, savings, return_rate, inflation, ss_return_rate, include_spouse=FALSE, spouse_pia=0, spouse_age=current_age) {
  claim_ages <- 62:70
  res <- data.frame(claim_age = claim_ages)
  res$monthly_benefit <- 0; res$lifetime_benefit <- 0; res$lifetime_pv <- 0; res$tvm_cumulative <- 0
  real_return <- (1 + return_rate)/(1 + inflation) - 1
  
  for(i in 1:nrow(res)) {
    ca <- claim_ages[i]
    ben <- calculate_ss_benefit(pia, ca, 67)
    spouse_ben <- 0
    if(include_spouse && spouse_pia > 0) {
      own <- calculate_ss_benefit(spouse_pia, 67, 67)
      spousal <- pia * 0.5
      spouse_ben <- max(own, spousal)
    }
    total_monthly <- ben + spouse_ben
    res$monthly_benefit[i] <- total_monthly
    years_collecting <- max(0, lifespan - ca)
    res$lifetime_benefit[i] <- total_monthly * 12 * years_collecting
    
    pv_sum <- 0; tvm_sum <- 0
    if(years_collecting > 0) {
      for(yr in 1:years_collecting) {
        time_elapsed <- (ca - current_age) + (yr - 1)
        if(time_elapsed < 0) time_elapsed <- 0
        pv_sum <- pv_sum + (total_monthly * 12) / ((1 + real_return)^time_elapsed)
        years_to_grow <- lifespan - (ca + yr - 1)
        if(years_to_grow > 0) tvm_sum <- tvm_sum + (total_monthly * 12) * ((1 + ss_return_rate)^years_to_grow)
        else tvm_sum <- tvm_sum + (total_monthly * 12)
      }
    }
    res$lifetime_pv[i] <- pv_sum
    res$tvm_cumulative[i] <- tvm_sum
  }
  list(results = res, optimal_nominal = res$claim_age[which.max(res$lifetime_benefit)], optimal_pv = res$claim_age[which.max(res$lifetime_pv)], optimal_tvm = res$claim_age[which.max(res$tvm_cumulative)])
}

run_monte_carlo <- function(current_age, retirement_age, lifespan, current_savings, monthly_savings, nonret_savings, nonret_annual_contrib, nonret_stop_age, monthly_expenses_base, monthly_healthcare, monthly_ss_benefit, ss_claim_age, monthly_fun_job, other_monthly_income, inheritance_amount, inheritance_age, include_rental, rental_net_with, rental_net_paid, rental_payoff_age, rental_start_age, r_pre, r_ret, vol, inf_mean, inf_vol, hc_inf, include_ltc, ltc_mo, ltc_prob, ltc_yrs, n_sims=500) {
  years_total <- lifespan - current_age
  if(years_total <= 0) return(NULL)
  final_values <- numeric(n_sims)
  success_count <- 0
  all_paths <- matrix(0, nrow=n_sims, ncol=years_total+1)
  ltc_start <- lifespan - ltc_yrs
  
  for(s in 1:n_sims) {
    ret_bal <- current_savings; non_bal <- nonret_savings; path <- numeric(years_total+1); path[1] <- ret_bal + non_bal
    this_ltc <- include_ltc && (runif(1) < ltc_prob)
    for(y in 1:years_total) {
      age <- current_age + y
      mkt_ret <- rnorm(1, if(age < retirement_age) r_pre else r_ret, vol)
      this_inf <- rnorm(1, inf_mean, inf_vol)
      cum_inf <- (1 + this_inf)^(y-1)
      exp_base <- monthly_expenses_base * 12 * cum_inf
      hc_fac <- if(age >= 65) 0.6 else 1.0
      exp_hc <- monthly_healthcare * 12 * hc_fac * ((1+hc_inf)^(y-1))
      exp_ltc <- if(this_ltc && age >= ltc_start) ltc_mo * 12 * cum_inf else 0
      total_exp <- exp_base + exp_hc + exp_ltc
      
      inc_ss <- if(age >= ss_claim_age) monthly_ss_benefit * 12 * cum_inf else 0
      inc_fun <- if(age >= retirement_age && age < ss_claim_age) monthly_fun_job * 12 * cum_inf else 0
      inc_pen <- if(age >= retirement_age) other_monthly_income * 12 * cum_inf else 0
      inc_rent <- 0
      if(include_rental && age >= rental_start_age) {
        val <- if(age < rental_payoff_age) rental_net_with else rental_net_paid
        inc_rent <- val * 12 * cum_inf
      }
      
      if(age < retirement_age) {
        ret_bal <- ret_bal * (1+mkt_ret) + (monthly_savings * 12)
        non_contrib <- if(age < nonret_stop_age) nonret_annual_contrib else 0
        non_bal <- non_bal * (1+mkt_ret) + non_contrib + inc_rent
      } else {
        total_inc <- inc_ss + inc_fun + inc_pen + inc_rent
        net_need <- max(0, total_exp - total_inc)
        ret_bal <- ret_bal * (1+mkt_ret)
        non_bal <- non_bal * (1+mkt_ret)
        if(non_bal >= net_need) non_bal <- non_bal - net_need
        else { rem <- net_need - non_bal; non_bal <- 0; ret_bal <- ret_bal - rem }
      }
      if(inheritance_amount > 0 && age == inheritance_age) non_bal <- non_bal + inheritance_amount
      tot <- max(0, ret_bal + non_bal)
      path[y+1] <- tot
      if(tot <= 0) { path[(y+1):(years_total+1)] <- 0; break }
    }
    all_paths[s,] <- path
    final_values[s] <- path[years_total+1]
    if(final_values[s] > 0) success_count <- success_count + 1
  }
  qs <- apply(all_paths, 2, quantile, probs=c(0.05, 0.25, 0.5, 0.75, 0.95), na.rm=TRUE)
  list(success_rate = (success_count/n_sims)*100, median_final = median(final_values), p5_final = quantile(final_values, 0.05), p95_final = quantile(final_values, 0.95), summary_df = data.frame(age = current_age:(current_age+years_total), p5 = qs[1,], p25 = qs[2,], p50 = qs[3,], p75 = qs[4,], p95 = qs[5,]))
}

# ==============================================================================
# UI DEFINITION
# ==============================================================================

ui <- page_navbar(
  title = tags$span(icon("chart-line"), " Retirement Planner Pro"),
  theme = bs_theme(version = 5, bootswatch = "flatly", primary = "#1a365d"),
  header = tags$head(tags$style(HTML(custom_css))),
  
  # --- CALCULATOR TAB ---
  nav_panel("Calculator", icon = icon("calculator"),
            layout_sidebar(
              sidebar = sidebar(width = 380, bg = "white",
                                accordion(
                                  accordion_panel("Personal Info", icon=icon("user"),
                                                  sliderInput("current_age", "Current Age", 18, 70, 37),
                                                  sliderInput("retirement_age", "Retirement Age", 40, 80, 55),
                                                  sliderInput("lifespan", "Lifespan", 70, 105, 90)
                                  ),
                                  accordion_panel("Savings & Income", icon=icon("piggy-bank"),
                                                  numericInput("current_savings", "Retirement Savings ($)", 522000, step=1000),
                                                  numericInput("annual_contributions", "Annual 401k/IRA ($)", 45000, step=1000),
                                                  numericInput("nonret_savings", "Brokerage Savings ($)", 28000, step=1000),
                                                  numericInput("nonret_contributions", "Annual Brokerage ($)", 19000, step=1000),
                                                  sliderInput("nonret_stop_age", "Stop Brokerage Contrib. At", 40, 70, 60),
                                                  numericInput("pension", "Pension (Monthly)", 0),
                                                  sliderInput("fun_job_income", "Bridge Job Income", 0, 10000, 2000, pre="$")
                                  ),
                                  accordion_panel("Expenses", icon=icon("credit-card"),
                                                  sliderInput("housing", "Housing", 0, 8000, 1000, pre="$"),
                                                  sliderInput("food", "Food & Groceries", 0, 3000, 800, pre="$"),
                                                  sliderInput("transportation", "Transport", 0, 2000, 500, pre="$"),
                                                  sliderInput("health_insurance", "Health Ins.", 0, 3000, 600, pre="$"),
                                                  sliderInput("entertainment", "Fun/Travel", 0, 5000, 600, pre="$"),
                                                  sliderInput("other_expenses", "Other", 0, 3000, 400, pre="$"),
                                                  checkboxInput("include_ltc", "Include Long-Term Care?", TRUE),
                                                  conditionalPanel("input.include_ltc",
                                                                   sliderInput("ltc_monthly", "LTC Cost/Mo", 2000, 15000, 6000, pre="$"),
                                                                   sliderInput("ltc_probability", "LTC Probability", 0, 100, 50, post="%"),
                                                                   sliderInput("ltc_years", "LTC Years", 1, 10, 3)
                                                  )
                                  ),
                                  accordion_panel("Rental & Inheritance", icon=icon("house"),
                                                  checkboxInput("include_rental", "Include Rental Property", FALSE),
                                                  conditionalPanel("input.include_rental",
                                                                   numericInput("rental_income", "Rental Income", 3200),
                                                                   numericInput("rental_mortgage", "Mortgage", 1990),
                                                                   numericInput("rental_expenses", "Expenses", 540),
                                                                   sliderInput("rental_start_age", "Start Age", 30, 80, 45),
                                                                   sliderInput("rental_mortgage_payoff_age", "Payoff Age", 40, 80, 60)
                                                  ),
                                                  numericInput("inheritance", "Inheritance ($)", 0, step=10000),
                                                  sliderInput("inheritance_age", "Inheritance Age", 30, 90, 60)
                                  ),
                                  accordion_panel("Market & SS", icon=icon("chart-bar"),
                                                  sliderInput("growth_return", "Growth Return", 2, 12, 10, post="%", step=0.1),
                                                  sliderInput("retirement_return", "Retirement Return", 2, 10, 6, post="%", step=0.1),
                                                  sliderInput("inflation_rate", "Inflation", 0, 10, 3, post="%", step=0.1),
                                                  sliderInput("ss_claim_age", "SS Claim Age", 62, 70, 67)
                                  )
                                )
              ),
              div(
                uiOutput("current_phase_display"),
                layout_columns(
                  value_box(title="At Retirement", value=textOutput("amount_at_retire"), class="vb-primary", showcase=icon("bullseye")),
                  value_box(title="Final Net Worth", value=textOutput("final_net_worth"), class="vb-success", showcase=icon("vault")),
                  value_box(title="Success Rate (MC)", value=textOutput("mc_success_mini"), class="vb-info", showcase=icon("dice")),
                  value_box(title="Monthly Spend", value=textOutput("monthly_spend_disp"), class="vb-warning", showcase=icon("credit-card"))
                ),
                layout_columns(
                  col_widths = c(8, 4),
                  card(card_header("Net Worth Projection"), plotlyOutput("main_plot", height="400px")),
                  card(card_header("Expense Breakdown"), plotOutput("expense_donut", height="400px"))
                ),
                card(card_header("Detailed Metrics"), tableOutput("metrics_table"))
              )
            )
  ),
  
  # --- PORTFOLIO TAB ---
  nav_panel("Portfolio", icon = icon("chart-pie"),
            layout_sidebar(
              sidebar = sidebar(width=350, bg="white",
                                div(class="sidebar-title", "Portfolio Input"),
                                p(class="text-muted small", "Syncs from Accounts tab automatically."),
                                numericInput("holding_us", "US Stocks ($)", 450000),
                                numericInput("holding_intl", "Intl Stocks ($)", 25000),
                                numericInput("holding_bond", "Bonds ($)", 50000),
                                numericInput("holding_cash", "Cash/Other ($)", 25000),
                                hr(),
                                sliderInput("rebalance_thresh", "Rebalance Threshold", 1, 10, 5, post="%"),
                                uiOutput("portfolio_total_disp")
              ),
              div(
                layout_columns(
                  card(card_header("Current vs Target Allocation"), uiOutput("allocation_comparison")),
                  card(card_header("Action Plan"), uiOutput("rebalance_actions"))
                ),
                card(card_header("Recommended Funds"), tableOutput("fund_recs"))
              )
            )
  ),
  
  # --- ACCOUNTS TAB ---
  nav_panel("Accounts", icon = icon("wallet"),
            layout_sidebar(
              sidebar = sidebar(width=320, bg="white",
                                div(class="sidebar-title", "Manage Accounts"),
                                actionButton("add_account", "Add New Account", class="btn-primary w-100 mb-2"),
                                hr(),
                                downloadButton("save_csv", "Save to CSV", class="btn-success w-100 mb-2"),
                                fileInput("load_csv", "Load from CSV", accept=".csv"),
                                p(class="text-muted small", "Totals sync to Calculator & Portfolio tabs.")
              ),
              div(
                layout_columns(
                  value_box(title="Retirement", value=textOutput("acc_ret_tot"), class="vb-primary"),
                  value_box(title="Non-Retirement", value=textOutput("acc_non_tot"), class="vb-success"),
                  value_box(title="Grand Total", value=textOutput("acc_grand_tot"), class="vb-purple")
                ),
                uiOutput("accounts_list_ui")
              )
            )
  ),
  
  # --- MONTE CARLO TAB ---
  nav_panel("Monte Carlo", icon = icon("dice"),
            layout_sidebar(
              sidebar = sidebar(width=300, bg="white",
                                div(class="sidebar-title", "Simulation Settings"),
                                sliderInput("mc_sims", "Simulations", 100, 2000, 500),
                                sliderInput("mc_volatility", "Volatility", 5, 25, 15, post="%"),
                                checkboxInput("mc_autorun", "Auto-Run?", TRUE),
                                conditionalPanel("!input.mc_autorun", actionButton("mc_run_btn", "Run Simulation", class="btn-primary w-100"))
              ),
              div(
                layout_columns(
                  value_box(title="Success Rate", value=textOutput("mc_success"), class="vb-success"),
                  value_box(title="Median Result", value=textOutput("mc_median"), class="vb-primary"),
                  value_box(title="Worst Case (5%)", value=textOutput("mc_p5"), class="vb-danger"),
                  value_box(title="Best Case (95%)", value=textOutput("mc_p95"), class="vb-info")
                ),
                card(card_header("Probability Fan Chart"), plotOutput("mc_fan_chart", height="500px"))
              )
            )
  ),
  
  # --- SOCIAL SECURITY TAB ---
  nav_panel("Social Security", icon = icon("landmark"),
            layout_sidebar(
              sidebar = sidebar(width=350, bg="white",
                                div(class="sidebar-title", "SS Settings"),
                                numericInput("ss_pia_input", "Primary Insurance Amount (PIA)", 2500),
                                sliderInput("ss_inv_return", "Reinvestment Return", 0, 10, 6, post="%"),
                                checkboxInput("ss_spouse", "Include Spousal Benefit", FALSE),
                                conditionalPanel("input.ss_spouse",
                                                 numericInput("ss_spouse_pia", "Spouse PIA", 1200),
                                                 sliderInput("ss_spouse_age", "Spouse Age", 50, 80, 60)
                                ),
                                actionButton("run_ss_opt", "Optimize Strategy", class="btn-primary w-100 mt-3")
              ),
              div(
                layout_columns(
                  value_box(title="Optimal Lifetime", value=textOutput("ss_opt_nom"), class="vb-primary"),
                  value_box(title="Optimal PV", value=textOutput("ss_opt_pv"), class="vb-success"),
                  value_box(title="Optimal Invested (TVM)", value=textOutput("ss_opt_tvm"), class="vb-purple")
                ),
                layout_columns(
                  card(card_header("Time Value of Money Analysis"), plotOutput("ss_tvm_plot")),
                  card(card_header("Lifetime Benefit Comparison"), plotOutput("ss_nom_plot"))
                ),
                card(card_header("Detailed Table"), tableOutput("ss_detail_table"))
              )
            )
  ),
  
  # --- GUIDE TAB ---
  nav_panel("Guide", icon = icon("book"),
            card(
              card_header("User Guide"),
              h4("How to use this planner"),
              tags$ul(
                tags$li(strong("Calculator:"), " The main hub. Set your age, savings, and expenses. Includes logic for 'Bridge Jobs' (income between retiring and claiming SS) and Rental Properties."),
                tags$li(strong("Accounts:"), " Add specific accounts (401k, Roth, Brokerage). The totals here automatically sync to the Calculator and Portfolio inputs."),
                tags$li(strong("Portfolio:"), " Analyze your asset allocation. The app suggests rebalancing actions based on your current phase of life (Growth, Transition, Retirement)."),
                tags$li(strong("Monte Carlo:"), " Simulates 500+ market scenarios to give you a 'Probability of Success' rather than just a fixed number."),
                tags$li(strong("Social Security:"), " An advanced optimizer that calculates the 'Time Value of Money'. It answers: 'Is it better to claim early and invest the money, or wait for the higher guaranteed payout?'")
              )
            )
  )
)

# ==============================================================================
# SERVER
# ==============================================================================

server <- function(input, output, session) {
  
  # --- 1. DYNAMIC ACCOUNT MANAGEMENT ---
  
  # Store accounts list
  accounts_list <- reactiveVal(list(
    list(id=1, name="401k", type="retirement", holdings=list(
      list(id=1, class="us_stock", value=300000),
      list(id=2, class="bonds", value=50000)
    )),
    list(id=2, name="Brokerage", type="nonretirement", holdings=list(
      list(id=1, class="intl_stock", value=50000),
      list(id=2, class="cash", value=20000)
    ))
  ))
  
  next_id <- reactiveVal(3)
  
  # Helpers to read inputs from the UI into the list
  get_current_accounts <- function() {
    curr <- accounts_list()
    for(i in seq_along(curr)) {
      aid <- curr[[i]]$id
      # Name/Type
      nm <- input[[paste0("acc_name_", aid)]]
      tp <- input[[paste0("acc_type_", aid)]]
      if(!is.null(nm)) curr[[i]]$name <- nm
      if(!is.null(tp)) curr[[i]]$type <- tp
      
      # Holdings
      if(length(curr[[i]]$holdings) > 0) {
        for(j in seq_along(curr[[i]]$holdings)) {
          val <- input[[paste0("h_val_", aid, "_", j)]]
          cls <- input[[paste0("h_cls_", aid, "_", j)]]
          if(!is.null(val)) curr[[i]]$holdings[[j]]$value <- val
          if(!is.null(cls)) curr[[i]]$holdings[[j]]$class <- cls
        }
      }
    }
    curr
  }
  
  # Unified Load Logic Logic
  load_data_from_df <- function(df) {
    tryCatch({
      # 1. Load Inputs (Flat Key-Value)
      std_keys <- df$key[!grepl("^acc_|^h_", df$key)]
      
      for(k in std_keys) {
        v <- df$value[df$key == k]
        try({
          if(grepl("check", k) || grepl("include", k)) updateCheckboxInput(session, k, value=as.logical(v))
          else {
            num_v <- suppressWarnings(as.numeric(v))
            if(!is.na(num_v)) {
              updateNumericInput(session, k, value=num_v)
              updateSliderInput(session, k, value=num_v)
            }
          }
        }, silent=TRUE)
      }
      
      # 2. Load Accounts (Regex Parsing)
      acc_keys <- df$key[grepl("^acc_name_", df$key)]
      acc_ids <- unique(as.numeric(gsub("acc_name_", "", acc_keys)))
      
      if(length(acc_ids) > 0) {
        new_list <- list()
        base_id <- as.integer(Sys.time()) # Ensure fresh IDs
        
        for(rid in acc_ids) {
          nid <- base_id + rid 
          
          nm <- df$value[df$key == paste0("acc_name_", rid)]
          tp <- df$value[df$key == paste0("acc_type_", rid)]
          
          if(length(nm)==0) nm <- paste("Account", rid)
          if(length(tp)==0) tp <- "retirement"
          
          # Holdings Regex
          h_keys <- df$key[grepl(paste0("^h_cls_", rid, "_"), df$key)]
          
          new_holdings <- list()
          if(length(h_keys) > 0) {
            for(hk in h_keys) {
              parts <- strsplit(hk, "_")[[1]] # h, cls, rid, idx
              idx <- parts[4]
              
              val_key <- paste0("h_val_", rid, "_", idx)
              val <- df$value[df$key == val_key]
              cls <- df$value[df$key == hk]
              
              if(length(val)==0) val <- 0
              
              new_holdings[[length(new_holdings)+1]] <- list(class = cls, value = as.numeric(val))
            }
          }
          new_list[[length(new_list)+1]] <- list(id = nid, name = nm, type = tp, holdings = new_holdings)
        }
        accounts_list(new_list)
        return(TRUE)
      }
      return(FALSE)
    }, error = function(e) {
      showNotification(paste("Error loading:", e$message), type="error")
      return(FALSE)
    })
  }
  
  # --- AUTO-LOAD ---
  observe({
    isolate({
      csv_files <- list.files(pattern = "\\.csv$")
      if(length(csv_files) > 0) {
        details <- file.info(csv_files)
        latest_file <- rownames(details)[which.max(details$mtime)]
        df <- read.csv(latest_file, stringsAsFactors=FALSE)
        if(ncol(df) == 2) {
          load_data_from_df(df)
          showNotification(paste("Auto-loaded:", latest_file), type="message", duration=5)
        }
      }
    })
  }, priority = 1000)
  
  # Add Account
  observeEvent(input$add_account, {
    curr <- get_current_accounts()
    nid <- as.integer(Sys.time()) + length(curr)
    curr[[length(curr)+1]] <- list(id=nid, name="New Account", type="retirement", holdings=list())
    accounts_list(curr)
  })
  
  # Render Accounts UI
  output$accounts_list_ui <- renderUI({
    accts <- accounts_list()
    
    lapply(seq_along(accts), function(i) {
      a <- accts[[i]]
      aid <- a$id
      
      h_ui <- if(length(a$holdings) > 0) {
        lapply(seq_along(a$holdings), function(j) {
          h <- a$holdings[[j]]
          div(class="row mb-1",
              div(class="col-5", selectInput(paste0("h_cls_", aid, "_", j), NULL, choices=c("US Stock"="us_stock", "Intl Stock"="intl_stock", "Bond"="bonds", "Cash"="cash"), selected=h$class, width="100%")),
              div(class="col-5", numericInput(paste0("h_val_", aid, "_", j), NULL, value=h$value, min=0, width="100%"))
          )
        })
      } else {
        div(class="text-muted small mb-2", "No holdings.")
      }
      
      card(
        card_header(
          div(class="d-flex justify-content-between align-items-center",
              textInput(paste0("acc_name_", aid), NULL, value=a$name, width="150px"),
              selectInput(paste0("acc_type_", aid), NULL, choices=c("Retirement"="retirement", "Non-Retirement"="nonretirement"), selected=a$type, width="140px"),
              actionButton(paste0("del_acc_", aid), icon("trash"), class="btn-sm btn-danger")
          )
        ),
        div(class="p-2", h_ui, actionButton(paste0("add_h_", aid), "+ Holding", class="btn-sm btn-light mt-2"))
      )
    })
  })
  
  # Dynamic Observers
  observe({
    accts <- accounts_list()
    for(a in accts) {
      local({
        my_a <- a
        observeEvent(input[[paste0("del_acc_", my_a$id)]], {
          curr <- get_current_accounts()
          curr <- curr[!sapply(curr, function(x) x$id == my_a$id)]
          accounts_list(curr)
        }, ignoreInit = TRUE, once = TRUE)
        
        observeEvent(input[[paste0("add_h_", my_a$id)]], {
          curr <- get_current_accounts()
          idx <- which(sapply(curr, function(x) x$id == my_a$id))
          if(length(idx)>0) {
            curr[[idx]]$holdings[[length(curr[[idx]]$holdings)+1]] <- list(class="us_stock", value=0)
            accounts_list(curr)
          }
        }, ignoreInit = TRUE, once = TRUE)
      })
    }
  })
  
  # Account Totals
  acc_totals <- reactive({
    accts <- accounts_list() 
    ret <- 0; non <- 0; us <- 0; intl <- 0; bond <- 0; cash <- 0
    
    for(i in seq_along(accts)) {
      aid <- accts[[i]]$id
      atype <- input[[paste0("acc_type_", aid)]] %||% accts[[i]]$type
      
      h_sum <- 0
      if(length(accts[[i]]$holdings) > 0) {
        for(j in seq_along(accts[[i]]$holdings)) {
          val <- input[[paste0("h_val_", aid, "_", j)]] %||% accts[[i]]$holdings[[j]]$value
          cls <- input[[paste0("h_cls_", aid, "_", j)]] %||% accts[[i]]$holdings[[j]]$class
          
          if(is.numeric(val)) {
            h_sum <- h_sum + val
            if(cls == "us_stock") us <- us + val
            else if(cls == "intl_stock") intl <- intl + val
            else if(cls == "bonds") bond <- bond + val
            else cash <- cash + val
          }
        }
      }
      if(atype == "retirement") ret <- ret + h_sum else non <- non + h_sum
    }
    list(ret=ret, non=non, total=ret+non, us=us, intl=intl, bond=bond, cash=cash)
  })
  
  # Sync
  observe({
    t <- acc_totals()
    updateNumericInput(session, "current_savings", value=t$ret)
    updateNumericInput(session, "nonret_savings", value=t$non)
    updateNumericInput(session, "holding_us", value=t$us)
    updateNumericInput(session, "holding_intl", value=t$intl)
    updateNumericInput(session, "holding_bond", value=t$bond)
    updateNumericInput(session, "holding_cash", value=t$cash)
  })
  
  output$acc_ret_tot <- renderText(format_currency_short(acc_totals()$ret))
  output$acc_non_tot <- renderText(format_currency_short(acc_totals()$non))
  output$acc_grand_tot <- renderText(format_currency_short(acc_totals()$total))
  
  # --- 2. MAIN PROJECTION LOGIC ---
  
  proj_data <- reactive({
    req(input$current_age, input$retirement_age, input$lifespan)
    yrs <- input$lifespan - input$current_age
    df <- data.frame(age = input$current_age:input$lifespan)
    df$year <- 0:(nrow(df)-1)
    
    r_grow <- input$growth_return / 100
    r_ret <- input$retirement_return / 100
    inf <- input$inflation_rate / 100
    real_grow <- (1+r_grow)/(1+inf) - 1
    real_ret <- (1+r_ret)/(1+inf) - 1
    
    base_exp <- (input$housing + input$food + input$transportation + input$entertainment + input$other_expenses)*12
    hc_exp <- input$health_insurance*12
    rent_net <- if(input$include_rental) (input$rental_income - input$rental_mortgage - input$rental_expenses)*12 else 0
    rent_paid <- if(input$include_rental) (input$rental_income - input$rental_expenses)*12 else 0

    # LTC parameters with defaults
    ltc_annual <- if(input$include_ltc) (input$ltc_monthly %||% 6000) * 12 else 0
    ltc_start_age <- if(input$include_ltc) input$lifespan - (input$ltc_years %||% 3) else input$lifespan + 1

    nw <- numeric(nrow(df))
    curr_ret <- input$current_savings
    curr_non <- input$nonret_savings

    for(i in 1:nrow(df)) {
      age <- df$age[i]
      is_retired <- age >= input$retirement_age
      rate <- if(is_retired) real_ret else real_grow

      inflow <- 0
      if(!is_retired) {
        inflow <- input$annual_contributions
        if(age < input$nonret_stop_age) inflow <- inflow + input$nonret_contributions
      } else {
        inflow <- input$pension * 12
        if(age >= input$ss_claim_age) inflow <- inflow + (input$ss_pia_input * 12)
        if(age < input$ss_claim_age) inflow <- inflow + (input$fun_job_income * 12)
      }

      if(input$include_rental && age >= input$rental_start_age) {
        if(age < input$rental_mortgage_payoff_age) inflow <- inflow + rent_net
        else inflow <- inflow + rent_paid
      }

      # Calculate total expenses including healthcare and LTC
      this_exp <- base_exp + hc_exp
      if(input$include_ltc && age >= ltc_start_age) {
        this_exp <- this_exp + ltc_annual
      }
      prev <- if(i==1) (curr_ret + curr_non) else nw[i-1]
      
      if(!is_retired) {
        nw[i] <- prev * (1+rate) + inflow
      } else {
        shortfall <- max(0, this_exp - inflow)
        nw[i] <- prev * (1+rate) - shortfall
      }
      
      if(age == input$inheritance_age) nw[i] <- nw[i] + input$inheritance
      if(nw[i] < 0) nw[i] <- 0
    }
    df$net_worth <- nw
    df
  })
  
  output$final_net_worth <- renderText(format_currency_short(tail(proj_data()$net_worth, 1)))
  output$amount_at_retire <- renderText({
    df <- proj_data()
    val <- df$net_worth[df$age == input$retirement_age]
    if(length(val)==0) val <- df$net_worth[1]
    format_currency_short(val)
  })
  
  output$monthly_spend_disp <- renderText({
    val <- input$housing + input$food + input$transportation + input$entertainment + input$other_expenses + input$health_insurance
    dollar(val)
  })
  
  output$main_plot <- renderPlotly({
    df <- proj_data()
    plot_ly(df, x=~age, y=~net_worth, type='scatter', mode='lines', fill='tozeroy',
            line=list(color='#1a365d'), fillcolor='rgba(26, 54, 93, 0.2)') %>%
      layout(yaxis=list(title="Net Worth (Real $)"), xaxis=list(title="Age"),
             shapes=list(list(type="line", x0=input$retirement_age, x1=input$retirement_age, 
                              y0=0, y1=max(df$net_worth), line=list(color="#ed8936", dash="dash"))))
  })
  
  output$expense_donut <- renderPlot({
    df <- data.frame(
      cat = c("Housing", "Food", "Transport", "Health", "Fun", "Other"),
      val = c(input$housing, input$food, input$transportation, input$health_insurance, input$entertainment, input$other_expenses)
    )
    df <- df[df$val > 0,]
    ggplot(df, aes(x="", y=val, fill=cat)) + geom_bar(stat="identity") + coord_polar("y") + theme_void() + scale_fill_brewer(palette="Spectral")
  })
  
  output$current_phase_display <- renderUI({
    ph <- get_portfolio_phase(input$current_age, 55, 65)
    cls <- switch(ph, "growth"="phase-growth", "transition"="phase-transition", "retirement"="phase-retirement")
    ico <- switch(ph, "growth"="rocket", "transition"="exchange-alt", "retirement"="umbrella-beach")
    div(class="mb-3", span(class=paste("phase-badge", cls), icon(ico), toupper(ph), "PHASE"))
  })
  
  output$metrics_table <- renderTable({
    df <- proj_data()
    nw_ret <- df$net_worth[df$age == input$retirement_age]
    data.frame(
      Metric = c("Retirement Age", "Years in Retirement", "Projected NW @ Retirement", "Inheritance Input"),
      Value = c(input$retirement_age, input$lifespan - input$retirement_age, format_currency_short(nw_ret), dollar(input$inheritance))
    )
  }, width="100%")
  
  # --- 3. PORTFOLIO LOGIC ---
  
  port_calcs <- reactive({
    tot <- input$holding_us + input$holding_intl + input$holding_bond + input$holding_cash
    if(tot == 0) return(NULL)
    list(
      us_pct = input$holding_us/tot*100,
      intl_pct = input$holding_intl/tot*100,
      bond_pct = input$holding_bond/tot*100,
      cash_pct = input$holding_cash/tot*100,
      total = tot
    )
  })
  
  output$portfolio_total_disp <- renderUI({
    p <- port_calcs()
    if(is.null(p)) return(NULL)
    h4(class="text-center mt-3", format_currency_short(p$total))
  })
  
  output$allocation_comparison <- renderUI({
    p <- port_calcs()
    if(is.null(p)) return(div("No holdings data."))
    
    # Target
    ph <- get_portfolio_phase(input$current_age, 55, 65)
    tgt <- portfolio_allocations[[ph]]
    t_stk <- tgt$stock_pct; t_bnd <- tgt$bond_pct
    
    tagList(
      h6("Current"),
      div(class="allocation-bar mb-3",
          div(class="allocation-segment", style=paste0("width:", p$us_pct, "%; background:#1a365d;"), "US"),
          div(class="allocation-segment", style=paste0("width:", p$intl_pct, "%; background:#319795;"), "Intl"),
          div(class="allocation-segment", style=paste0("width:", p$bond_pct, "%; background:#ed8936;"), "Bond")
      ),
      h6(paste("Target (", ph, ")")),
      div(class="allocation-bar",
          div(class="allocation-segment", style=paste0("width:", t_stk*0.7, "%; background:#1a365d;"), "US"),
          div(class="allocation-segment", style=paste0("width:", t_stk*0.3, "%; background:#319795;"), "Intl"),
          div(class="allocation-segment", style=paste0("width:", t_bnd, "%; background:#ed8936;"), "Bond")
      )
    )
  })
  
  output$rebalance_actions <- renderUI({
    p <- port_calcs()
    if(is.null(p)) return(NULL)
    
    ph <- get_portfolio_phase(input$current_age, 55, 65)
    tgt <- portfolio_allocations[[ph]]
    
    # Simplified target comparison (Stocks vs Bonds)
    curr_stk <- p$us_pct + p$intl_pct
    tgt_stk <- tgt$stock_pct
    diff <- curr_stk - tgt_stk
    
    if(abs(diff) < input$rebalance_thresh) {
      div(class="alert alert-success", icon("check"), "Portfolio Balanced")
    } else {
      act <- if(diff > 0) "Sell Stocks, Buy Bonds" else "Buy Stocks, Sell Bonds"
      div(class="alert alert-warning", icon("exclamation-triangle"), 
          strong("Rebalance Needed:"), act, paste0("(", round(abs(diff),1), "% drift)"))
    }
  })
  
  output$fund_recs <- renderTable({
    ph <- get_portfolio_phase(input$current_age, 55, 65)
    portfolio_allocations[[ph]]$holdings
  })
  
  # --- 4. MONTE CARLO LOGIC ---
  
  # Create a reactive trigger that combines autorun and manual run
  mc_trigger <- reactive({
    if(input$mc_autorun) {
      # When autorun is enabled, react to all relevant inputs
      list(
        input$current_age, input$retirement_age, input$lifespan,
        input$current_savings, input$annual_contributions,
        input$nonret_savings, input$nonret_contributions, input$nonret_stop_age,
        input$housing, input$food, input$transportation, input$entertainment, input$other_expenses,
        input$health_insurance, input$ss_pia_input, input$ss_claim_age,
        input$fun_job_income, input$pension, input$inheritance, input$inheritance_age,
        input$include_rental, input$rental_income, input$rental_mortgage, input$rental_expenses,
        input$rental_start_age, input$rental_mortgage_payoff_age,
        input$growth_return, input$retirement_return, input$inflation_rate,
        input$mc_sims, input$mc_volatility,
        input$include_ltc, input$ltc_monthly %||% 6000, input$ltc_probability %||% 50, input$ltc_years %||% 3
      )
    } else {
      input$mc_run_btn
    }
  })

  mc_res <- reactive({
    # Depend on the trigger
    mc_trigger()
    # Rental Net
    rent_net_with <- input$rental_income - input$rental_mortgage - input$rental_expenses
    rent_net_paid <- input$rental_income - input$rental_expenses

    # Handle LTC inputs that might be NULL when conditionalPanel is hidden
    ltc_mo <- input$ltc_monthly %||% 6000
    ltc_prob <- input$ltc_probability %||% 50
    ltc_yrs <- input$ltc_years %||% 3

    run_monte_carlo(
      current_age=input$current_age, retirement_age=input$retirement_age, lifespan=input$lifespan,
      current_savings=input$current_savings, monthly_savings=input$annual_contributions/12,
      nonret_savings=input$nonret_savings, nonret_annual_contrib=input$nonret_contributions,
      nonret_stop_age=input$nonret_stop_age,
      monthly_expenses_base=(input$housing+input$food+input$transportation+input$entertainment+input$other_expenses),
      monthly_healthcare=input$health_insurance,
      monthly_ss_benefit=input$ss_pia_input, ss_claim_age=input$ss_claim_age,
      monthly_fun_job=input$fun_job_income, other_monthly_income=input$pension,
      inheritance_amount=input$inheritance, inheritance_age=input$inheritance_age,
      include_rental=input$include_rental, rental_net_with=rent_net_with, rental_net_paid=rent_net_paid,
      rental_payoff_age=input$rental_mortgage_payoff_age, rental_start_age=input$rental_start_age,
      r_pre=input$growth_return/100, r_ret=input$retirement_return/100, vol=input$mc_volatility/100,
      inf_mean=input$inflation_rate/100, inf_vol=0.015, hc_inf=0.05,
      include_ltc=input$include_ltc, ltc_mo=ltc_mo, ltc_prob=ltc_prob/100,
      ltc_yrs=ltc_yrs, n_sims=input$mc_sims
    )
  })
  
  output$mc_success <- renderText(paste0(round(mc_res()$success_rate, 1), "%"))
  output$mc_success_mini <- renderText(paste0(round(mc_res()$success_rate, 1), "%"))
  output$mc_median <- renderText(format_currency_short(mc_res()$median_final))
  output$mc_p5 <- renderText(format_currency_short(mc_res()$p5_final))
  output$mc_p95 <- renderText(format_currency_short(mc_res()$p95_final))
  
  output$mc_fan_chart <- renderPlot({
    df <- mc_res()$summary_df
    ggplot(df, aes(x=age)) +
      geom_ribbon(aes(ymin=p5, ymax=p95), fill="#319795", alpha=0.15) +
      geom_ribbon(aes(ymin=p25, ymax=p75), fill="#319795", alpha=0.3) +
      geom_line(aes(y=p50), color="#1a365d", size=1.2) +
      geom_vline(xintercept=input$retirement_age, linetype="dashed", color="#e53e3e") +
      scale_y_continuous(labels=dollar_format(scale=1e-6, suffix="M")) +
      theme_minimal() + labs(y="Net Worth", x="Age")
  })
  
  # --- 5. SOCIAL SECURITY LOGIC ---
  
  ss_res <- eventReactive(input$run_ss_opt, {
    optimize_ss_claiming(
      pia=input$ss_pia_input, current_age=input$current_age, lifespan=input$lifespan,
      other_income=input$pension, expenses=0, savings=input$current_savings,
      return_rate=input$growth_return/100, inflation=input$inflation_rate/100,
      ss_return_rate=input$ss_inv_return/100,
      include_spouse=input$ss_spouse, spouse_pia=input$ss_spouse_pia, spouse_age=input$ss_spouse_age
    )
  })
  
  output$ss_opt_nom <- renderText(if(input$run_ss_opt == 0) "--" else paste("Age", ss_res()$optimal_nominal))
  output$ss_opt_pv <- renderText(if(input$run_ss_opt == 0) "--" else paste("Age", ss_res()$optimal_pv))
  output$ss_opt_tvm <- renderText(if(input$run_ss_opt == 0) "--" else paste("Age", ss_res()$optimal_tvm))
  
  output$ss_tvm_plot <- renderPlot({
    if(input$run_ss_opt == 0) return(NULL)
    df <- ss_res()$results
    ggplot(df, aes(x=factor(claim_age), y=tvm_cumulative)) +
      geom_col(fill="#805ad5") + 
      labs(x="Claim Age", y="Total Invested Value (TVM)") +
      scale_y_continuous(labels=dollar_format(scale=1e-3, suffix="K")) + theme_minimal()
  })
  
  output$ss_nom_plot <- renderPlot({
    if(input$run_ss_opt == 0) return(NULL)
    df <- ss_res()$results
    ggplot(df, aes(x=factor(claim_age), y=lifetime_benefit)) +
      geom_col(fill="#319795") +
      labs(x="Claim Age", y="Total Lifetime Payout (Nominal)") +
      scale_y_continuous(labels=dollar_format(scale=1e-3, suffix="K")) + theme_minimal()
  })
  
  output$ss_detail_table <- renderTable({
    if(input$run_ss_opt == 0) return(NULL)
    ss_res()$results %>% 
      mutate(
        Monthly=dollar(monthly_benefit), 
        Lifetime=dollar(lifetime_benefit), 
        PV=dollar(lifetime_pv), 
        TVM=dollar(tvm_cumulative)
      ) %>% select(claim_age, Monthly, Lifetime, PV, TVM)
  }, width="100%")
  
  # --- CSV SAVE/LOAD ---
  
  output$save_csv <- downloadHandler(
    filename = function() { paste0("retirement_plan_", Sys.Date(), ".csv") },
    content = function(file) {
      # 1. Capture Inputs
      inputs_list <- reactiveValuesToList(input)
      exclude <- "^acc_|^h_val_|^h_cls_|^add_|^del_"
      std_keys <- names(inputs_list)[!grepl(exclude, names(inputs_list))]
      std_inputs <- inputs_list[std_keys]
      keep <- sapply(std_inputs, function(x) is.numeric(x) || is.character(x) || is.logical(x))
      
      df_std <- data.frame(
        key=names(std_inputs)[keep], 
        value=as.character(std_inputs)[keep],
        stringsAsFactors = FALSE
      )
      
      # 2. Capture Accounts (Using get_current_accounts for live values)
      accts <- get_current_accounts()
      rows <- list()
      for(a in accts) {
        rows[[length(rows)+1]] <- data.frame(key=paste0("acc_name_", a$id), value=a$name, stringsAsFactors=FALSE)
        rows[[length(rows)+1]] <- data.frame(key=paste0("acc_type_", a$id), value=a$type, stringsAsFactors=FALSE)
        
        if(length(a$holdings) > 0) {
          for(h_idx in seq_along(a$holdings)) {
            h <- a$holdings[[h_idx]]
            rows[[length(rows)+1]] <- data.frame(key=paste0("h_cls_", a$id, "_", h_idx), value=h$class, stringsAsFactors=FALSE)
            rows[[length(rows)+1]] <- data.frame(key=paste0("h_val_", a$id, "_", h_idx), value=as.character(h$value), stringsAsFactors=FALSE)
          }
        }
      }
      
      df_accts <- if(length(rows)>0) do.call(rbind, rows) else NULL
      df_final <- bind_rows(df_std, df_accts)
      
      write.csv(df_final, file, row.names=FALSE)
    }
  )
  
  observeEvent(input$load_csv, {
    req(input$load_csv)
    df <- read.csv(input$load_csv$datapath, stringsAsFactors=FALSE)
    # Check if at least key-value cols exist
    if(all(c("key","value") %in% names(df))) {
      success <- load_data_from_df(df)
      if(success) showNotification("Manual Load Successful!", type="message")
    }
  })
}

shinyApp(ui, server)
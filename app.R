# ==============================================================================
# Retirement Planning Calculator v3.7 (Auto-Load Most Recent CSV)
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
# CSS
# ==============================================================================

custom_css <- "
@import url('https://fonts.googleapis.com/css2?family=DM+Sans:wght@400;500;700&family=JetBrains+Mono:wght@400;500&display=swap');

:root {
  --primary: #1a365d; --secondary: #319795; --accent: #ed8936;
  --bg-card: #ffffff; --text-dark: #1a202c;
}

body { font-family: 'DM Sans', sans-serif !important; background: linear-gradient(135deg, #f5f7fa 0%, #e4e9f2 100%); }
.navbar { background: linear-gradient(135deg, var(--primary), #2c5282) !important; }
.navbar-brand { font-weight: 700 !important; color: white !important; }

.bslib-value-box { border: none !important; border-radius: 12px !important; box-shadow: 0 4px 12px rgba(0,0,0,0.1); }
.bslib-value-box .value-box-value { color: white !important; font-family: 'JetBrains Mono', monospace; }
.bslib-value-box .value-box-title { color: white !important; opacity: 0.9; }

.card { border: none !important; border-radius: 12px !important; box-shadow: 0 2px 8px rgba(0,0,0,0.05); }
.card-header { background: transparent !important; border-bottom: 1px solid #e2e8f0; font-weight: 600; color: var(--primary); }

.phase-badge { padding: 0.5rem 1rem; border-radius: 20px; font-weight: 600; display: inline-flex; align-items: center; gap: 0.5rem; }
.phase-growth { background: rgba(49, 151, 149, 0.1); color: #319795; border: 1px solid #319795; }
.phase-transition { background: rgba(237, 137, 54, 0.1); color: #ed8936; border: 1px solid #ed8936; }
.phase-retirement { background: rgba(26, 54, 93, 0.1); color: #1a365d; border: 1px solid #1a365d; }

.allocation-bar { height: 24px; border-radius: 12px; overflow: hidden; display: flex; }
.allocation-segment { display: flex; align-items: center; justify-content: center; color: white; font-weight: 600; font-size: 0.7rem; }
"

portfolio_allocations <- list(
  growth = list(name="Growth", stock_pct=90, bond_pct=10, holdings=data.frame(class=c("US","Intl","Bond"), alloc=c(60,30,10), ticker=c("VTI","VXUS","BND"))),
  transition = list(name="Transition", stock_pct=70, bond_pct=30, holdings=data.frame(class=c("US","Intl","Bond"), alloc=c(45,25,30), ticker=c("VTI","VXUS","BND"))),
  retirement = list(name="Retirement", stock_pct=60, bond_pct=40, holdings=data.frame(class=c("US","Div","Bond"), alloc=c(30,30,40), ticker=c("VTI","SCHD","BND")))
)

# ==============================================================================
# CALCULATION ENGINES
# ==============================================================================

calculate_ss_benefit <- function(pia, claim_age, fra=67) {
  if (is.null(pia) || is.na(pia)) return(0)
  months <- (claim_age - fra) * 12
  if (months < 0) {
    red <- if(abs(months)<=36) abs(months)*(5/9)/100 else (36*(5/9)/100 + (abs(months)-36)*(5/12)/100)
    return(pia * (1 - red))
  } else {
    return(pia * (1 + months*(2/3)/100))
  }
}

optimize_ss_claiming <- function(pia, current_age, lifespan, other_income, expenses, savings, return_rate, inflation, ss_return_rate, spouse_pia=0, include_spouse=FALSE) {
  ages <- 62:70
  res <- data.frame(claim_age=ages, monthly=0, lifetime=0, pv=0, tvm=0)
  real_r <- (1+return_rate)/(1+inflation)-1
  
  for(i in 1:nrow(res)) {
    age <- ages[i]
    ben <- calculate_ss_benefit(pia, age, 67)
    sp_ben <- if(include_spouse) max(calculate_ss_benefit(spouse_pia, 67, 67), pia*0.5) else 0
    total <- ben + sp_ben
    
    res$monthly[i] <- total
    yrs <- max(0, lifespan - age)
    res$lifetime[i] <- total * 12 * yrs
    
    # PV & TVM
    pv <- 0; tvm <- 0
    if(yrs > 0) {
      for(y in 1:yrs) {
        t <- (age - current_age) + (y - 1)
        if(t>=0) pv <- pv + (total*12)/((1+real_r)^t)
        
        grow_yrs <- lifespan - (age + y - 1)
        if(grow_yrs>0) tvm <- tvm + (total*12)*((1+ss_return_rate)^grow_yrs) else tvm <- tvm + (total*12)
      }
    }
    res$pv[i] <- pv
    res$tvm[i] <- tvm
  }
  list(results=res, opt_nom=ages[which.max(res$lifetime)], opt_pv=ages[which.max(res$pv)], opt_tvm=ages[which.max(res$tvm)])
}

run_monte_carlo <- function(curr_age, ret_age, life, curr_sav, mo_sav, non_sav, non_mo_sav, non_stop,
                            exp_base, exp_hc, ss_ben, ss_age, fun_inc, pen_inc, inherit, inherit_age,
                            rent_inc, rent_mort, rent_exp, rent_start, rent_end_mort, include_rent,
                            r_pre, r_ret, vol, inf_mu, inf_vol, hc_inf, include_ltc, ltc_cost, ltc_prob, ltc_yrs, n_sims=500) {
  
  yrs <- life - curr_age
  if(yrs<=0) return(NULL)
  
  paths <- matrix(0, nrow=n_sims, ncol=yrs+1)
  final_vals <- numeric(n_sims)
  success <- 0
  
  rent_net_mort <- rent_inc - rent_mort - rent_exp
  rent_net_paid <- rent_inc - rent_exp
  
  for(s in 1:n_sims) {
    ret <- curr_sav
    non <- non_sav
    path <- numeric(yrs+1)
    path[1] <- ret + non
    
    has_ltc <- include_ltc && (runif(1) < ltc_prob)
    
    for(y in 1:yrs) {
      age <- curr_age + y
      mkt <- rnorm(1, if(age<ret_age) r_pre else r_ret, vol)
      inf <- rnorm(1, inf_mu, inf_vol)
      cum_inf <- (1+inf)^(y-1)
      
      # Expense
      exp <- exp_base*12*cum_inf
      hc <- exp_hc*12*((1+hc_inf)^(y-1))*(if(age>=65) 0.6 else 1.0)
      ltc <- if(has_ltc && age>=(life-ltc_yrs)) ltc_cost*12*cum_inf else 0
      tot_exp <- exp + hc + ltc
      
      # Income
      ss <- if(age>=ss_age) ss_ben*12*cum_inf else 0
      pen <- if(age>=ret_age) pen_inc*12*cum_inf else 0
      fun <- if(age>=ret_age && age<ss_age) fun_inc*12*cum_inf else 0
      
      rent <- 0
      if(include_rent && age>=rent_start) {
        val <- if(age<rent_end_mort) rent_net_mort else rent_net_paid
        rent <- val * 12 * cum_inf
      }
      
      if(age < ret_age) {
        ret <- ret*(1+mkt) + mo_sav*12
        non_cont <- if(age<non_stop) non_mo_sav else 0
        non <- non*(1+mkt) + non_cont + rent
      } else {
        tot_inc <- ss + pen + fun + rent
        need <- max(0, tot_exp - tot_inc)
        ret <- ret*(1+mkt)
        non <- non*(1+mkt)
        
        if(non >= need) non <- non - need
        else {
          rem <- need - non
          non <- 0
          ret <- ret - rem
        }
      }
      
      if(inherit>0 && age==inherit_age) non <- non + inherit
      
      tot <- max(0, ret + non)
      path[y+1] <- tot
      if(tot<=0) { path[(y+1):(yrs+1)] <- 0; break }
    }
    paths[s,] <- path
    final_vals[s] <- path[yrs+1]
    if(final_vals[s]>0) success <- success + 1
  }
  
  qs <- apply(paths, 2, quantile, probs=c(0.05, 0.25, 0.5, 0.75, 0.95), na.rm=TRUE)
  list(success=success/n_sims*100, median=median(final_vals), p5=quantile(final_vals, 0.05), p95=quantile(final_vals, 0.95), summary=data.frame(age=curr_age:(curr_age+yrs), p5=qs[1,], p25=qs[2,], p50=qs[3,], p75=qs[4,], p95=qs[5,]))
}

# ==============================================================================
# UI
# ==============================================================================

ui <- page_navbar(
  title = tags$span(icon("chart-line"), " Retirement Planner Pro"),
  theme = bs_theme(version = 5, bootswatch = "flatly", primary = "#1a365d"),
  header = tags$head(tags$style(HTML(custom_css))),
  
  # CALCULATOR
  nav_panel("Calculator", icon=icon("calculator"),
            layout_sidebar(
              sidebar = sidebar(width=380, bg="white",
                                accordion(
                                  accordion_panel("Personal Info", icon=icon("user"),
                                                  sliderInput("current_age", "Current Age", 18, 70, 37),
                                                  sliderInput("retirement_age", "Retirement Age", 40, 80, 55),
                                                  sliderInput("lifespan", "Lifespan", 70, 105, 90)
                                  ),
                                  accordion_panel("Savings & Income", icon=icon("piggy-bank"),
                                                  numericInput("current_savings", "Retirement Savings ($)", 522000, step=1000),
                                                  numericInput("annual_contributions", "Annual Retirement ($)", 45000, step=1000),
                                                  numericInput("nonret_savings", "Brokerage Savings ($)", 28000, step=1000),
                                                  numericInput("nonret_contributions", "Annual Brokerage ($)", 19000, step=1000),
                                                  sliderInput("nonret_stop_age", "Stop Brokerage Saving At", 40, 80, 60),
                                                  numericInput("pension", "Pension (Monthly)", 0),
                                                  sliderInput("fun_job_income", "Bridge Job Income", 0, 10000, 2000, pre="$")
                                  ),
                                  accordion_panel("Expenses", icon=icon("credit-card"),
                                                  sliderInput("housing", "Housing", 0, 5000, 1000, pre="$"),
                                                  sliderInput("food", "Food", 0, 3000, 800, pre="$"),
                                                  sliderInput("transportation", "Transport", 0, 2000, 500, pre="$"),
                                                  sliderInput("health_insurance", "Health Ins.", 0, 2000, 600, pre="$"),
                                                  sliderInput("entertainment", "Fun/Travel", 0, 5000, 600, pre="$"),
                                                  sliderInput("other_expenses", "Other", 0, 3000, 400, pre="$"),
                                                  checkboxInput("include_ltc", "Include LTC?", TRUE),
                                                  conditionalPanel("input.include_ltc",
                                                                   sliderInput("ltc_monthly", "LTC Cost", 2000, 15000, 6000),
                                                                   sliderInput("ltc_probability", "Prob.", 0, 100, 50, post="%"),
                                                                   sliderInput("ltc_years", "Years", 1, 10, 3)
                                                  )
                                  ),
                                  accordion_panel("Rental & Inheritance", icon=icon("house"),
                                                  checkboxInput("include_rental", "Include Rental?", FALSE),
                                                  conditionalPanel("input.include_rental",
                                                                   numericInput("rental_income", "Income", 3200),
                                                                   numericInput("rental_mortgage", "Mortgage", 1990),
                                                                   numericInput("rental_expenses", "Expenses", 540),
                                                                   sliderInput("rental_start_age", "Start Age", 30, 80, 45),
                                                                   sliderInput("rental_mortgage_payoff_age", "Payoff Age", 40, 80, 60)
                                                  ),
                                                  numericInput("inheritance", "Inheritance", 0),
                                                  sliderInput("inheritance_age", "Age Received", 30, 90, 60)
                                  ),
                                  accordion_panel("Market & SS", icon=icon("chart-bar"),
                                                  sliderInput("growth_return", "Growth Return", 2, 12, 10, post="%"),
                                                  sliderInput("retirement_return", "Retirement Return", 2, 10, 6, post="%"),
                                                  sliderInput("inflation_rate", "Inflation", 0, 10, 3, post="%"),
                                                  sliderInput("ss_claim_age", "SS Claim Age", 62, 70, 67)
                                  )
                                )
              ),
              div(
                uiOutput("phase_badge"),
                layout_columns(
                  value_box(title="At Retirement", value=textOutput("val_at_ret"), theme="primary", showcase=icon("bullseye")),
                  value_box(title="Final Net Worth", value=textOutput("val_final"), theme="success", showcase=icon("vault")),
                  value_box(title="Success Rate", value=textOutput("val_success"), theme="info", showcase=icon("dice")),
                  value_box(title="Monthly Spend", value=textOutput("val_spend"), theme="warning", showcase=icon("credit-card"))
                ),
                layout_columns(col_widths=c(8,4),
                               card(card_header("Net Worth Projection"), plotlyOutput("plot_nw", height="400px")),
                               card(card_header("Expenses"), plotOutput("plot_exp", height="400px"))
                ),
                card(card_header("Key Metrics"), tableOutput("table_metrics"))
              )
            )
  ),
  
  # PORTFOLIO
  nav_panel("Portfolio", icon=icon("chart-pie"),
            layout_sidebar(
              sidebar = sidebar(width=300, bg="white",
                                h5("Current Holdings"),
                                p(class="text-muted small", "Syncs from Accounts tab."),
                                numericInput("holding_us", "US Stocks", 0),
                                numericInput("holding_intl", "Intl Stocks", 0),
                                numericInput("holding_bond", "Bonds", 0),
                                numericInput("holding_cash", "Cash", 0),
                                hr(),
                                sliderInput("rebalance_thresh", "Rebalance Threshold", 1, 10, 5, post="%"),
                                uiOutput("port_total_ui")
              ),
              div(
                layout_columns(
                  card(card_header("Allocation"), uiOutput("alloc_bars")),
                  card(card_header("Action Plan"), uiOutput("rebal_msg"))
                ),
                card(card_header("Recommended Funds"), tableOutput("fund_tbl"))
              )
            )
  ),
  
  # ACCOUNTS
  nav_panel("Accounts", icon=icon("wallet"),
            layout_sidebar(
              sidebar = sidebar(width=320, bg="white",
                                actionButton("add_account", "Add Account", class="btn-primary w-100 mb-2"),
                                hr(),
                                downloadButton("save_csv", "Save to CSV", class="btn-success w-100 mb-2"),
                                fileInput("load_csv", "Load from CSV", accept=".csv"),
                                p("Note: App auto-loads most recent CSV on startup.")
              ),
              div(
                layout_columns(
                  value_box(title="Retirement", value=textOutput("tot_ret"), theme="primary"),
                  value_box(title="Non-Retirement", value=textOutput("tot_non"), theme="success"),
                  value_box(title="Total", value=textOutput("tot_all"), theme="purple", class="value-box-purple")
                ),
                uiOutput("accounts_ui")
              )
            )
  ),
  
  # MONTE CARLO
  nav_panel("Monte Carlo", icon=icon("dice"),
            layout_sidebar(
              sidebar = sidebar(width=300, bg="white",
                                sliderInput("mc_sims", "Simulations", 100, 2000, 500),
                                sliderInput("mc_vol", "Volatility", 5, 25, 15, post="%"),
                                actionButton("run_mc", "Run Simulation", class="btn-primary w-100")
              ),
              div(
                layout_columns(
                  value_box(title="Median", value=textOutput("mc_med"), theme="primary"),
                  value_box(title="Worst 5%", value=textOutput("mc_bad"), theme="danger"),
                  value_box(title="Best 5%", value=textOutput("mc_good"), theme="success")
                ),
                card(card_header("Projection Cone"), plotOutput("mc_plot", height="500px"))
              )
            )
  ),
  
  # SOCIAL SECURITY
  nav_panel("Social Security", icon=icon("landmark"),
            layout_sidebar(
              sidebar = sidebar(width=300, bg="white",
                                numericInput("ss_pia", "PIA Amount", 2500),
                                sliderInput("ss_inv_r", "Reinvest Rate", 0, 10, 6, post="%"),
                                checkboxInput("ss_sp", "Spouse?", FALSE),
                                conditionalPanel("input.ss_sp", numericInput("ss_sp_pia", "Spouse PIA", 1200)),
                                actionButton("run_ss", "Optimize", class="btn-primary w-100 mt-2")
              ),
              div(
                layout_columns(
                  value_box(title="Optimal Lifetime", value=textOutput("ss_opt_nom_txt"), theme="primary"),
                  value_box(title="Optimal PV", value=textOutput("ss_opt_pv_txt"), theme="success"),
                  value_box(title="Optimal TVM", value=textOutput("ss_opt_tvm_txt"), theme="purple", class="value-box-purple")
                ),
                layout_columns(
                  card(card_header("TVM Analysis"), plotOutput("ss_tvm_plot")),
                  card(card_header("Lifetime Payout"), plotOutput("ss_nom_plot"))
                )
              )
            )
  ),
  
  # GUIDE
  nav_panel("Guide", icon=icon("book"),
            card(card_header("Instructions"), 
                 tags$ul(
                   tags$li("App auto-loads your most recent CSV file on startup."),
                   tags$li("Use Accounts tab to list assets; saving to CSV preserves them."),
                   tags$li("Monte Carlo runs 500 simulations to test your plan.")
                 )
            )
  )
)

# ==============================================================================
# SERVER
# ==============================================================================

server <- function(input, output, session) {
  
  # --- ACCOUNTS LOGIC (FRESH IDs) ---
  
  # Default initial state
  default_accounts <- list(
    list(id=1, name="401k", type="retirement", holdings=list(list(class="us_stock", value=300000), list(class="bonds", value=50000))),
    list(id=2, name="Brokerage", type="nonretirement", holdings=list(list(class="intl_stock", value=50000), list(class="cash", value=20000)))
  )
  
  accounts_data <- reactiveVal(default_accounts)
  
  # Helpers to scrape current UI state into list
  get_ui_state <- function() {
    curr <- accounts_data()
    for(i in seq_along(curr)) {
      aid <- curr[[i]]$id
      
      nm <- input[[paste0("acc_name_", aid)]]; tp <- input[[paste0("acc_type_", aid)]]
      if(!is.null(nm)) curr[[i]]$name <- nm
      if(!is.null(tp)) curr[[i]]$type <- tp
      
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
  
  # Unified Load Logic Function
  load_data_from_df <- function(df) {
    tryCatch({
      # 1. Load Inputs
      in_rows <- df[df$type=="input",]
      for(i in seq_len(nrow(in_rows))) {
        k <- in_rows$key[i]; v <- in_rows$value[i]
        try({
          if(grepl("check", k) || grepl("include", k)) updateCheckboxInput(session, k, value=as.logical(v))
          else {
            n <- suppressWarnings(as.numeric(v))
            if(!is.na(n)) { updateNumericInput(session, k, value=n); updateSliderInput(session, k, value=n) }
          }
        }, silent=TRUE)
      }
      
      # 2. Load Accounts (FRESH IDs to force UI refresh)
      acc_rows <- df[df$type %in% c("acc_meta", "holding"),]
      if(nrow(acc_rows)>0) {
        raw_ids <- unique(as.numeric(gsub("_.*", "", acc_rows$key)))
        raw_ids <- raw_ids[!is.na(raw_ids)]
        
        new_list <- list()
        # Base ID on time to ensure freshness
        base_id <- as.integer(Sys.time())
        
        for(rid in raw_ids) {
          # Map old ID (rid) to new fresh ID
          nid <- base_id + rid
          
          nm <- df[df$key==paste0(rid,"_name"), "value"] %||% paste("Account", rid)
          tp <- df[df$key==paste0(rid,"_type"), "value"] %||% "retirement"
          
          # Holdings
          h_cls_rows <- df[grepl(paste0("^", rid, "_[0-9]+_cls$"), df$key), ]
          h_list <- list()
          if(nrow(h_cls_rows)>0) {
            for(r in 1:nrow(h_cls_rows)) {
              k <- h_cls_rows$key[r]
              parts <- strsplit(k, "_")[[1]]
              j <- parts[2]
              val_key <- paste0(rid,"_",j,"_val")
              val <- df[df$key==val_key, "value"] %||% 0
              h_list[[length(h_list)+1]] <- list(class=h_cls_rows$value[r], value=as.numeric(val))
            }
          }
          new_list[[length(new_list)+1]] <- list(id=nid, name=nm, type=tp, holdings=h_list)
        }
        
        # FORCE UPDATE
        accounts_data(new_list)
        return(TRUE)
      }
      return(FALSE)
    }, error = function(e) {
      showNotification(paste("Error loading data:", e$message), type="error")
      return(FALSE)
    })
  }
  
  # --- AUTO-LOAD ON STARTUP ---
  observe({
    # Only run once on startup
    isolate({
      csv_files <- list.files(pattern = "\\.csv$")
      if(length(csv_files) > 0) {
        # Find file with most recent modification time
        details <- file.info(csv_files)
        latest_file <- rownames(details)[which.max(details$mtime)]
        
        df <- read.csv(latest_file, stringsAsFactors=FALSE)
        success <- load_data_from_df(df)
        
        if(success) {
          showNotification(paste("Auto-loaded:", latest_file), type="message", duration=10)
        }
      }
    })
  }, priority = 1000) # High priority ensures it runs early
  
  # Add Account
  observeEvent(input$add_account, {
    curr <- get_ui_state()
    new_id <- as.integer(Sys.time()) + length(curr) 
    curr[[length(curr)+1]] <- list(id=new_id, name="New Account", type="retirement", holdings=list())
    accounts_data(curr)
  })
  
  # Render UI
  output$accounts_ui <- renderUI({
    accts <- accounts_data()
    
    lapply(seq_along(accts), function(i) {
      a <- accts[[i]]
      aid <- a$id
      
      h_ui <- lapply(seq_along(a$holdings), function(j) {
        h <- a$holdings[[j]]
        div(class="row mb-1",
            div(class="col-5", selectInput(paste0("h_cls_", aid, "_", j), NULL, choices=c("US"="us_stock","Intl"="intl_stock","Bond"="bonds","Cash"="cash"), selected=h$class, width="100%")),
            div(class="col-5", numericInput(paste0("h_val_", aid, "_", j), NULL, value=h$value, min=0, width="100%"))
        )
      })
      
      card(
        card_header(div(class="d-flex justify-content-between",
                        textInput(paste0("acc_name_", aid), NULL, value=a$name, width="150px"),
                        selectInput(paste0("acc_type_", aid), NULL, choices=c("Retirement"="retirement", "Brokerage"="nonretirement"), selected=a$type, width="140px"),
                        actionButton(paste0("del_", aid), icon("trash"), class="btn-sm btn-danger")
        )),
        div(class="p-2", h_ui, actionButton(paste0("add_h_", aid), "+ Holding", class="btn-sm btn-light mt-2"))
      )
    })
  })
  
  # Dynamic Observers (Add/Del Holding/Account)
  observe({
    accts <- accounts_data()
    for(a in accts) {
      local({
        my_a <- a
        observeEvent(input[[paste0("del_", my_a$id)]], {
          curr <- get_ui_state()
          curr <- curr[!sapply(curr, function(x) x$id == my_a$id)]
          accounts_data(curr)
        }, ignoreInit=TRUE, once=TRUE)
        
        observeEvent(input[[paste0("add_h_", my_a$id)]], {
          curr <- get_ui_state()
          idx <- which(sapply(curr, function(x) x$id == my_a$id))
          if(length(idx)>0) {
            curr[[idx]]$holdings[[length(curr[[idx]]$holdings)+1]] <- list(class="us_stock", value=0)
            accounts_data(curr)
          }
        }, ignoreInit=TRUE, once=TRUE)
      })
    }
  })
  
  # Totals & Sync
  acc_calcs <- reactive({
    accts <- accounts_data()
    ret <- 0; non <- 0; us <- 0; intl <- 0; bond <- 0; cash <- 0
    
    for(a in accts) {
      aid <- a$id
      atype <- input[[paste0("acc_type_", aid)]] %||% a$type
      
      h_sum <- 0
      if(length(a$holdings)>0) {
        for(j in seq_along(a$holdings)) {
          val <- input[[paste0("h_val_", aid, "_", j)]] %||% a$holdings[[j]]$value
          cls <- input[[paste0("h_cls_", aid, "_", j)]] %||% a$holdings[[j]]$class
          
          if(is.numeric(val)) {
            h_sum <- h_sum + val
            if(cls=="us_stock") us <- us+val
            else if(cls=="intl_stock") intl <- intl+val
            else if(cls=="bonds") bond <- bond+val
            else cash <- cash+val
          }
        }
      }
      if(atype=="retirement") ret <- ret + h_sum else non <- non + h_sum
    }
    list(ret=ret, non=non, tot=ret+non, us=us, intl=intl, bond=bond, cash=cash)
  })
  
  # One-way sync to Calculator
  observe({
    t <- acc_calcs()
    updateNumericInput(session, "current_savings", value=t$ret)
    updateNumericInput(session, "nonret_savings", value=t$non)
    updateNumericInput(session, "holding_us", value=t$us)
    updateNumericInput(session, "holding_intl", value=t$intl)
    updateNumericInput(session, "holding_bond", value=t$bond)
    updateNumericInput(session, "holding_cash", value=t$cash)
  })
  
  output$tot_ret <- renderText(format_currency_short(acc_calcs()$ret))
  output$tot_non <- renderText(format_currency_short(acc_calcs()$non))
  output$tot_all <- renderText(format_currency_short(acc_calcs()$tot))
  
  # --- CALCULATOR LOGIC ---
  
  proj <- reactive({
    req(input$current_age)
    
    rent_mort <- if(input$include_rental) (input$rental_income - input$rental_mortgage - input$rental_expenses) else 0
    rent_paid <- if(input$include_rental) (input$rental_income - input$rental_expenses) else 0
    
    # Simple deterministic calc for main plot
    df <- data.frame(age = input$current_age:input$lifespan)
    df$nw <- 0
    
    curr_ret <- input$current_savings
    curr_non <- input$nonret_savings
    
    r_gr <- input$growth_return/100; r_re <- input$retirement_return/100; inf <- input$inflation_rate/100
    real_gr <- (1+r_gr)/(1+inf)-1; real_re <- (1+r_re)/(1+inf)-1
    
    for(i in 1:nrow(df)) {
      age <- df$age[i]
      rate <- if(age < input$retirement_age) real_gr else real_re
      
      inflow <- 0
      expense <- (input$housing+input$food+input$transportation+input$entertainment+input$other_expenses+input$health_insurance)*12
      
      if(age < input$retirement_age) {
        curr_ret <- curr_ret*(1+rate) + input$annual_contributions
        non_c <- if(age < input$nonret_stop_age) input$nonret_contributions else 0
        
        rent_inc <- 0
        if(input$include_rental && age >= input$rental_start_age) {
          rent_inc <- if(age < input$rental_mortgage_payoff_age) rent_mort*12 else rent_paid*12
        }
        curr_non <- curr_non*(1+rate) + non_c + rent_inc
      } else {
        # Retired
        ss <- if(age >= input$ss_claim_age) calculate_ss_benefit(input$ss_pia, input$ss_claim_age)*12 else 0 # nominal pia approx
        pen <- input$pension*12
        fun <- if(age < input$ss_claim_age) input$fun_job_income*12 else 0
        
        rent_inc <- 0
        if(input$include_rental && age >= input$rental_start_age) {
          rent_inc <- if(age < input$rental_mortgage_payoff_age) rent_mort*12 else rent_paid*12
        }
        
        tot_inc <- ss + pen + fun + rent_inc
        need <- max(0, expense - tot_inc)
        
        curr_ret <- curr_ret*(1+rate)
        curr_non <- curr_non*(1+rate)
        
        if(curr_non >= need) curr_non <- curr_non - need
        else {
          rem <- need - curr_non
          curr_non <- 0
          curr_ret <- curr_ret - rem
        }
      }
      
      if(age == input$inheritance_age) curr_non <- curr_non + input$inheritance
      
      df$nw[i] <- max(0, curr_ret + curr_non)
    }
    df
  })
  
  output$val_final <- renderText(format_currency_short(tail(proj()$nw,1)))
  output$val_at_ret <- renderText({
    d <- proj()
    val <- d$nw[d$age == input$retirement_age]
    format_currency_short(if(length(val)>0) val else 0)
  })
  output$val_spend <- renderText(dollar(input$housing+input$food+input$transportation+input$health_insurance+input$entertainment+input$other_expenses))
  output$val_success <- renderText({
    res <- mc_out()
    if(is.null(res)) "--" else paste0(round(res$success,1), "%")
  })
  
  output$plot_nw <- renderPlotly({
    plot_ly(proj(), x=~age, y=~nw, type='scatter', mode='lines', fill='tozeroy', line=list(color='#1a365d'), fillcolor='rgba(26,54,93,0.1)') %>%
      layout(yaxis=list(title="Net Worth"), xaxis=list(title="Age"))
  })
  
  output$plot_exp <- renderPlot({
    df <- data.frame(Cat=c("House","Food","Trans","Health","Fun","Other"), Val=c(input$housing, input$food, input$transportation, input$health_insurance, input$entertainment, input$other_expenses))
    ggplot(df, aes(x="", y=Val, fill=Cat)) + geom_bar(stat="identity") + coord_polar("y") + theme_void() + scale_fill_brewer(palette="Spectral")
  })
  
  output$phase_badge <- renderUI({
    ph <- get_portfolio_phase(input$current_age, 55, 65)
    cls <- switch(ph, "growth"="phase-growth", "transition"="phase-transition", "retirement"="phase-retirement")
    span(class=cls, toupper(ph))
  })
  
  output$table_metrics <- renderTable({
    d <- proj()
    nw_ret <- d$nw[d$age == input$retirement_age]
    data.frame(Metric=c("Retirement Age","NW @ Retire","Lifespan"), Value=c(input$retirement_age, format_currency_short(nw_ret), input$lifespan))
  }, width="100%")
  
  # --- PORTFOLIO ---
  output$port_total_ui <- renderUI({ h4(class="text-center", format_currency_short(acc_calcs()$tot)) })
  
  output$alloc_bars <- renderUI({
    c <- acc_calcs()
    if(c$tot == 0) return(div("No holdings."))
    p_us <- c$us/c$tot*100; p_in <- c$intl/c$tot*100; p_bd <- c$bond/c$tot*100; p_ch <- c$cash/c$tot*100
    
    # Target
    ph <- get_portfolio_phase(input$current_age, 55, 65)
    tgt <- portfolio_allocations[[ph]]
    t_us <- tgt$stock_pct*0.7; t_in <- tgt$stock_pct*0.3; t_bd <- tgt$bond_pct
    
    tagList(
      h6("Current"),
      div(class="allocation-bar mb-2",
          div(class="allocation-segment", style=paste0("width:",p_us,"%; background:#1a365d;"), "US"),
          div(class="allocation-segment", style=paste0("width:",p_in,"%; background:#319795;"), "Intl"),
          div(class="allocation-segment", style=paste0("width:",p_bd,"%; background:#ed8936;"), "Bond"),
          div(class="allocation-segment", style=paste0("width:",p_ch,"%; background:#718096;"), "Cash")
      ),
      h6(paste("Target:", tgt$name)),
      div(class="allocation-bar",
          div(class="allocation-segment", style=paste0("width:",t_us,"%; background:#1a365d;"), "US"),
          div(class="allocation-segment", style=paste0("width:",t_in,"%; background:#319795;"), "Intl"),
          div(class="allocation-segment", style=paste0("width:",t_bd,"%; background:#ed8936;"), "Bond")
      )
    )
  })
  
  output$rebal_msg <- renderUI({
    c <- acc_calcs(); if(c$tot==0) return(NULL)
    ph <- get_portfolio_phase(input$current_age, 55, 65)
    tgt_stk <- portfolio_allocations[[ph]]$stock_pct
    curr_stk <- (c$us + c$intl)/c$tot * 100
    
    diff <- curr_stk - tgt_stk
    if(abs(diff) < input$rebalance_thresh) div(class="text-success", icon("check"), "Balanced")
    else div(class="text-warning", icon("triangle-exclamation"), paste("Drift:", round(diff,1), "%"))
  })
  
  output$fund_tbl <- renderTable({
    ph <- get_portfolio_phase(input$current_age, 55, 65)
    portfolio_allocations[[ph]]$holdings
  }, width="100%")
  
  # --- MONTE CARLO ---
  mc_out <- eventReactive(input$run_mc, {
    rent_m <- if(input$include_rental) (input$rental_income - input$rental_mortgage - input$rental_expenses) else 0
    rent_p <- if(input$include_rental) (input$rental_income - input$rental_expenses) else 0
    
    run_monte_carlo(
      input$current_age, input$retirement_age, input$lifespan,
      input$current_savings, input$annual_contributions/12,
      input$nonret_savings, input$nonret_contributions, input$nonret_stop_age,
      (input$housing+input$food+input$transportation+input$entertainment+input$other_expenses),
      input$health_insurance, input$ss_pia, input$ss_claim_age,
      input$fun_job_income, input$pension, input$inheritance, input$inheritance_age,
      input$rental_income, input$rental_mortgage, input$rental_expenses, input$rental_start_age, input$rental_mortgage_payoff_age, input$include_rental,
      input$growth_return/100, input$retirement_return/100, input$mc_vol/100,
      input$inflation_rate/100, 0.015, 0.05,
      input$include_ltc, input$ltc_monthly, input$ltc_probability/100, input$ltc_years, input$mc_sims
    )
  })
  
  output$mc_med <- renderText(format_currency_short(mc_out()$median))
  output$mc_bad <- renderText(format_currency_short(mc_out()$p5))
  output$mc_good <- renderText(format_currency_short(mc_out()$p95))
  
  output$mc_plot <- renderPlot({
    res <- mc_out()
    if(is.null(res)) return(NULL)
    ggplot(res$summary, aes(x=age)) +
      geom_ribbon(aes(ymin=p5, ymax=p95), fill="#319795", alpha=0.2) +
      geom_line(aes(y=p50), color="#1a365d", size=1.2) +
      theme_minimal() + labs(y="Net Worth", x="Age")
  })
  
  # --- SS ---
  ss_out <- eventReactive(input$run_ss, {
    optimize_ss_claiming(input$ss_pia, input$current_age, input$lifespan, input$pension, 0, input$current_savings, input$growth_return/100, input$inflation_rate/100, input$ss_inv_r/100, input$ss_sp_pia, input$ss_sp)
  })
  
  output$ss_opt_nom_txt <- renderText(if(input$run_ss==0) "--" else paste("Age", ss_out()$opt_nom))
  output$ss_opt_pv_txt <- renderText(if(input$run_ss==0) "--" else paste("Age", ss_out()$opt_pv))
  output$ss_opt_tvm_txt <- renderText(if(input$run_ss==0) "--" else paste("Age", ss_out()$opt_tvm))
  
  output$ss_tvm_plot <- renderPlot({
    if(input$run_ss==0) return(NULL)
    ggplot(ss_out()$results, aes(x=factor(claim_age), y=tvm)) + geom_col(fill="#805ad5") + theme_minimal() + labs(x="Age", y="TVM Value")
  })
  output$ss_nom_plot <- renderPlot({
    if(input$run_ss==0) return(NULL)
    ggplot(ss_out()$results, aes(x=factor(claim_age), y=lifetime)) + geom_col(fill="#319795") + theme_minimal() + labs(x="Age", y="Lifetime Payout")
  })
  
  # --- CSV SAVE/LOAD (FIXED) ---
  
  output$save_csv <- downloadHandler(
    filename = function() { paste0("retirement_", Sys.Date(), ".csv") },
    content = function(file) {
      # 1. Standard Inputs
      all_in <- reactiveValuesToList(input)
      std_keys <- names(all_in)[!grepl("^acc_|^h_val_|^h_cls_|^add_|^del_", names(all_in))]
      # Filter atomic only
      std_vals <- all_in[std_keys]
      keep <- sapply(std_vals, function(x) is.numeric(x) || is.character(x) || is.logical(x))
      df_std <- data.frame(type="input", key=names(std_vals)[keep], value=as.character(std_vals)[keep], stringsAsFactors=FALSE)
      
      # 2. Account Data (Scrape current state)
      curr_accts <- get_ui_state()
      rows <- list()
      for(a in curr_accts) {
        rows[[length(rows)+1]] <- data.frame(type="acc_meta", key=paste0(a$id,"_name"), value=a$name, stringsAsFactors=FALSE)
        rows[[length(rows)+1]] <- data.frame(type="acc_meta", key=paste0(a$id,"_type"), value=a$type, stringsAsFactors=FALSE)
        if(length(a$holdings)>0) {
          for(j in seq_along(a$holdings)) {
            h <- a$holdings[[j]]
            rows[[length(rows)+1]] <- data.frame(type="holding", key=paste0(a$id,"_",j,"_cls"), value=h$class, stringsAsFactors=FALSE)
            rows[[length(rows)+1]] <- data.frame(type="holding", key=paste0(a$id,"_",j,"_val"), value=as.character(h$value), stringsAsFactors=FALSE)
          }
        }
      }
      
      df_acc <- if(length(rows)>0) do.call(rbind, rows) else NULL
      final <- bind_rows(df_std, df_acc)
      write.csv(final, file, row.names=FALSE)
    }
  )
  
  observeEvent(input$load_csv, {
    req(input$load_csv)
    df <- read.csv(input$load_csv$datapath, stringsAsFactors=FALSE)
    
    # 1. Load Inputs (Reuse Unified Function)
    success <- load_data_from_df(df)
    if(success) showNotification("Manual Load Successful!", type="message")
  })
}

shinyApp(ui, server)
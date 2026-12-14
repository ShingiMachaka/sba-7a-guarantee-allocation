# =====================================================================
# KSB-622 CP7 | Insights Builders | SBA 7(a) Guarantee Scenario Tool (R Shiny)
#
# Who it is for: an SBA program officer planning how to split the 7(a)
# guarantee budget across state x industry x county-poverty groups.
# What it does: re-solves the CP5 linear program every time a control moves,
# shows who gains and loses and why, flags risky changes, and records a
# named human review before any allocation counts as approved.
#
# Needs one file next to this script: app_data.rds (made by CP7_export_app_data.R)
# Packages: shiny, data.table, lpSolve, ggplot2
# Run locally: shiny::runApp("folder with app.R")
# =====================================================================
library(shiny); library(data.table); library(lpSolve); library(ggplot2)

D        <- readRDS("app_data.rds")
SEG      <- as.data.table(D$seg)
VERSIONS <- as.data.table(D$versions)
DEF      <- as.data.table(D$defaults)
CTX      <- D$context
def  <- function(name) DEF[control == name, value]
src  <- function(name) DEF[control == name, paste0(source_type, ": ", source)]
SEV  <- def("severity")
MAIN_VERSION <- "m8_noex"       # team decision: M8, trained on loans with a known outcome (see "Model check" tab)
FEW_LOANS    <- 1000          # a state or industry with fewer FY2018-20 loans than this is marked "(few)"

version_label <- function(v) VERSIONS[version == v, paste0(model, " | ", training)]
pct  <- function(x, d = 1) paste0(formatC(100 * x, format = "f", digits = d), "%")
sgn  <- function(x, d = 1) paste0(ifelse(x >= 0, "+", ""), formatC(100 * x, format = "f", digits = d), "%")

# ---------------------------------------------------------------------
# The optimizer (same model as CP5):
#   maximize   estimated jobs  = sum(jobs per $ x dollars)
#   subject to total dollars      <= budget
#              expected loss      <= loss limit
#              high-poverty share >= floor
#              lo x history <= dollars of each group <= hi x history
# `fixed` = groups a reviewer has locked at their historical dollars.
# ---------------------------------------------------------------------
solve_alloc <- function(seg, loss_rate, budget_mult, loss_mult, floor, lo, hi, fixed = rep(FALSE, nrow(seg))) {
  n <- nrow(seg); h <- seg$h; l <- loss_rate * SEV
  B <- budget_mult * sum(h); L <- loss_mult * sum(l * h)
  lo_v <- ifelse(fixed, 1, lo) * h; hi_v <- ifelse(fixed, 1, hi) * h
  A   <- rbind(rep(1, n), l, as.numeric(seg$high), diag(n), diag(n))
  dir <- c("<=", "<=", ">=", rep(">=", n), rep("<=", n))
  rhs <- c(B, L, floor * B, lo_v, hi_v)
  s <- lp("max", seg$j, A, dir, rhs)
  if (s$status != 0) return(list(ok = FALSE))
  x <- s$solution
  list(ok = TRUE, x = x, jobs = sum(seg$j * x), loss = sum(l * x), loss_limit = L,
       spend = sum(x), high_share = sum(x[seg$high]) / sum(x))
}

# Why might a setting be impossible? Checked in plain terms.
why_infeasible <- function(seg, budget_mult, floor, lo, hi) {
  B <- budget_mult * sum(seg$h)
  max_high <- min(hi * sum(seg$h[seg$high]), B) / B
  msgs <- c()
  if (lo * sum(seg$h) > B) msgs <- c(msgs, "The budget is smaller than every group's minimum (lowest band multiple x past dollars). Raise the budget or lower the band minimum.")
  if (floor > max_high)   msgs <- c(msgs, sprintf("The floor (%s) is above what high-poverty groups can absorb (%s) with this band. Widen the band or lower the floor.", pct(floor), pct(max_high)))
  if (!length(msgs)) msgs <- "The expected-loss limit is too tight for these settings. Raise the loss limit."
  msgs
}

# Group-level summary: who gains and loses, and why
summarise_by <- function(seg, x, loss_rate, by) {
  t <- data.table(g = seg[[by]], h = seg$h, x = x, jobs = seg$jobs, risk_d = loss_rate * seg$h, n = seg$loans)
  t <- t[, .(past = sum(h), new = sum(x), jobs_per_1m = 1e6 * sum(jobs) / sum(h), risk = sum(risk_d) / sum(h), loans = sum(n)), by = g]
  nat_j <- 1e6 * sum(seg$jobs) / sum(seg$h); nat_r <- sum(loss_rate * seg$h) / sum(seg$h)
  t[, `:=`(change = new / past - 1, delta = new - past, risk_vs_avg = risk / nat_r - 1)]
  # Short, honest reason: compare the group's jobs per $ and risk with the national average.
  # A state or industry is a mix of smaller groups, so when neither comparison explains the move we say so.
  more_j <- t$jobs_per_1m > 1.02 * nat_j; fewer_j <- t$jobs_per_1m < 0.98 * nat_j
  low_r  <- t$risk < 0.98 * nat_r;       high_r  <- t$risk > 1.02 * nat_r
  t[, why := fcase(abs(change) < 0.005, "About the same",
                   change > 0 & more_j & low_r,   "More jobs per $, lower risk",
                   change > 0 & more_j,           "More jobs per $",
                   change > 0 & low_r,            "Lower risk",
                   change < 0 & fewer_j & high_r, "Fewer jobs per $, higher risk",
                   change < 0 & fewer_j,          "Fewer jobs per $",
                   change < 0 & high_r,           "Higher risk",
                   default = "Mix of its groups (see note)")]
  t[order(delta)]                                   # biggest dollar losers first
}

show_table <- function(t, label) {
  if (!nrow(t)) return(data.table(Note = "None"))
  m <- function(v) { v <- round(v / 1e6); v[v == 0] <- 0; formatC(v, format = "f", digits = 0, big.mark = ",") }
  out <- t[, .(Group = g, `Past ($M)` = m(past), `Change ($M)` = paste0(ifelse(round(delta / 1e6) > 0, "+", ""), m(delta)),
               `Change (%)` = sgn(change, 0), `Jobs per $1M` = formatC(jobs_per_1m, format = "f", digits = 0),
               Loans = paste0(formatC(loans, format = "d", big.mark = ","), ifelse(loans < FEW_LOANS, " (few)", "")), Why = why)]
  setnames(out, "Group", label); out
}

# =====================================================================
# USER INTERFACE
# =====================================================================
ctrl <- function(id, label, min, max, value, step, name) tagList(
  sliderInput(id, label, min = min, max = max, value = value, step = step, ticks = FALSE),
  tags$div(class = "src", src(name)))

ui <- fluidPage(
  tags$head(tags$style(HTML("
    body{font-family:Calibri,Arial,sans-serif;} .src{font-size:11px;color:#555;margin:-12px 0 10px 0;}
    .kpi{background:#f4f6fa;border-radius:6px;padding:10px;text-align:center;margin-bottom:8px;}
    .kpi h3{margin:2px 0;font-size:24px;} .kpi p{margin:0;font-size:12px;color:#444;}
    .warn{background:#fff4e5;border-left:4px solid #e69500;padding:8px 12px;margin:8px 0;}
    .bad{background:#fdecea;border-left:4px solid #c62828;padding:8px 12px;margin:8px 0;}
    .note{background:#eef4fb;border-left:4px solid #1f5fa8;padding:8px 12px;margin:8px 0;font-size:13px;}"))),
  titlePanel("SBA 7(a) guarantee allocation: scenario tool"),
  div(class = "note", HTML(paste0(
    "<b>What this tool does:</b> suggests how to split the same 7(a) guarantee budget across state, industry and county-poverty groups ",
    "to support more <i>lender-estimated</i> jobs without raising expected losses. It proposes; a named SBA reviewer decides. ",
    "It scores groups, never individual borrowers. <b>EXEMPT loans:</b> their repayment is unknown, so the main risk model is trained only on ",
    "loans with a known outcome; EXEMPT loans still count in the allocation because their dollars and jobs are real."))),
  sidebarLayout(
    sidebarPanel(width = 3,
      h4("Settings"),
      selectInput("version", "Risk model",
                  choices = setNames(VERSIONS$version, sapply(VERSIONS$version, version_label)), selected = MAIN_VERSION),
      tags$div(class = "src", "Team choice: M8 trained on known outcomes is the main version; others are for comparison (see Model check)."),
      ctrl("budget", "Guarantee budget (x FY2018-20 total)", 0.8, 1.2, 1, 0.05, "budget_mult"),
      ctrl("loss",   "Expected-loss limit (x FY2018-20 level)", 0.8, 1.2, 1, 0.05, "loss_mult"),
      ctrl("floor",  "High-poverty floor (% of dollars)", 0, max(15, ceiling(100 * CTX$pop_share_high) + 3), round(100 * def("floor"), 2), 0.25, "floor"),
      ctrl("band",   "Capacity band (x each group's past dollars)", 0.25, 3, c(def("cap_lo"), def("cap_hi")), 0.05, "cap_lo"),
      tags$div(class = "src", src("cap_hi")),
      actionButton("reset", "Reset to defaults")),
    mainPanel(width = 9,
      uiOutput("status"),
      fluidRow(column(3, uiOutput("k_jobs")), column(3, uiOutput("k_loss")), column(3, uiOutput("k_high")), column(3, uiOutput("k_floor"))),
      tabsetPanel(
        tabPanel("Who gains and loses",
          fluidRow(column(6, h4("States losing the most"), tableOutput("state_lose")),
                   column(6, h4("States gaining the most"), tableOutput("state_gain"))),
          h4("Industries losing the most"), tableOutput("sector_lose"),
          h4("Industries gaining the most"), tableOutput("sector_gain"),
          uiOutput("avg_note"),
          plotOutput("state_plot", height = "520px")),
        tabPanel("High-poverty counties",
          uiOutput("hp_note"),
          h4("Industries inside high-poverty counties"), tableOutput("hp_sector"),
          div(class = "note", "The floor protects the high-poverty total, not each business inside it. Industries with at least $10M that lose more than 25% here are flagged for the reviewer.")),
        tabPanel("Model check",
          div(class = "note", HTML(paste0(
            "Checked on FY2018-20 test loans with a <b>known</b> outcome, weighted by dollars. 1.00 means predicted losses match observed losses. ",
            "Every version rates high-poverty counties as riskier, <i>relative to other counties</i>, than they turned out to be ",
            "(compare the two poverty columns: the high-poverty number is ", paste(round(100 * range(VERSIONS$dollar_pred_obs_high / VERSIONS$dollar_pred_obs_low - 1)), collapse = "-"), "% higher in every row). The optimizer compares groups with each other, ",
            "so it leans away from high-poverty groups; that is one reason the floor is needed. The overall level (e.g. 0.71) does not change the allocation, ",
            "because the loss limit is measured with the same model. <b>Fair test</b> = allocation learned on FY2016-17 and applied to FY2018-20; use it as the headline."))),
          tableOutput("versions"),
          h4("How much do state results depend on the risk model?"),
          div(class = "note", "Same settings, each risk model in turn. States at the top move most between models, so treat their results as uncertain. \"(few)\" = fewer than 1,000 FY2018-20 loans."),
          tableOutput("sens")),
        tabPanel("Review and approve",
          div(class = "note", HTML(paste0(
            "<b>Who approves:</b> an SBA Office of Capital Access program manager. <b>What they check:</b> the flagged changes below. ",
            "<b>What they can override:</b> lock any group at its past dollars (the optimizer re-runs around it). ",
            "<b>When to override:</b> local knowledge the data cannot show, e.g. a lender that under-reports jobs, a regional shock, or a group with few loans."))),
          h4("Flagged for review"), tableOutput("flags"),
          selectizeInput("protect_hp", "Protect these industries inside high-poverty counties (keep at past dollars)",
                         choices = sort(unique(SEG$sector[SEG$high])), multiple = TRUE),
          selectizeInput("lock", "Or lock individual groups at their past dollars", choices = NULL, multiple = TRUE),
          textAreaInput("reason", "Reason for any override", width = "100%", rows = 2),
          fluidRow(column(4, textInput("reviewer", "Reviewer name and role")),
                   column(4, checkboxInput("approve", "I have reviewed the flags and approve this allocation", FALSE)),
                   column(4, br(), downloadButton("record", "Download decision record")))),
        tabPanel("Limits of confident use",
          tags$ul(
            tags$li("Jobs are what lenders reported at approval, not jobs created or kept. If some lenders report more generously, their states gain."),
            tags$li("Only approved loans are in the data. Declined and never-applied businesses (often very small, new, or rural firms) are missing. Because each group can grow only to the band's top multiple of its past dollars, groups the program served little stay small."),
            tags$li("Poverty describes the county, not the borrower."),
            tags$li(sprintf("High-poverty counties hold %s of the population but received %s of FY2018-20 dollars. Fewer applications, fewer lenders, more declines and lower demand would each need a different fix; this data cannot tell them apart.", pct(CTX$pop_share_high), pct(CTX$hist_share_high))),
            tags$li("Expected-loss dollars are for comparing options, not forecasts."),
            tags$li("Groups with fewer than 100 loans are marked: read their results as a range."),
            tags$li("Use the fair-test gain (about +12% to +13%) as the headline, not the in-sample number."))))
    )))

# =====================================================================
# SERVER
# =====================================================================
server <- function(input, output, session) {
  SEG[, id := paste(state, sector, ifelse(high, "High poverty", "Lower poverty"), sep = " | ")]
  updateSelectizeInput(session, "lock", choices = SEG$id, server = TRUE)

  observeEvent(input$reset, {
    updateSelectInput(session, "version", selected = MAIN_VERSION)
    updateSliderInput(session, "budget", value = 1); updateSliderInput(session, "loss", value = 1)
    updateSliderInput(session, "floor", value = round(100 * def("floor"), 2))
    updateSliderInput(session, "band", value = c(def("cap_lo"), def("cap_hi")))
  })

  loss_rate <- reactive(SEG[[paste0("loss_rate_", input$version)]])
  fixed     <- reactive(SEG$id %in% input$lock | (SEG$high & SEG$sector %in% input$protect_hp))
  res <- reactive(solve_alloc(SEG, loss_rate(), input$budget, input$loss, input$floor / 100,
                              input$band[1], input$band[2], fixed()))
  res_nofloor <- reactive(solve_alloc(SEG, loss_rate(), input$budget, input$loss, 0, input$band[1], input$band[2], fixed()))
  hist_jobs <- sum(SEG$jobs)

  output$status <- renderUI({
    r <- res()
    if (!r$ok) return(div(class = "bad", HTML(paste("<b>No allocation meets these settings.</b>", paste(why_infeasible(SEG, input$budget, input$floor / 100, input$band[1], input$band[2]), collapse = " ")))))
    if (input$band[2] > 2 || input$band[1] < 0.5) return(div(class = "warn", "The capacity band is wider than our tested range (0.5x-2x). Large moves assume demand we have not measured."))
    NULL
  })
  kpi <- function(value, text) div(class = "kpi", h3(value), p(text))
  at_default <- reactive(input$version == MAIN_VERSION && input$budget == 1 && input$loss == 1 &&
                         abs(input$floor - round(100 * def("floor"), 2)) < 1e-9 &&
                         input$band[1] == def("cap_lo") && input$band[2] == def("cap_hi") && !length(input$lock) && !length(input$protect_hp))
  output$k_jobs <- renderUI({ r <- res(); if (!r$ok) return(NULL)
    oot <- VERSIONS[version == input$version, gain_out_of_time_pct] / 100
    kpi(sgn(oot), HTML(sprintf("estimated jobs vs FY2018-20, <b>fair test at default settings</b> for this model%s. In-sample with current settings: %s",
        if (at_default()) "" else " (does not update with sliders)", sgn(r$jobs / hist_jobs - 1)))) })
  output$k_loss <- renderUI({ r <- res(); if (!r$ok) return(NULL)
    kpi(sprintf("$%.2fB", r$loss / 1e9), sprintf("expected loss (limit $%.2fB), measured with the selected model. Each model gives a different level (CP5/CP6: M4, EXEMPT as repaid, about $0.91B); compare options within one model only.", r$loss_limit / 1e9)) })
  output$k_high <- renderUI({ r <- res(); if (!r$ok) return(NULL)
    kpi(pct(r$high_share, 2), sprintf("of dollars to high-poverty counties (past %s; population %s)", pct(CTX$hist_share_high, 2), pct(CTX$pop_share_high))) })
  output$k_floor <- renderUI({ r <- res(); r0 <- res_nofloor(); if (!r$ok || !r0$ok) return(NULL)
    kpi(formatC(round(r0$jobs - r$jobs), big.mark = ",", format = "d"),
        sprintf("estimated jobs given up for the floor (without it, high-poverty share would be %s)", pct(r0$high_share, 2))) })

  by_state  <- reactive({ r <- res(); req(r$ok); summarise_by(SEG, r$x, loss_rate(), "state") })
  by_sector <- reactive({ r <- res(); req(r$ok); summarise_by(SEG, r$x, loss_rate(), "sector") })
  output$state_lose  <- renderTable(show_table(head(by_state()[delta < 0], 8), label = "State"))
  output$state_gain  <- renderTable(show_table(head(by_state()[order(-delta)][delta > 0], 8), label = "State"))
  output$sector_lose <- renderTable(show_table(head(by_sector()[delta < 0], 6), label = "Industry"), width = "100%")
  output$sector_gain <- renderTable(show_table(head(by_sector()[order(-delta)][delta > 0], 6), label = "Industry"), width = "100%")
  output$avg_note <- renderUI(div(class = "note", sprintf(paste0(
    "Ranked by dollars moved, so large groups come first. National average: %.0f lender-estimated jobs per $1M. ",
    "A state or industry is a mix of smaller groups (state x industry x poverty tier); \"mix of its groups\" means its total moves ",
    "because of which of its groups score high or low, not its overall average."), 1e6 * sum(SEG$jobs) / sum(SEG$h))))
  output$state_plot <- renderPlot({
    t <- copy(by_state())[order(change)][, g := factor(g, levels = g)]
    ggplot(t, aes(x = change, y = g, fill = change > 0)) + geom_col() +
      scale_fill_manual(values = c(`TRUE` = "#1f5fa8", `FALSE` = "#c62828"), guide = "none") +
      scale_x_continuous(labels = function(v) sgn(v, 0)) +
      labs(x = "Change in guarantee dollars vs FY2018-20", y = NULL, title = "Change in dollars by state") +
      theme_minimal(base_size = 12)
  })

  hp_sector <- reactive({ r <- res(); req(r$ok)
    s <- SEG[high == TRUE]; summarise_by(s, r$x[SEG$high], loss_rate()[SEG$high], "sector") })
  output$hp_sector <- renderTable(show_table(hp_sector(), label = "Industry (high-poverty counties)"))
  output$hp_note <- renderUI({ t <- hp_sector(); bad <- t[change < -0.25 & past >= 10e6]
    if (nrow(bad)) div(class = "warn", HTML(paste0("<b>Flag:</b> ", paste(sprintf("%s %s", bad$g, sgn(bad$change, 0)), collapse = ", "),
                                                  " inside high-poverty counties. The reviewer should decide whether to lock any of these.")))
    else div(class = "note", "No industry inside high-poverty counties loses more than 25%.") })

  sens <- reactive({
    res_v <- lapply(VERSIONS$version, function(v) {
      r <- solve_alloc(SEG, SEG[[paste0("loss_rate_", v)]], input$budget, input$loss, input$floor / 100, input$band[1], input$band[2], fixed())
      if (!r$ok) return(NULL)
      t <- summarise_by(SEG, r$x, SEG[[paste0("loss_rate_", v)]], "state")[, .(g, loans, change)]
      setnames(t, "change", v); t })
    req(all(!sapply(res_v, is.null)))
    t <- Reduce(function(a, b) merge(a, b[, -"loans"], by = "g"), res_v)
    ch <- as.matrix(t[, VERSIONS$version, with = FALSE])
    t[, spread := apply(ch, 1, max) - apply(ch, 1, min)][order(-spread)]
  })
  output$sens <- renderTable({
    t <- head(sens(), 12)
    out <- t[, .(State = paste0(g, ifelse(loans < FEW_LOANS, " (few)", "")))]
    for (v in VERSIONS$version) out[[VERSIONS[version == v, paste(sub(" .*", "", model), ifelse(grepl("Known", training), "known", "all"))]]] <- sgn(t[[v]], 0)
    out[["Range (points)"]] <- formatC(100 * t$spread, format = "f", digits = 0)
    out })
  output$versions <- renderTable(VERSIONS[, .(Model = model, Training = training,
    `Ranking (PR-AUC)` = formatC(test_prauc_known, format = "f", digits = 3),
    `Predicted / actual losses: all` = formatC(dollar_pred_obs_all, format = "f", digits = 2),
    `High-poverty` = formatC(dollar_pred_obs_high, format = "f", digits = 2), `Lower-poverty` = formatC(dollar_pred_obs_low, format = "f", digits = 2),
    `Gain, in-sample` = sgn(gain_in_sample_pct / 100), `Gain, fair test` = sgn(gain_out_of_time_pct / 100),
    Main = ifelse(version == MAIN_VERSION, "Yes", ""))])

  flags <- reactive({ r <- res(); req(r$ok)
    st <- by_state(); hp <- hp_sector()
    seg_chg <- SEG[, .(id, small, h, change = r$x / h - 1)]
    small_moves <- seg_chg[small & abs(change) > 0.25][order(-h)]
    rbind(
      st[change < -0.20, .(Flag = "State loses more than 20%", Group = paste0(g, ifelse(loans < FEW_LOANS, " (few loans)", "")), Change = sgn(change, 0))],
      hp[change < -0.25 & past >= 10e6, .(Flag = "High-poverty industry ($10M+) loses more than 25%", Group = g, Change = sgn(change, 0))],
      head(small_moves[, .(Flag = sprintf("Small group (<100 loans) moves 25%%+ (largest 10 of %d shown)", nrow(small_moves)), Group = id, Change = sgn(change, 0))], 10),
      if (length(input$protect_hp)) data.table(Flag = "Protected by reviewer (high-poverty counties)", Group = input$protect_hp, Change = "+0%"),
      if (length(input$lock)) data.table(Flag = "Locked by reviewer", Group = input$lock, Change = "+0%"))
  })
  output$flags <- renderTable(flags())

  output$record <- downloadHandler(
    filename = function() paste0("allocation_decision_", format(Sys.time(), "%Y%m%d_%H%M"), ".csv"),
    content = function(file) {
      r <- res(); req(r$ok)
      head <- data.table(item = c("Reviewer", "Approved", "Override reason", "Protected high-poverty industries", "Risk model", "Budget", "Loss limit", "High-poverty floor",
                                  "Capacity band", "Jobs vs history (in-sample)", "High-poverty share", "Created"),
        value = c(paste0("", input$reviewer), if (isTRUE(input$approve)) "Yes" else "No - draft only", paste0("", input$reason),
                  paste(input$protect_hp, collapse = "; "), version_label(input$version),
                  paste0(input$budget, "x"), paste0(input$loss, "x"), paste0(input$floor, "%"), paste0(input$band[1], "x-", input$band[2], "x"),
                  sgn(r$jobs / hist_jobs - 1), pct(r$high_share, 2), format(Sys.time())))
      alloc <- SEG[, .(group = id, past_dollars = round(h), new_dollars = round(r$x), change = sgn(r$x / h - 1, 1), locked = fixed(), small_group = small)]
      fwrite(head, file); cat("\n", file = file, append = TRUE); fwrite(alloc, file, append = TRUE, col.names = TRUE)
    })
}

shinyApp(ui, server)

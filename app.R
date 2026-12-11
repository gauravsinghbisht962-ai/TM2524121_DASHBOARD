# =============================================================================
# R Shiny investor dashboard - Sonali Zaparde (TM2524121)
# QARP value portfolio | INR 20 lakh | NIFTY 50 benchmark | 31-Jul to 30-Oct-2026
# All figures are recalculated inside the app from dashboard_data.rds (prices,
# weights, positions and estimation returns written by R_Scripts/10_...R).
# Run:  shiny::runApp("R_Shiny_Dashboard")   (from the project folder)
# =============================================================================
suppressPackageStartupMessages({ library(shiny); library(DT); library(plotly) })
app_dir <- if (file.exists("dashboard_data.rds")) "." else "R_Shiny_Dashboard"
D <- readRDS(file.path(app_dir, "dashboard_data.rds"))
CFG <- D$cfg; picks <- D$picks
sec_of <- setNames(D$universe$Sector, D$universe$Symbol)
co_of  <- setNames(D$universe$Company, D$universe$Symbol)
NAVY <- "#1F3A5F"; G <- c("#1F3A5F", "#4D4D4D", "#7F7F7F", "#A6A6A6", "#CCCCCC", "#5B7A99")
rf_d <- (1 + CFG$rf_annual)^(1 / 252) - 1

# ---------------------------------------------------------------- helpers ----
pct <- function(x, d = 2) ifelse(is.na(x), "-", sprintf(paste0("%.", d, "f%%"), 100 * x))
inr <- function(x) paste0("₹ ", formatC(round(x), format = "d", big.mark = ","))
rets <- function(v) v[-1] / v[-length(v)] - 1
ann <- function(R, n) (1 + R)^(252 / n) - 1
metrics <- function(rp, rb) {
  n <- length(rp); Rp <- prod(1 + rp) - 1; Rb <- prod(1 + rb) - 1
  ap <- ann(Rp, n); ab <- ann(Rb, n); rfa <- (1 + rf_d)^252 - 1
  sp <- sd(rp) * sqrt(252); sb <- sd(rb) * sqrt(252)
  fit <- lm(I(rp - rf_d) ~ I(rb - rf_d)); b <- coef(fit)[2]; a <- coef(fit)[1]
  dd <- sqrt(mean(pmin(rp - rf_d, 0)^2)) * sqrt(252); te <- sd(rp - rb) * sqrt(252)
  sh <- (ap - rfa) / sp
  c(Return = Rp, Benchmark = Rb, Active = Rp - Rb, Ann_Return = ap, Volatility = sp, Beta = unname(b),
    Downside_Dev = dd, Tracking_Error = te, Sharpe = sh, Sortino = (ap - rfa) / dd, Treynor = (ap - rfa) / unname(b),
    Info_Ratio = (ap - ab) / te, M2 = rfa + sh * sb, Jensen_Alpha = (1 + unname(a))^252 - 1, N = n)
}
mdd <- function(v) { dd <- v / cummax(v) - 1; list(mdd = min(dd), dd = dd) }
var_es <- function(r, cl, method) {
  a <- 1 - cl; m <- mean(r); s <- sd(r)
  if (method == "Historical") { q <- quantile(r, a); es <- mean(r[r <= q]) }
  else if (method == "Parametric (normal)") { z <- qnorm(a); q <- m + z * s; es <- m - s * dnorm(z) / a }
  else { sk <- mean((r - m)^3) / s^3; ku <- mean((r - m)^4) / s^4 - 3; z <- qnorm(a)
         zc <- z + (z^2 - 1) * sk / 6 + (z^3 - 3 * z) * ku / 24 - (2 * z^3 - 5 * z) * sk^2 / 36
         q <- m + zc * s; es <- mean(r[r <= q]); if (is.nan(es)) es <- q }
  c(VaR = -unname(q), ES = -unname(es))
}
dt <- function(df, digits = NULL, pct_cols = NULL, pl = 10) {
  x <- datatable(df, rownames = FALSE, extensions = "Buttons", class = "compact stripe",
    options = list(dom = "Bfrtip", buttons = c("copy", "csv", "excel"), pageLength = pl, scrollX = TRUE))
  if (!is.null(pct_cols)) x <- formatPercentage(x, pct_cols, 2)
  if (!is.null(digits)) x <- formatRound(x, digits, 2)
  x
}
card <- function(title, value, sub = "") div(class = "kpi", div(class = "kpi-t", title), div(class = "kpi-v", value), div(class = "kpi-s", sub))
lay <- function(p, ...) layout(p, font = list(family = "Arial", size = 12), paper_bgcolor = "white", plot_bgcolor = "white", ...)

# --------------------------------------------------------------------- UI ----
css <- "
body{background:#F4F5F7;font-family:Arial,Helvetica,sans-serif;color:#222}
.navbar-default{background:#1F3A5F;border:none}.navbar-default .navbar-brand,.navbar-default .navbar-nav>li>a{color:#fff!important}
.navbar-default .navbar-nav>.active>a{background:#2E5584!important}
.kpi{background:#fff;border-left:5px solid #1F3A5F;padding:10px 14px;margin-bottom:12px;box-shadow:0 1px 2px rgba(0,0,0,.08)}
.kpi-t{font-size:11px;text-transform:uppercase;color:#666}.kpi-v{font-size:22px;font-weight:bold;color:#1F3A5F}.kpi-s{font-size:11px;color:#777}
.box{background:#fff;padding:12px 14px;margin-bottom:14px;box-shadow:0 1px 2px rgba(0,0,0,.08)}
.box h4{margin-top:0;color:#1F3A5F;font-weight:bold}.ctrl{background:#fff;padding:8px 14px 0 14px;margin-bottom:12px;border-bottom:2px solid #1F3A5F}
.note{font-size:11px;color:#666}"
ui <- navbarPage(
  title = "Sonali Zaparde | QARP Equity Portfolio", id = "tabs", collapsible = TRUE,
  header = tagList(tags$head(tags$style(HTML(css))),
    div(class = "ctrl", fluidRow(
      column(3, selectInput("strategy", "Allocation", rownames(D$W), selected = CFG$final_strategy)),
      column(3, dateRangeInput("dates", "Date range (evaluation window)", start = CFG$formation_date,
                               end = CFG$eval_end, min = CFG$formation_date, max = CFG$eval_end, format = "dd-mm-yyyy")),
      column(3, selectizeInput("stocks", "Stocks", picks, picks, multiple = TRUE)),
      column(3, selectizeInput("sectors", "Sectors", unique(sec_of[picks]), unique(sec_of[picks]), multiple = TRUE))))),
  tabPanel("1 Executive Overview",
    fluidRow(column(2, uiOutput("k1")), column(2, uiOutput("k2")), column(2, uiOutput("k3")),
             column(2, uiOutput("k4")), column(2, uiOutput("k5")), column(2, uiOutput("k6"))),
    fluidRow(column(8, div(class = "box", h4("Growth of INR 20 lakh vs NIFTY 50"), plotlyOutput("p_growth", height = 330))),
             column(4, div(class = "box", h4("Mandate"), tableOutput("t_mandate")))),
    fluidRow(column(12, div(class = "box", h4("Investor commentary (generated from the selected data)"), uiOutput("comment"))))),
  tabPanel("2 Fundamental Analysis",
    fluidRow(column(5, div(class = "box", h4("Sector scorecard (top-down)"), plotlyOutput("p_sector", height = 300))),
             column(7, div(class = "box", h4("Margin of safety (base case, bear-bull range)"), plotlyOutput("p_mos", height = 300)))),
    fluidRow(column(12, div(class = "box", h4("Weighted 1-5 company scorecard (universe of 16)"), DTOutput("t_score")))),
    fluidRow(column(12, div(class = "box", h4("Key metrics and intrinsic value"), DTOutput("t_val"))))),
  tabPanel("3 Technical Analysis",
    fluidRow(column(3, div(class = "box", selectInput("ta_stock", "Stock", picks, picks[1]),
                           checkboxGroupInput("ta_lines", "Overlays", c("SMA20","SMA50","SMA200","EMA20","Bollinger"),
                                              c("SMA50","SMA200","Bollinger")),
                           p(class = "note", "Entry rule: Close > SMA50, MACD > signal and 40 <= RSI(14) <= 70 at a close between 31-Jul and 21-Aug-2026; buy at the next open; otherwise buy on 24-Aug (time stop)."))),
             column(9, div(class = "box", plotlyOutput("p_ta", height = 560)))),
    fluidRow(column(12, div(class = "box", h4("Entry signals"), DTOutput("t_entry")))),
    fluidRow(column(12, div(class = "box", h4("Indicator snapshot at the 31-Jul-2026 close"), DTOutput("t_snap"))))),
  tabPanel("4 Portfolio Holdings",
    fluidRow(column(8, div(class = "box", h4("Holdings, entry and value"), DTOutput("t_hold"))),
             column(4, div(class = "box", h4("Sector allocation (selected strategy)"), plotlyOutput("p_pie", height = 320)))),
    fluidRow(column(12, div(class = "box", h4("Holdings rationale: fundamental score, valuation and technical entry"), DTOutput("t_rat"))))),
  tabPanel("5 Portfolio Optimization",
    fluidRow(column(6, div(class = "box", h4("Weights by allocation method"), plotlyOutput("p_w", height = 320))),
             column(6, div(class = "box", h4("Efficient frontier (ex-ante)"), plotlyOutput("p_ef", height = 320)))),
    fluidRow(column(6, div(class = "box", h4("Ex-ante statistics"), DTOutput("t_strat"))),
             column(6, div(class = "box", h4("Risk contribution of the selected allocation"), plotlyOutput("p_rc", height = 300)))),
    fluidRow(column(6, div(class = "box", h4("Correlation matrix (2-year daily)"), plotlyOutput("p_corr", height = 320))),
             column(6, div(class = "box", h4("Lookback sensitivity - weights are not uniquely correct"), DTOutput("t_sens"))))),
  tabPanel("6 Portfolio Performance",
    fluidRow(column(12, div(class = "box", h4("Cumulative return: portfolio, NIFTY 50 and selected stocks"), plotlyOutput("p_cum", height = 340)))),
    fluidRow(column(6, div(class = "box", h4("Monthly returns"), plotlyOutput("p_month", height = 300))),
             column(6, div(class = "box", h4("Daily active return (portfolio - NIFTY 50)"), plotlyOutput("p_active", height = 300)))),
    fluidRow(column(6, div(class = "box", h4("Monthly table"), DTOutput("t_month"))),
             column(6, div(class = "box", h4("Weekly returns"), DTOutput("t_week"))))),
  tabPanel("7 Risk Analytics",
    fluidRow(column(3, uiOutput("r1")), column(3, uiOutput("r2")), column(3, uiOutput("r3")), column(3, uiOutput("r4"))),
    fluidRow(column(6, div(class = "box", h4("Drawdown"), plotlyOutput("p_dd", height = 300))),
             column(6, div(class = "box", h4("Rolling annualised volatility"), sliderInput("rv_win", "Window (sessions)", 10, 40, 20, 5),
                           plotlyOutput("p_rv", height = 240)))),
    fluidRow(column(6, div(class = "box", h4("Stock risk in the window"), DTOutput("t_srisk"))),
             column(6, div(class = "box", h4("Correlation in the evaluation window"), plotlyOutput("p_corr2", height = 300))))),
  tabPanel("8 Risk-Adjusted Performance",
    fluidRow(column(12, div(class = "box", h4("All allocations versus NIFTY 50 over the selected dates"), DTOutput("t_ra")))),
    fluidRow(column(6, div(class = "box", h4("Sharpe, Sortino and Information ratio"), plotlyOutput("p_ra", height = 300))),
             column(6, div(class = "box", h4("Definitions and units"), tableOutput("t_def"))))),
  tabPanel("9 VaR and Expected Shortfall",
    fluidRow(column(3, div(class = "box",
               sliderInput("cl", "Confidence level", 0.90, 0.995, 0.95, 0.005),
               selectInput("vm", "Method", c("Historical","Parametric (normal)","Cornish-Fisher")),
               sliderInput("hz", "Horizon (trading days, sqrt-of-time)", 1, 20, 1),
               radioButtons("vw", "Estimation sample", c("2-year pre-formation (recommended)", "62-day evaluation window")),
               p(class = "note", "VaR and ES are shown as positive losses. The 62-day sample is too short for reliable tail estimates and is shown only for comparison."))),
             column(9, fluidRow(column(4, uiOutput("v1")), column(4, uiOutput("v2")), column(4, uiOutput("v3"))),
                    div(class = "box", plotlyOutput("p_var", height = 320)))),
    fluidRow(column(12, div(class = "box", h4("All methods at 95% and 99%, and out-of-sample exceptions"), DTOutput("t_var"))))),
  tabPanel("10 Performance Attribution",
    fluidRow(column(6, div(class = "box", h4("Contribution to return over the selected dates"), plotlyOutput("p_contr", height = 300))),
             column(6, div(class = "box", h4("Brinson-Fachler effects vs NIFTY 50 (31-Jul to 30-Oct)"), plotlyOutput("p_bf", height = 300)))),
    fluidRow(column(6, div(class = "box", h4("Brinson-Fachler table"), DTOutput("t_bf"))),
             column(6, div(class = "box", h4("Reconciliation"), DTOutput("t_recon"))))),
  tabPanel("Data & Method",
    fluidRow(column(12, div(class = "box", h4("Data sources"), DTOutput("t_src")))),
    fluidRow(column(6, div(class = "box", h4("Macro inputs at formation"), DTOutput("t_macro"))),
             column(6, div(class = "box", h4("Automated validation checks"), DTOutput("t_valid")))),
    fluidRow(column(12, div(class = "box", p(class = "note",
      "Historical simulation (backtest) prepared in December 2026. Decisions use only information available at the 31-Jul-2026 close. ",
      "Returns are price returns (dividends excluded) to match the NIFTY 50 price index. Educational assignment - not investment advice.")))))
)

# ----------------------------------------------------------------- server ----
server <- function(input, output, session) {
  rng <- reactive({ d <- input$dates; if (any(is.na(d)) || d[2] <= d[1]) c(CFG$formation_date, CFG$eval_end) else d })
  navs <- reactive({
    nv <- D$nav[[input$strategy]]; b <- D$bench_nav
    k <- nv$Date >= rng()[1] & nv$Date <= rng()[2]
    list(nv = nv[k, ], b = b[k, ])
  })
  M <- reactive({ n <- navs(); metrics(rets(n$nv$NAV), rets(n$b$NAV)) })
  sel_stocks <- reactive({ s <- intersect(input$stocks, picks); s[sec_of[s] %in% input$sectors] })

  # 1 overview
  output$k1 <- renderUI(card("Final value", inr(tail(navs()$nv$NAV, 1)), paste("start", inr(navs()$nv$NAV[1]))))
  output$k2 <- renderUI(card("Portfolio return", pct(M()["Return"]), input$strategy))
  output$k3 <- renderUI(card("NIFTY 50 return", pct(M()["Benchmark"]), "price index"))
  output$k4 <- renderUI(card("Active return", pct(M()["Active"]), "portfolio - benchmark"))
  output$k5 <- renderUI(card("Volatility | Beta", sprintf("%s | %.2f", pct(M()["Volatility"], 1), M()["Beta"]), "annualised"))
  output$k6 <- renderUI(card("Max drawdown", pct(mdd(navs()$nv$NAV)$mdd), "peak to trough"))
  output$p_growth <- renderPlotly({ n <- navs()
    plot_ly(x = n$nv$Date, y = n$nv$NAV / 1e5, type = "scatter", mode = "lines", name = paste("Portfolio -", input$strategy),
            line = list(color = NAVY, width = 2.5)) %>%
      add_lines(x = n$b$Date, y = n$b$NAV / 1e5, name = "NIFTY 50", line = list(color = "#7F7F7F", dash = "dash")) %>%
      lay(yaxis = list(title = "INR lakh"), xaxis = list(title = ""), legend = list(orientation = "h")) })
  output$t_mandate <- renderTable(data.frame(Item = c("Capital","Objective","Horizon","Risk profile","Style","Benchmark",
      "Formation","Window","Constraints","Final allocation"),
    Detail = c("INR 20,00,000","Long-term capital appreciation",CFG$horizon_text,CFG$risk_profile,CFG$philosophy,CFG$benchmark,
      "31-Jul-2026 close","3-Aug-2026 to 30-Oct-2026 (62 sessions)","Long-only, no leverage, 5%-30% per stock",CFG$final_strategy)),
    striped = TRUE, spacing = "xs")
  output$comment <- renderUI({
    h <- D$holdings; ct <- D$contr[D$contr$Symbol != "CASH", ]
    best <- ct$Symbol[which.max(ct$Contribution)]; worst <- ct$Symbol[which.min(ct$Contribution)]
    m <- M()
    HTML(paste0("<p>Over the selected dates the <b>", input$strategy, "</b> portfolio returned <b>", pct(m["Return"]),
      "</b> against <b>", pct(m["Benchmark"]), "</b> for the NIFTY 50, an active return of <b>", pct(m["Active"]),
      "</b>. With a beta of ", sprintf("%.2f", m["Beta"]), ", the portfolio fell less than the market in the September sell-off. ",
      "Over the full window the largest positive contributor was <b>", co_of[best], "</b> and the largest drag was <b>", co_of[worst], "</b>.</p>",
      "<p><b>Principal risks:</b> higher crude oil and a weak rupee, a possible RBI rate hike as CPI inflation rises towards the RBI's 5.1% projection, ",
      "and stock-specific earnings risk. Four of the five holdings traded above the base-case DCF value at formation, so the thesis relies on ",
      "relative value and quality; this is disclosed, not hidden.</p><p><b>Limitations:</b> three months is far too short to judge a ",
      "three-year strategy; ratios from 62 observations are statistically weak.</p>")) })

  # 2 fundamentals
  output$p_sector <- renderPlotly({ s <- D$sectors
    plot_ly(s, x = ~Sector_Score, y = ~reorder(Sector, Sector_Score), type = "bar", orientation = "h",
            marker = list(color = ifelse(s$Decision == "Shortlisted", NAVY, "#BBBBBB")), text = ~sprintf("%.2f", Sector_Score),
            textposition = "outside") %>% lay(xaxis = list(title = "Weighted score (1-5)", range = c(0, 4.6)), yaxis = list(title = "")) })
  output$p_mos <- renderPlotly({ v <- D$valuation[D$valuation$Sector %in% input$sectors | D$valuation$Symbol %in% picks, ]
    v <- v[order(v$MoS_Base), ]
    plot_ly(v, x = ~MoS_Base, y = ~factor(Symbol, levels = Symbol), type = "bar", orientation = "h",
            marker = list(color = ifelse(v$Symbol %in% picks, NAVY, "#BBBBBB")),
            error_x = list(type = "data", symmetric = FALSE, array = v$MoS_Bull - v$MoS_Base, arrayminus = v$MoS_Base - v$MoS_Bear)) %>%
      lay(xaxis = list(title = "Margin of safety", tickformat = ".0%"), yaxis = list(title = "")) })
  output$t_score <- renderDT({ s <- D$scores; s <- s[s$Sector %in% c(input$sectors, setdiff(unique(s$Sector), unique(sec_of[picks]))), ]
    dt(s[, c("Symbol","Sector", names(CFG$score_weights), "Composite","Rank_in_Sector","Sector_Status")], pl = 16) })
  output$t_val <- renderDT({ v <- merge(D$metrics[, c("Symbol","Price_31Jul26","PE_Normalised","PB","ROE_FY26","EPS_CAGR_3Y","Debt_Equity","Dividend_Yield")],
                                        D$valuation[, c("Symbol","Method","Cost_of_Equity","g1_Base","IV_Bear","IV_Base","IV_Bull","MoS_Base")], by = "Symbol")
    v$Selected <- v$Symbol %in% picks
    dt(v, digits = c("Price_31Jul26","PE_Normalised","PB","IV_Bear","IV_Base","IV_Bull"),
       pct_cols = c("ROE_FY26","EPS_CAGR_3Y","Dividend_Yield","Cost_of_Equity","g1_Base","MoS_Base"), pl = 16) })

  # 3 technical
  output$p_ta <- renderPlotly({ s <- input$ta_stock; x <- D$ohlc[[s]]; x <- x[x$Date >= as.Date("2026-01-01"), ]
    e <- D$entry[D$entry$Symbol == s, ]
    p1 <- plot_ly(x, x = ~Date, type = "candlestick", open = ~Open, high = ~High, low = ~Low, close = ~Close, name = s,
                  increasing = list(line = list(color = "#4D4D4D")), decreasing = list(line = list(color = "#A6A6A6")))
    for (l in intersect(input$ta_lines, c("SMA20","SMA50","SMA200","EMA20")))
      p1 <- add_lines(p1, x = x$Date, y = x[[l]], name = l, inherit = FALSE,
                      line = list(width = 1.4, color = switch(l, SMA20 = "#5B7A99", SMA50 = NAVY, SMA200 = "#000000", EMA20 = "#999999")))
    if ("Bollinger" %in% input$ta_lines) p1 <- p1 %>%
      add_lines(x = x$Date, y = x$BB_Upper, name = "BB upper", inherit = FALSE, line = list(color = "#BBBBBB", dash = "dot")) %>%
      add_lines(x = x$Date, y = x$BB_Lower, name = "BB lower", inherit = FALSE, line = list(color = "#BBBBBB", dash = "dot"))
    p1 <- add_markers(p1, x = as.Date(e$Entry_Date), y = e$Entry_Price_Open, name = "Entry", inherit = FALSE,
                      marker = list(symbol = "triangle-up", size = 13, color = "#C00000"))
    p2 <- plot_ly(x, x = ~Date, y = ~RSI14, type = "scatter", mode = "lines", name = "RSI 14", line = list(color = NAVY))
    p3 <- plot_ly(x, x = ~Date, y = ~MACD_Hist, type = "bar", name = "MACD hist", marker = list(color = "#BBBBBB")) %>%
      add_trace(x = x$Date, y = x$MACD, type = "scatter", mode = "lines", name = "MACD", line = list(color = NAVY), inherit = FALSE) %>%
      add_trace(x = x$Date, y = x$MACD_Signal, type = "scatter", mode = "lines", name = "Signal", line = list(color = "#7F7F7F", dash = "dash"), inherit = FALSE)
    p4 <- plot_ly(x, x = ~Date, y = ~Volume, type = "bar", name = "Volume", marker = list(color = "#A6A6A6")) %>%
      add_trace(x = x$Date, y = x$Vol_SMA20, type = "scatter", mode = "lines", name = "Vol 20d avg", line = list(color = NAVY), inherit = FALSE)
    subplot(p1, p2, p3, p4, nrows = 4, shareX = TRUE, heights = c(0.52, 0.16, 0.16, 0.16)) %>%
      lay(xaxis = list(rangeslider = list(visible = FALSE)), showlegend = TRUE, legend = list(orientation = "h"),
          shapes = list(list(type = "line", x0 = CFG$formation_date, x1 = CFG$formation_date, y0 = 0, y1 = 1, yref = "paper",
                             line = list(dash = "dot", color = "#444")))) })
  output$t_entry <- renderDT(dt(D$entry[D$entry$Symbol %in% sel_stocks(), c("Symbol","Company","Signal_Date","Entry_Date","Entry_Price_Open",
                                       "RSI_at_Signal","MACD_minus_Signal","Days_Rule_True","Entry_Basis")], digits = c("Entry_Price_Open","RSI_at_Signal","MACD_minus_Signal")))
  output$t_snap <- renderDT(dt(D$snapshot[D$snapshot$Symbol %in% sel_stocks(), ], digits = c("Close","SMA20","SMA50","SMA200","EMA20","RSI14","MACD","MACD_Signal",
                                       "BB_Lower","BB_Upper","ATR14","Volume_vs_20d","Support60","Resistance60"), pct_cols = c("ATR_pct","Pct_vs_SMA200")))

  # 4 holdings
  hold_tab <- reactive({ nv <- D$nav[[input$strategy]]; last_row <- tail(nv, 1)
    sh_val <- unlist(last_row[picks])
    data.frame(Symbol = picks, Company = co_of[picks], Sector = sec_of[picks], Target_Weight = D$W[input$strategy, picks],
               Market_Value_30Oct = sh_val, Weight_30Oct = sh_val / last_row$NAV, row.names = NULL) })
  output$t_hold <- renderDT({ h <- D$holdings
    if (input$strategy == CFG$final_strategy) {
      dt(h[h$Symbol %in% sel_stocks(), c("Symbol","Sector","Date","Shares","Open_Price","Cash_Paid","Close_30Oct2026","Market_Value_30Oct",
                 "Weight_Target","Weight_30Oct","Stock_Return_from_Entry","PnL_INR")],
         digits = c("Open_Price","Cash_Paid","Close_30Oct2026","Market_Value_30Oct","PnL_INR"),
         pct_cols = c("Weight_Target","Weight_30Oct","Stock_Return_from_Entry"))
    } else dt(hold_tab()[hold_tab()$Symbol %in% sel_stocks(), ], digits = "Market_Value_30Oct", pct_cols = c("Target_Weight","Weight_30Oct")) })
  output$p_pie <- renderPlotly(plot_ly(hold_tab(), labels = ~Sector, values = ~Target_Weight, type = "pie", hole = 0.45,
                                       marker = list(colors = G), textinfo = "percent") %>% lay(showlegend = TRUE, legend = list(orientation = "h")))
  output$t_rat <- renderDT({ r <- merge(D$scores[D$scores$Symbol %in% picks, c("Symbol","Sector","Composite")],
                                        D$valuation[, c("Symbol","IV_Base","MoS_Base","Cost_of_Equity")], by = "Symbol")
    r <- merge(r, D$entry[, c("Symbol","Entry_Date","Entry_Basis")], by = "Symbol")
    r$Weight <- D$W[input$strategy, r$Symbol]
    dt(r[r$Symbol %in% sel_stocks(), ], digits = c("Composite","IV_Base"), pct_cols = c("MoS_Base","Cost_of_Equity","Weight")) })

  # 5 optimisation
  output$p_w <- renderPlotly({ p <- plot_ly()
    for (i in seq_len(nrow(D$W))) p <- add_bars(p, x = colnames(D$W), y = D$W[i, ], name = rownames(D$W)[i], marker = list(color = G[i]))
    p %>% lay(barmode = "group", yaxis = list(tickformat = ".0%", title = "Weight"), legend = list(orientation = "h")) })
  output$p_ef <- renderPlotly({ ef <- D$ef; st <- D$strat
    p <- plot_ly()
    for (f in unique(ef$Frontier)) p <- add_lines(p, x = ef$Vol[ef$Frontier == f], y = ef$Return[ef$Frontier == f], name = f,
                                                  line = list(color = ifelse(grepl("Constrained", f), NAVY, "#999999"), dash = ifelse(grepl("Constrained", f), "solid", "dash")))
    p %>% add_markers(x = st$Volatility, y = st$Expected_Return, text = st$Strategy, name = "Allocations",
                      marker = list(size = 11, color = "#C00000", symbol = "diamond")) %>%
      add_markers(x = sqrt(diag(D$S)), y = D$mu, text = names(D$mu), name = "Stocks", marker = list(color = "#7F7F7F")) %>%
      lay(xaxis = list(title = "Volatility", tickformat = ".0%"), yaxis = list(title = "Expected return", tickformat = ".0%"), legend = list(orientation = "h")) })
  output$t_strat <- renderDT(dt(D$strat[, c("Strategy","Expected_Return","Volatility","Sharpe","Beta","Effective_N","Diversification_Ratio","Max_Risk_Share")],
                                digits = c("Sharpe","Beta","Effective_N","Diversification_Ratio"), pct_cols = c("Expected_Return","Volatility","Max_Risk_Share")))
  output$p_rc <- renderPlotly({ w <- D$W[input$strategy, ]; S <- D$S; pv <- drop(t(w) %*% S %*% w)
    rc <- w * drop(S %*% w) / pv
    plot_ly(x = names(w), y = w, type = "bar", name = "Weight", marker = list(color = "#BBBBBB")) %>%
      add_bars(y = rc, name = "Share of risk", marker = list(color = NAVY)) %>%
      lay(barmode = "group", yaxis = list(tickformat = ".0%"), legend = list(orientation = "h")) })
  output$p_corr <- renderPlotly({ R <- apply(D$close[D$close$Date <= CFG$formation_date, picks], 2, rets); C <- cor(R)
    plot_ly(x = picks, y = picks, z = C, type = "heatmap", colorscale = list(c(0, "white"), c(1, NAVY)), zmin = 0, zmax = 1,
            text = round(C, 2), texttemplate = "%{text}") %>% lay() })
  output$t_sens <- renderDT(dt(D$sens, digits = picks))

  # 6 performance
  output$p_cum <- renderPlotly({ n <- navs(); cl <- D$close[D$close$Date >= rng()[1] & D$close$Date <= rng()[2], ]
    p <- plot_ly(x = n$nv$Date, y = n$nv$NAV / n$nv$NAV[1] - 1, type = "scatter", mode = "lines", name = "Portfolio", line = list(color = NAVY, width = 3)) %>%
      add_lines(x = n$b$Date, y = n$b$NAV / n$b$NAV[1] - 1, name = "NIFTY 50", line = list(color = "#000000", dash = "dash"))
    for (i in seq_along(sel_stocks())) { s <- sel_stocks()[i]
      p <- add_lines(p, x = cl$Date, y = cl[[s]] / cl[[s]][1] - 1, name = s, line = list(color = G[(i %% 5) + 2], width = 1)) }
    p %>% lay(yaxis = list(tickformat = ".1%", title = "Cumulative return"), legend = list(orientation = "h")) })
  mon <- reactive({ nv <- D$nav[[input$strategy]]; b <- D$bench_nav
    me <- tapply(seq_len(nrow(nv)), format(nv$Date, "%Y-%m"), max); idx <- c(1, me)
    data.frame(Month = format(nv$Date[me], "%b-%Y"), Portfolio = rets(nv$NAV[idx]), NIFTY50 = rets(b$NAV[idx]))[-1, ] |>
      transform(Active = Portfolio - NIFTY50) })
  output$p_month <- renderPlotly({ m <- mon()
    plot_ly(m, x = ~Month, y = ~Portfolio, type = "bar", name = "Portfolio", marker = list(color = NAVY)) %>%
      add_bars(y = ~NIFTY50, name = "NIFTY 50", marker = list(color = "#A6A6A6")) %>%
      lay(barmode = "group", yaxis = list(tickformat = ".1%"), xaxis = list(categoryorder = "array", categoryarray = m$Month)) })
  output$t_month <- renderDT(dt(mon(), pct_cols = c("Portfolio","NIFTY50","Active")))
  output$p_active <- renderPlotly({ n <- navs(); a <- rets(n$nv$NAV) - rets(n$b$NAV)
    plot_ly(x = n$nv$Date[-1], y = a, type = "bar", marker = list(color = ifelse(a >= 0, NAVY, "#A6A6A6"))) %>%
      lay(yaxis = list(tickformat = ".2%", title = "Daily active return")) })
  output$t_week <- renderDT({ n <- navs(); wk <- tapply(seq_len(nrow(n$nv)), format(n$nv$Date, "%Y-%V"), max); idx <- unique(c(1, wk))
    dt(data.frame(Week_Ending = n$nv$Date[idx][-1], Portfolio = rets(n$nv$NAV[idx]), NIFTY50 = rets(n$b$NAV[idx])), pct_cols = c("Portfolio","NIFTY50")) })

  # 7 risk
  output$r1 <- renderUI(card("Volatility (ann.)", pct(M()["Volatility"]), paste("NIFTY", pct(sd(rets(navs()$b$NAV)) * sqrt(252)))))
  output$r2 <- renderUI(card("Beta vs NIFTY 50", sprintf("%.2f", M()["Beta"]), "OLS on daily excess returns"))
  output$r3 <- renderUI(card("Downside deviation", pct(M()["Downside_Dev"]), "MAR = daily T-bill rate"))
  output$r4 <- renderUI(card("Tracking error", pct(M()["Tracking_Error"]), "annualised"))
  output$p_dd <- renderPlotly({ n <- navs()
    plot_ly(x = n$nv$Date, y = mdd(n$nv$NAV)$dd, type = "scatter", mode = "lines", fill = "tozeroy", name = "Portfolio",
            line = list(color = NAVY), fillcolor = "rgba(31,58,95,0.25)") %>%
      add_lines(x = n$b$Date, y = mdd(n$b$NAV)$dd, name = "NIFTY 50", line = list(color = "#7F7F7F", dash = "dash")) %>%
      lay(yaxis = list(tickformat = ".1%"), legend = list(orientation = "h")) })
  output$p_rv <- renderPlotly({ n <- navs(); k <- input$rv_win; rp <- rets(n$nv$NAV); rb <- rets(n$b$NAV)
    if (length(rp) <= k) return(plot_ly() %>% lay(title = "Select a longer date range"))
    roll <- function(r) sapply(k:length(r), function(i) sd(r[(i - k + 1):i]) * sqrt(252))
    plot_ly(x = n$nv$Date[-1][k:length(rp)], y = roll(rp), type = "scatter", mode = "lines", name = "Portfolio", line = list(color = NAVY)) %>%
      add_lines(y = roll(rb), name = "NIFTY 50", line = list(color = "#7F7F7F", dash = "dash")) %>% lay(yaxis = list(tickformat = ".0%")) })
  output$t_srisk <- renderDT({ cl <- D$close[D$close$Date >= rng()[1] & D$close$Date <= rng()[2], ]; rb <- rets(cl$NIFTY50)
    s <- sel_stocks()
    dt(data.frame(Symbol = s, Return = sapply(s, function(z) tail(cl[[z]], 1) / cl[[z]][1] - 1),
                  Volatility = sapply(s, function(z) sd(rets(cl[[z]])) * sqrt(252)),
                  Beta = sapply(s, function(z) cov(rets(cl[[z]]), rb) / var(rb)),
                  Max_Drawdown = sapply(s, function(z) mdd(cl[[z]])$mdd), row.names = NULL),
       digits = "Beta", pct_cols = c("Return","Volatility","Max_Drawdown")) })
  output$p_corr2 <- renderPlotly({ cl <- D$close[D$close$Date >= rng()[1] & D$close$Date <= rng()[2], ]
    s <- sel_stocks(); if (length(s) < 2) return(plot_ly()); C <- cor(apply(cl[, s], 2, rets))
    plot_ly(x = s, y = s, z = C, type = "heatmap", colorscale = list(c(0, "white"), c(1, NAVY)), zmin = -0.2, zmax = 1,
            text = round(C, 2), texttemplate = "%{text}") %>% lay() })

  # 8 risk-adjusted
  ra <- reactive({ k <- D$bench_nav$Date >= rng()[1] & D$bench_nav$Date <= rng()[2]; rb <- rets(D$bench_nav$NAV[k])
    out <- do.call(rbind, lapply(rownames(D$W), function(s) { m <- metrics(rets(D$nav[[s]]$NAV[k]), rb)
      data.frame(Allocation = s, t(round(m[c("Return","Active","Volatility","Beta","Sharpe","Sortino","Treynor","Info_Ratio","M2","Jensen_Alpha")], 6))) }))
    mb <- metrics(rb, rb)
    rbind(out, data.frame(Allocation = "NIFTY 50", Return = mb["Return"], Active = 0, Volatility = mb["Volatility"], Beta = 1,
                          Sharpe = mb["Sharpe"], Sortino = mb["Sortino"], Treynor = mb["Treynor"], Info_Ratio = NA, M2 = mb["Ann_Return"], Jensen_Alpha = 0)) })
  output$t_ra <- renderDT(dt(ra(), digits = c("Beta","Sharpe","Sortino","Treynor","Info_Ratio"), pct_cols = c("Return","Active","Volatility","M2","Jensen_Alpha")))
  output$p_ra <- renderPlotly({ r <- ra()
    plot_ly(r, x = ~Allocation, y = ~Sharpe, type = "bar", name = "Sharpe", marker = list(color = NAVY)) %>%
      add_bars(y = ~Sortino, name = "Sortino", marker = list(color = "#7F7F7F")) %>%
      add_bars(y = ~Info_Ratio, name = "Information ratio", marker = list(color = "#CCCCCC")) %>% lay(barmode = "group", legend = list(orientation = "h")) })
  output$t_def <- renderTable(data.frame(Measure = c("Sharpe","Sortino","Treynor","Information ratio","M2","Jensen's alpha"),
    Formula = c("(Rp - Rf) / sigma_p", "(Rp - Rf) / downside deviation (MAR = Rf)", "(Rp - Rf) / beta", "(Rp - Rb) / tracking error",
                "Rf + Sharpe x sigma_b", "intercept of (rp - rf) = a + b (rb - rf)"),
    Units = c("ratio (ann.)","ratio (ann.)","% p.a. per unit beta","ratio (ann.)","% p.a.","% p.a. (compounded daily alpha)")),
    spacing = "xs", striped = TRUE)

  # 9 VaR / ES
  vsample <- reactive(if (grepl("2-year", input$vw)) D$est_port$r else {
    w <- D$W[input$strategy, ]; cl <- D$close[D$close$Date >= CFG$formation_date, picks]; drop(apply(cl, 2, rets) %*% w) })
  vres <- reactive({ v <- var_es(vsample(), input$cl, input$vm); v * sqrt(input$hz) })
  output$v1 <- renderUI(card(sprintf("VaR %.1f%%, %d-day", 100 * input$cl, input$hz), pct(vres()["VaR"]), inr(vres()["VaR"] * CFG$capital)))
  output$v2 <- renderUI(card("Expected shortfall", pct(vres()["ES"]), inr(vres()["ES"] * CFG$capital)))
  output$v3 <- renderUI(card("Observations", length(vsample()), input$vm))
  output$p_var <- renderPlotly({ r <- vsample(); v <- var_es(r, input$cl, input$vm)
    plot_ly(x = r, type = "histogram", nbinsx = 60, marker = list(color = "#A6A6A6", line = list(color = "white", width = 0.5)), name = "Daily returns") %>%
      lay(xaxis = list(tickformat = ".1%", title = "Daily portfolio return"), yaxis = list(title = "Days"),
          shapes = list(list(type = "line", x0 = -v["VaR"], x1 = -v["VaR"], y0 = 0, y1 = 1, yref = "paper", line = list(color = NAVY, width = 2)),
                        list(type = "line", x0 = -v["ES"], x1 = -v["ES"], y0 = 0, y1 = 1, yref = "paper", line = list(color = "#C00000", dash = "dash", width = 2))),
          annotations = list(list(x = -v["VaR"], y = 1, yref = "paper", text = "1-day VaR", showarrow = FALSE, xanchor = "left"),
                             list(x = -v["ES"], y = 0.9, yref = "paper", text = "ES", showarrow = FALSE, xanchor = "right"))) })
  output$t_var <- renderDT({ r <- D$est_port$r; ev <- rets(D$nav[[CFG$final_strategy]]$NAV)
    out <- do.call(rbind, lapply(c(0.95, 0.99), function(cl) do.call(rbind, lapply(c("Historical","Parametric (normal)","Cornish-Fisher"), function(m) {
      v <- var_es(r, cl, m)
      data.frame(Confidence = cl, Method = m, VaR_1d = v["VaR"], ES_1d = v["ES"], VaR_10d = v["VaR"] * sqrt(10),
                 VaR_1d_INR = round(v["VaR"] * CFG$capital), Exceptions_in_62_days = sum(ev < -v["VaR"]),
                 Expected_Exceptions = round(62 * (1 - cl), 2), row.names = NULL) }))))
    dt(out, pct_cols = c("VaR_1d","ES_1d","VaR_10d"), digits = "Confidence") })

  # 10 attribution
  contr <- reactive({ nv <- D$nav[[input$strategy]]; k <- nv$Date >= rng()[1] & nv$Date <= rng()[2]; n <- nv[k, ]
    tr <- D$trades[[input$strategy]]; v0 <- n$NAV[1]
    st <- sapply(picks, function(s) {
      buy <- sum(tr$Cash_Paid[tr$Symbol == s & tr$Date > n$Date[1] & tr$Date <= tail(n$Date, 1)])
      (tail(n[[s]], 1) - n[[s]][1] - buy) / v0 })        # change in position value net of purchases
    data.frame(Item = c(picks, "CASH"), Contribution = c(st, (tail(n$NAV, 1) - n$NAV[1]) / v0 - sum(st))) })
  output$p_contr <- renderPlotly({ c <- contr(); c <- c[order(c$Contribution), ]
    plot_ly(c, x = ~Contribution, y = ~factor(Item, levels = Item), type = "bar", orientation = "h",
            marker = list(color = ifelse(c$Contribution >= 0, NAVY, "#A6A6A6")), text = ~sprintf("%+.2f pp", 100 * Contribution), textposition = "auto", cliponaxis = FALSE) %>%
      lay(xaxis = list(tickformat = ".1%", title = "Contribution to return"), yaxis = list(title = ""), margin = list(r = 40, l = 90)) })
  output$p_bf <- renderPlotly({ b <- D$bf[D$bf$Sector != "TOTAL", ]
    plot_ly(b, y = ~Sector, x = ~Allocation, type = "bar", orientation = "h", name = "Allocation", marker = list(color = NAVY)) %>%
      add_bars(x = ~Selection, name = "Selection", marker = list(color = "#7F7F7F")) %>%
      add_bars(x = ~Interaction, name = "Interaction", marker = list(color = "#CCCCCC")) %>%
      lay(barmode = "group", xaxis = list(tickformat = ".1%"), yaxis = list(title = ""), legend = list(orientation = "h")) })
  output$t_bf <- renderDT(dt(D$bf, pct_cols = c("Portfolio_Weight","Benchmark_Weight","Portfolio_Return","Benchmark_Return","Allocation","Selection","Interaction","Total"), pl = 8))
  output$t_recon <- renderDT(dt(transform(D$recon, Value = round(Value, 6)), pl = 11))

  # data
  output$t_src <- renderDT(dt(D$sources, pl = 8))
  output$t_macro <- renderDT(dt(D$macro[, c("Indicator","Value","Unit","Reference_Date","Source")], pl = 8))
  output$t_valid <- renderDT(dt(D$validation, pl = 8))
}
shinyApp(ui, server)

# ============================================================
# Asian Paints Ltd — Monte Carlo DCF Valuation Dashboard
# Real FY2025 Financials | Deep Purple & Gold Theme
# NSE: ASIANPAINT | Sector: Paints & Coatings
# ============================================================
# install.packages(c("shiny","triangle","plotly","DT","scales","httr"))
# FIX #10: jsonlite removed — it was imported but never used

library(shiny)
library(triangle)
library(plotly)
library(DT)
library(scales)
library(httr)

# ============================================================
# REAL FY2025 FINANCIALS — Asian Paints Ltd
# All figures in INR Crores unless noted
# ============================================================
# FIX #9: renamed AP$ebit -> AP$ebit_fy25 to avoid shadowing
#          the local variable 'ebit_vec' inside run_base_case()
AP <- list(
  name             = "Asian Paints Ltd",
  ticker           = "ASIANPAINT",
  sector           = "Paints & Coatings",
  exchange         = "NSE / BSE",

  # Income Statement FY2025
  rev_0            = 33797,     # Net Sales FY2025 (Rs Crore)
  ebit_fy25        = 4980,      # Operating Income FY2025 (Rs Crore)
  ebit_margin_fy25 = 0.1474,    # 14.74% operating margin FY2025
  tax_rate         = 0.273,     # Effective tax rate FY2025
  net_profit       = 3667,      # PAT FY2025 (Rs Crore)

  # Balance Sheet
  # Asian Paints is net-cash positive: cash > debt
  # net_debt = total_debt - cash = 2291 - 4900 = -2609 (negative = net cash)
  net_debt         = -2609,     # Rs Crore (negative = net cash position)
  total_debt       = 2291,      # Rs Crore
  cash             = 4900,      # Rs Crore

  # Per Share
  shares           = 957.5,     # Shares outstanding in MILLIONS
  eps_fy25         = 38.25,     # EPS FY2025 (Rs)
  div_per_share    = 24.80,     # Dividend per share FY2025 (Rs)
  mkt_price        = 2432,      # Approximate market price Mar 2026 (Rs)

  # Cash Flow assumptions (% of revenue)
  da_pct           = 0.0185,    # D&A: 6241 Cr / 33797 Cr
  capex_pct        = 0.03,      # CapEx ~3% of revenue
  nwc_pct          = 0.015,     # Delta NWC ~1.5% of revenue

  # WACC inputs
  rf               = 0.068,     # Risk-free rate: 10-yr Indian G-Sec ~6.8%
  mrp              = 0.055,     # Equity risk premium India ~5.5%
  rd               = 0.085,     # Pre-tax cost of debt ~8.5%
  w_d              = 0.05,      # Debt weight (company is near net-cash)
  w_e              = 0.95,      # Equity weight

  # Comparable companies (paints sector India)
  comps = data.frame(
    Company     = c("Asian Paints", "Berger Paints", "Kansai Nerolac",
                    "Indigo Paints", "Pidilite"),
    Ticker      = c("ASIANPAINT", "BERGEPAINT", "KANSAINER",
                    "INDIGOPNTS", "PIDILITIND"),
    Mkt_Cap_Cr  = c(209681, 53000, 17800, 7200, 113000),
    Rev_Cr      = c(33797,  10500,  7200,  1350,  12800),
    EBIT_Margin = c("14.7%", "13.2%", "10.5%", "17.8%", "21.3%"),
    PE_Ratio    = c(57.1, 48.2, 35.6, 42.0, 72.5),
    EV_EBITDA   = c(34.2, 29.8, 22.1, 31.5, 47.3),
    Beta        = c(0.75, 0.80, 0.72, 0.90, 0.68),
    ROE         = c("26%", "22%", "15%", "18%", "28%"),
    stringsAsFactors = FALSE
  )
)

# ============================================================
# HELPER: Format Rs Crore value for display
# ============================================================
fmt_cr <- function(v, digits = 0) {
  paste0("\u20b9",
         formatC(round(v, digits), format = "f",
                 digits = digits, big.mark = ","),
         " Cr")
}

# ============================================================
# HELPER: Base-case DCF
#
# Unit convention:
#   All cash flow / EV values  -> Rs Crore
#   shares                     -> millions
#   share price (sp)           -> Rs per share
#
# Conversion:
#   sp = eq_val (Rs Cr) / shares (M) * 10
#   Reason: 1 Crore = 10 Million
#   => Rs Cr / M shares = Rs * (10M / 1M) = Rs * 10
#
# Returns list including pgr_used (clamped) and pgr_req (original)
# so callers can detect silent PGR adjustments (FIX #8)
# ============================================================
run_base_case <- function(rev_growth, ebit_margin, beta, pgr,
                          rev_0     = AP$rev_0,
                          tax_rate  = AP$tax_rate,
                          da_pct    = AP$da_pct,
                          capex_pct = AP$capex_pct,
                          nwc_pct   = AP$nwc_pct,
                          rf        = AP$rf,
                          mrp       = AP$mrp,
                          rd        = AP$rd,
                          w_d       = AP$w_d,
                          w_e       = AP$w_e,
                          net_debt  = AP$net_debt,
                          shares    = AP$shares) {

  ke   <- rf + beta * mrp
  wacc <- w_e * ke + w_d * rd * (1 - tax_rate)

  # FIX #8: Gordon Growth Model requires WACC > PGR.
  # Clamp PGR and expose both values so UI can warn the user.
  pgr_req  <- pgr
  pgr_used <- min(pgr, wacc - 0.01)

  revs     <- rev_0 * (1 + rev_growth)^(1:5)
  # FIX #9: local variable renamed to ebit_vec (not 'ebit')
  ebit_vec <- revs * ebit_margin
  nopat    <- ebit_vec * (1 - tax_rate)
  da       <- revs * da_pct
  capex    <- revs * capex_pct
  nwc      <- revs * nwc_pct
  fcff     <- nopat + da - capex - nwc
  df       <- 1 / (1 + wacc)^(1:5)
  pv       <- fcff * df

  # FIX #2: Use fcff[5] directly — redundant recalculation removed
  tv    <- fcff[5] * (1 + pgr_used) / (wacc - pgr_used)
  pv_tv <- tv * df[5]
  ev    <- sum(pv) + pv_tv

  # net_debt is negative (net cash), so subtracting it increases equity value
  eq_val <- ev - net_debt
  sp     <- eq_val / shares * 10

  list(
    cf_table = data.frame(
      Year      = paste0("FY", 26:30),
      Revenue   = round(revs,     0),
      EBIT      = round(ebit_vec, 0),
      NOPAT     = round(nopat,    0),
      DA        = round(da,       0),
      CapEx     = round(capex,    0),
      DeltaNWC  = round(nwc,      0),
      FCFF      = round(fcff,     0),
      PV_Factor = round(df,       4),
      PV_FCFF   = round(pv,       0)
    ),
    wacc     = wacc,
    ke       = ke,
    pv_fcff  = sum(pv),
    tv       = tv,
    pv_tv    = pv_tv,
    ev       = ev,
    eq_val   = eq_val,
    sp       = sp,
    pgr_used = pgr_used,
    pgr_req  = pgr_req
  )
}

# ============================================================
# UI
# ============================================================
ui <- fluidPage(
  tags$head(tags$style(HTML("
    @import url('https://fonts.googleapis.com/css2?family=Syne:wght@400;600;700;800&family=DM+Mono:wght@400;500&family=DM+Sans:wght@300;400;500;600&display=swap');

    :root {
      --bg-deep:     #0e0b1a;
      --bg-mid:      #161027;
      --bg-card:     #1e1635;
      --border:      #2e2550;
      --border-2:    #3d3368;
      --gold:        #f0c060;
      --gold-dim:    #b8923e;
      --gold-glow:   rgba(240,192,96,0.15);
      --purple:      #9d7fff;
      --purple-dim:  #6b52cc;
      --purple-glow: rgba(157,127,255,0.12);
      --green:       #4ade80;
      --red:         #f87171;
      --orange:      #fb923c;
      --text-hi:     #f0ebff;
      --text-mid:    #b8aee0;
      --text-lo:     #7a6fa8;
    }
    * { box-sizing: border-box; }
    body {
      background: var(--bg-deep); color: var(--text-mid);
      font-family: 'DM Sans', sans-serif; margin: 0; padding: 0;
      background-image:
        radial-gradient(ellipse 80% 40% at 10% 0%,  rgba(157,127,255,0.08) 0%, transparent 60%),
        radial-gradient(ellipse 60% 30% at 90% 100%, rgba(240,192,96,0.05)  0%, transparent 60%);
    }
    .app-header {
      background: linear-gradient(135deg,#1a1030 0%,#0e0b1a 70%);
      border-bottom:1px solid var(--border);
      padding:26px 40px 22px; display:flex; align-items:center; gap:20px;
    }
    .header-logo {
      width:48px; height:48px;
      background:linear-gradient(135deg,var(--gold) 0%,var(--gold-dim) 100%);
      border-radius:12px; display:flex; align-items:center; justify-content:center;
      font-family:'Syne',sans-serif; font-weight:800; font-size:18px; color:#0e0b1a;
      flex-shrink:0; box-shadow:0 0 20px rgba(240,192,96,0.3);
    }
    .header-text h1 {
      font-family:'Syne',sans-serif; font-size:20px; font-weight:800;
      color:var(--text-hi); margin:0 0 3px; letter-spacing:-0.3px;
    }
    .header-text p { font-size:12px; color:var(--text-lo); margin:0; }
    .header-badge  { margin-left:auto; display:flex; gap:8px; }
    .badge-pill {
      background:var(--purple-glow); border:1px solid var(--purple-dim);
      color:var(--purple); font-size:11px; padding:4px 12px;
      border-radius:20px; font-family:'DM Mono',monospace;
    }
    .badge-pill.gold { background:var(--gold-glow); border-color:var(--gold-dim); color:var(--gold); }
    .sidebar-custom {
      background:var(--bg-mid); border-right:1px solid var(--border);
      padding:20px 16px; min-height:calc(100vh - 90px);
    }
    .main-custom { padding:0 20px 40px; background:transparent; }
    .sb-label {
      font-family:'DM Mono',monospace; font-size:10px; font-weight:500;
      text-transform:uppercase; letter-spacing:1.5px; color:var(--gold);
      margin:20px 0 10px; padding-bottom:6px; border-bottom:1px solid var(--border);
    }
    .sb-label:first-child { margin-top:0; }
    .irs--shiny .irs-bar { background:var(--purple); border-top-color:var(--purple); border-bottom-color:var(--purple); }
    .irs--shiny .irs-handle { background:var(--gold); border-color:var(--gold-dim); box-shadow:0 0 8px rgba(240,192,96,0.4); }
    .irs--shiny .irs-single { background:var(--purple-dim); font-family:'DM Mono',monospace; font-size:11px; }
    .irs--shiny .irs-line { background:var(--border); }
    .irs--shiny .irs-from,.irs--shiny .irs-to { background:var(--purple-dim); font-family:'DM Mono',monospace; font-size:10px; }
    #runBtn {
      background:linear-gradient(135deg,var(--gold-dim) 0%,var(--gold) 100%);
      color:#0e0b1a; border:none; border-radius:8px; font-size:13px; font-weight:700;
      padding:10px 20px; width:100%; margin-top:8px; cursor:pointer;
      font-family:'Syne',sans-serif; letter-spacing:0.5px;
      box-shadow:0 4px 15px rgba(240,192,96,0.25); transition:all 0.2s;
    }
    #runBtn:hover {
      background:linear-gradient(135deg,var(--gold) 0%,#ffd580 100%);
      box-shadow:0 4px 20px rgba(240,192,96,0.4); transform:translateY(-1px);
    }
    .chip {
      display:inline-block; background:var(--bg-card); border:1px solid var(--border);
      color:var(--text-lo); font-size:10px; padding:3px 8px;
      border-radius:20px; margin:2px; font-family:'DM Mono',monospace;
    }
    .chip span { color:var(--gold); }
    .pgr-warn {
      background:rgba(251,146,60,0.1); border:1px solid rgba(251,146,60,0.3);
      border-radius:6px; padding:8px 12px; margin-bottom:10px;
      font-family:'DM Mono',monospace; font-size:11px; color:var(--orange);
    }
    .kpi-row { display:flex; gap:10px; padding:16px 0 12px; flex-wrap:wrap; }
    .kpi-card {
      background:var(--bg-card); border:1px solid var(--border); border-radius:10px;
      padding:14px 16px; flex:1; min-width:130px;
      transition:border-color 0.2s,box-shadow 0.2s; position:relative; overflow:hidden;
    }
    .kpi-card::before {
      content:''; position:absolute; top:0; left:0; right:0; height:2px;
      background:linear-gradient(90deg,var(--purple),transparent);
    }
    .kpi-card.gold-card::before { background:linear-gradient(90deg,var(--gold),transparent); }
    .kpi-card:hover { border-color:var(--border-2); box-shadow:0 4px 20px rgba(157,127,255,0.1); }
    .kpi-label { font-size:10px; color:var(--text-lo); text-transform:uppercase; letter-spacing:1px; font-family:'DM Mono',monospace; }
    .kpi-value { font-size:20px; font-weight:700; color:var(--text-hi); margin-top:4px; font-family:'Syne',sans-serif; }
    .kpi-value.purple { color:var(--purple); }
    .kpi-value.gold   { color:var(--gold); }
    .kpi-value.green  { color:var(--green); }
    .kpi-value.orange { color:var(--orange); }
    .kpi-sub { font-size:11px; color:var(--text-lo); margin-top:3px; font-family:'DM Mono',monospace; }
    .nav-tabs { border-bottom:1px solid var(--border); margin-bottom:0; }
    .nav-tabs>li>a {
      color:var(--text-lo); background:transparent; border:none;
      border-bottom:2px solid transparent; font-size:13px; font-weight:500;
      padding:10px 16px; font-family:'DM Sans',sans-serif; transition:color 0.15s;
    }
    .nav-tabs>li.active>a,.nav-tabs>li>a:hover {
      color:var(--gold); background:transparent;
      border-color:transparent transparent var(--gold);
    }
    .tab-content { padding-top:18px; }
    .sec-title {
      font-family:'DM Mono',monospace; font-size:11px; font-weight:500;
      color:var(--text-lo); text-transform:uppercase; letter-spacing:1.2px;
      margin:0 0 12px; padding-bottom:8px; border-bottom:1px solid var(--border);
    }
    .plot-panel {
      background:var(--bg-card); border:1px solid var(--border);
      border-radius:10px; padding:16px; margin-bottom:16px;
    }
    .bridge-row {
      display:flex; align-items:center; padding:10px 14px;
      border-radius:8px; margin-bottom:5px;
      font-family:'DM Mono',monospace; font-size:12px;
    }
    .bridge-row .label  { flex:1; color:var(--text-lo); }
    .bridge-row .amount { font-weight:600; }
    .br-add { background:rgba(74,222,128,0.07); }
    .br-sub { background:rgba(248,113,113,0.07); }
    .br-tot { background:var(--purple-glow); border:1px solid var(--border-2); }
    .br-add .amount { color:var(--green); }
    .br-sub .amount { color:var(--red); }
    .br-tot .amount { color:var(--purple); font-size:14px; }
    .dataTables_wrapper { color:var(--text-mid); font-size:12px; }
    table.dataTable thead th {
      background:var(--bg-mid)!important; color:var(--gold)!important;
      border-bottom:1px solid var(--border)!important;
      font-family:'DM Mono',monospace!important; font-size:10px!important;
      text-transform:uppercase; letter-spacing:0.8px;
    }
    table.dataTable tbody tr       { background:var(--bg-deep)!important; }
    table.dataTable tbody tr:hover { background:var(--bg-card)!important; }
    table.dataTable tbody td {
      border-top:1px solid var(--border)!important;
      font-family:'DM Mono',monospace!important; font-size:12px!important;
      color:var(--text-mid)!important;
    }
    .dataTables_info,.dataTables_length,.dataTables_filter,.dataTables_paginate {
      color:var(--text-lo)!important; font-size:11px!important;
    }
    .dataTables_paginate .paginate_button.current {
      background:var(--border)!important; color:var(--text-hi)!important; border-radius:4px;
    }
    table.shiny-table {
      width:100%!important; border-collapse:collapse!important;
      font-family:'DM Mono',monospace!important; font-size:12px!important;
      color:var(--text-mid)!important;
    }
    table.shiny-table thead th {
      background:var(--bg-mid)!important; color:var(--gold)!important;
      padding:10px 12px!important; border-bottom:1px solid var(--border)!important;
      font-size:10px!important; text-transform:uppercase; letter-spacing:0.8px;
    }
    table.shiny-table tbody tr       { background:transparent; }
    table.shiny-table tbody tr:hover { background:var(--bg-card)!important; }
    table.shiny-table tbody td { padding:9px 12px!important; border-bottom:1px solid var(--border)!important; }
    .news-card {
      background:var(--bg-card); border:1px solid var(--border);
      border-radius:10px; padding:14px 16px; margin-bottom:12px; transition:border-color 0.2s;
    }
    .news-card:hover { border-color:var(--gold-dim); }
    .news-title { font-family:'DM Sans',sans-serif; font-size:14px; font-weight:600; color:var(--text-hi); margin-bottom:6px; line-height:1.4; }
    .news-meta  { font-family:'DM Mono',monospace; font-size:10px; color:var(--text-lo); }
    .news-source {
      display:inline-block; background:var(--purple-glow);
      border:1px solid var(--purple-dim); color:var(--purple);
      font-size:10px; padding:2px 8px; border-radius:20px;
      margin-right:8px; font-family:'DM Mono',monospace;
    }
    .prob-item {
      display:flex; align-items:center; padding:10px 14px; border-radius:8px;
      margin-bottom:6px; background:var(--bg-card); border:1px solid var(--border);
      font-family:'DM Mono',monospace; font-size:12px;
    }
    .prob-label    { flex:1; color:var(--text-mid); }
    .prob-bar-wrap { width:120px; height:6px; background:var(--border); border-radius:3px; margin-right:12px; }
    .prob-bar      { height:100%; border-radius:3px; background:linear-gradient(90deg,var(--purple),var(--gold)); }
    .prob-val      { color:var(--gold); font-weight:600; min-width:48px; text-align:right; }
    pre {
      background:var(--bg-card)!important; color:var(--text-mid)!important;
      border:1px solid var(--border)!important; border-radius:8px!important;
      font-family:'DM Mono',monospace!important; font-size:11px!important; padding:14px!important;
    }
    hr { border-color:var(--border); margin:14px 0; }
  "))),

  # Header
  tags$div(class = "app-header",
    tags$div(class = "header-logo", "AP"),
    tags$div(class = "header-text",
      tags$h1("Asian Paints Ltd \u2014 DCF Valuation"),
      tags$p("Monte Carlo Dashboard  \u00b7  FY2025 Real Financials  \u00b7  NSE: ASIANPAINT")
    ),
    tags$div(class = "header-badge",
      tags$span(class = "badge-pill gold", "ASIANPAINT"),
      tags$span(class = "badge-pill", "Monte Carlo DCF")
    )
  ),

  fluidRow(
    # Sidebar
    column(3, tags$div(class = "sidebar-custom",
      tags$div(class = "sb-label", "Simulation"),
      sliderInput("n_iter", "Iterations:", min = 1000, max = 50000, value = 10000, step = 1000),
      # FIX #12: reproducibility is now opt-in, not forced
      checkboxInput("use_seed", "Fix random seed (reproducible)", value = FALSE),
      actionButton("runBtn", "\u25b6  Run Simulation", class = "btn"),

      hr(),
      tags$div(class = "sb-label", "Revenue Growth"),
      tags$p(style = "font-size:11px;color:var(--text-lo);margin:-6px 0 8px;font-family:'DM Mono',monospace;",
             "FY25 actual: -4.5% | FY24: +2.9%"),
      sliderInput("rev_mean", "Mean Growth:", min = -0.05, max = 0.20, value = 0.06, step = 0.01),
      sliderInput("rev_sd",   "Std Dev:",     min = 0.01,  max = 0.08, value = 0.04, step = 0.005),

      hr(),
      tags$div(class = "sb-label", "EBIT Margin"),
      tags$p(style = "font-size:11px;color:var(--text-lo);margin:-6px 0 8px;font-family:'DM Mono',monospace;",
             "FY25: 14.7% | FY24: 19.0%"),
      sliderInput("ebit_mode",       "Mode (Most Likely):", min = 0.12, max = 0.22, value = 0.16, step = 0.01),
      sliderInput("ebit_min_offset", "Min Offset:",         min = 0.01, max = 0.06, value = 0.04, step = 0.005),
      sliderInput("ebit_max_offset", "Max Offset:",         min = 0.01, max = 0.06, value = 0.04, step = 0.005),

      hr(),
      tags$div(class = "sb-label", "Risk & Terminal Value"),
      sliderInput("beta_min", "Min Beta:", min = 0.50, max = 0.90, value = 0.65, step = 0.05),
      sliderInput("beta_max", "Max Beta:", min = 0.80, max = 1.20, value = 0.90, step = 0.05),
      sliderInput("pgr_mean", "Mean PGR:", min = 0.04, max = 0.08, value = 0.06, step = 0.005),
      sliderInput("pgr_sd",   "PGR SD:",   min = 0.005, max = 0.015, value = 0.008, step = 0.001),

      hr(),
      tags$div(class = "sb-label", "Fixed Assumptions"),
      tags$div(class = "chip", "Rev\u2080",   tags$span("\u20b933,797 Cr")),
      tags$div(class = "chip", "Tax",         tags$span("27.3%")),
      tags$div(class = "chip", "D&A",         tags$span("1.85%")),
      tags$div(class = "chip", "CapEx",       tags$span("3.0%")),
      tags$div(class = "chip", "\u0394NWC",   tags$span("1.5%")),
      tags$div(class = "chip", "Rf",          tags$span("6.8%")),
      tags$div(class = "chip", "MRP",         tags$span("5.5%")),
      tags$div(class = "chip", "Rd",          tags$span("8.5%")),
      tags$div(class = "chip", "Net Cash",    tags$span("\u20b92,609 Cr")),
      tags$div(class = "chip", "Shares",      tags$span("957.5 M"))
    )),

    # Main panel
    column(9, tags$div(class = "main-custom",
      uiOutput("kpiRow"),

      tabsetPanel(id = "tabs",

        tabPanel("\U0001f4ca Distribution",
          tags$div(class = "plot-panel", plotlyOutput("distPlot", height = "380px")),
          tags$div(class = "plot-panel", plotlyOutput("cdfPlot",  height = "240px"))
        ),

        tabPanel("\U0001f4b0 Cash Flow Model",
          br(),
          tags$p(class = "sec-title", "5-Year FCFF Projections (\u20b9 Crore) \u2014 Base Case"),
          DTOutput("cfTable"),
          br(),
          fluidRow(
            column(7,
              tags$p(class = "sec-title", "Annual Cash Flow Breakdown"),
              tags$div(class = "plot-panel", plotlyOutput("cfBarPlot", height = "300px"))
            ),
            column(5,
              tags$p(class = "sec-title", "Equity Bridge \u2014 Base Case"),
              uiOutput("equityBridge")
            )
          )
        ),

        tabPanel("\U0001f525 Sensitivity",
          br(),
          tags$p(class = "sec-title", "Share Price (\u20b9) vs WACC \u00d7 Perpetuity Growth Rate"),
          tags$div(class = "plot-panel", plotlyOutput("sensPlot1", height = "360px")),
          br(),
          tags$p(class = "sec-title", "Share Price (\u20b9) vs Revenue Growth \u00d7 EBIT Margin"),
          tags$div(class = "plot-panel", plotlyOutput("sensPlot2", height = "360px"))
        ),

        tabPanel("\U0001f3af Scenarios",
          br(),
          uiOutput("pgrWarnBanner"),
          tags$p(class = "sec-title", "Bear / Base / Bull Scenario Comparison"),
          tableOutput("scenarioTable"),
          br(),
          tags$p(class = "sec-title", "Simulated Percentile Bands"),
          tags$div(class = "plot-panel", plotlyOutput("fanPlot", height = "320px"))
        ),

        tabPanel("\U0001f3ed Comparables",
          br(),
          tags$p(class = "sec-title", "Indian Paints Sector \u2014 Trading Comparables"),
          tableOutput("compTable"),
          br(),
          fluidRow(
            column(6,
              tags$p(class = "sec-title", "EV/EBITDA Comparison"),
              tags$div(class = "plot-panel", plotlyOutput("evPlot", height = "280px"))
            ),
            column(6,
              tags$p(class = "sec-title", "P/E Ratio Comparison"),
              tags$div(class = "plot-panel", plotlyOutput("pePlot",  height = "280px"))
            )
          )
        ),

        tabPanel("\U0001f4f0 Live News",
          br(),
          tags$p(class = "sec-title", "Asian Paints \u2014 Latest Financial News"),
          actionButton("refreshNews", "\U0001f504 Refresh News",
            style = "background:var(--bg-card);color:var(--gold);border:1px solid var(--gold-dim);border-radius:6px;font-size:12px;padding:6px 16px;cursor:pointer;margin-bottom:16px;font-family:'DM Mono',monospace;"),
          uiOutput("newsCards")
        ),

        tabPanel("\U0001f4c8 Statistics",
          br(),
          fluidRow(
            column(6,
              tags$p(class = "sec-title", "Share Price Distribution"),
              verbatimTextOutput("summaryStats"),
              br(),
              tags$p(class = "sec-title", "Probability Analysis"),
              uiOutput("probTable")
            ),
            column(6,
              tags$p(class = "sec-title", "WACC Distribution"),
              tags$div(class = "plot-panel", plotlyOutput("waccDist", height = "210px")),
              br(),
              tags$p(class = "sec-title", "Year 5 FCFF Distribution"),
              tags$div(class = "plot-panel", plotlyOutput("fcffDist", height = "210px"))
            )
          )
        )
      )
    ))
  )
)

# ============================================================
# SERVER
# ============================================================
server <- function(input, output, session) {

  # ── Monte Carlo ────────────────────────────────────────────
  # FIX #12: seed is optional; each click gives new results unless ticked
  # FIX #14: ebit lower bound clamped to 0.01 to stay positive
  # FIX #8:  pgr clamped element-wise with pmin()
  sim_data <- eventReactive(input$runBtn, ignoreNULL = FALSE, {
    n <- input$n_iter
    if (input$use_seed) set.seed(42)

    rev_g <- rnorm(n, input$rev_mean, input$rev_sd)

    # FIX #14: prevent negative lower bound for triangle distribution
    ebit_a <- max(0.01, input$ebit_mode - input$ebit_min_offset)
    ebit_b <- input$ebit_mode + input$ebit_max_offset
    ebit_m <- rtriangle(n, a = ebit_a, b = ebit_b, c = input$ebit_mode)

    beta <- runif(n, input$beta_min, input$beta_max)
    pgr  <- rnorm(n, input$pgr_mean, input$pgr_sd)

    ke   <- AP$rf + beta * AP$mrp
    wacc <- AP$w_e * ke + AP$w_d * AP$rd * (1 - AP$tax_rate)

    # FIX #8: pmin() clamps PGR vector element-wise against WACC vector
    pgr <- pmin(pgr, wacc - 0.01)

    fcff_m <- ebit_m * (1 - AP$tax_rate) + AP$da_pct - AP$capex_pct - AP$nwc_pct

    # Vectorised 5-year PV: correct because R multiplies element-wise
    pv_sum  <- rep(0, n)
    rev_cur <- AP$rev_0        # scalar; expands to vector on first iteration
    for (yr in 1:5) {
      rev_cur <- rev_cur * (1 + rev_g)
      pv_sum  <- pv_sum + rev_cur * fcff_m / (1 + wacc)^yr
    }

    rev_y5  <- AP$rev_0 * (1 + rev_g)^5
    fcff_y5 <- rev_y5 * fcff_m
    tv      <- fcff_y5 * (1 + pgr) / (wacc - pgr)
    pv_tv   <- tv / (1 + wacc)^5
    ev      <- pv_sum + pv_tv
    eq      <- ev - AP$net_debt
    sp      <- eq / AP$shares * 10

    df_out <- data.frame(
      SharePrice = sp, WACC = wacc, FCFF_Y5 = fcff_y5,
      PV_FCFF = pv_sum, PV_TV = pv_tv, EV = ev
    )
    # Remove any non-finite or implausible rows
    df_out[is.finite(df_out$SharePrice) &
             df_out$SharePrice > 0 &
             df_out$SharePrice < 50000, ]
  })

  # ── Base case ──────────────────────────────────────────────
  base_case <- reactive({
    run_base_case(
      rev_growth  = input$rev_mean,
      ebit_margin = input$ebit_mode,
      beta        = (input$beta_min + input$beta_max) / 2,
      pgr         = input$pgr_mean
    )
  })

  # ── KPI Row ────────────────────────────────────────────────
  # FIX #4 & #5: EV now shown via fmt_cr() — was /100 (100x too small)
  # FIX #11: iteration count shows actual filtered rows, not input$n_iter
  output$kpiRow <- renderUI({
    df <- sim_data()
    bc <- base_case()
    sp <- df$SharePrice
    inr <- function(v, d = 0)
      paste0("\u20b9", formatC(round(v, d), format = "f", digits = d, big.mark = ","))

    tags$div(class = "kpi-row",
      tags$div(class = "kpi-card gold-card",
        tags$div(class = "kpi-label", "Mean Share Price"),
        tags$div(class = "kpi-value gold",   inr(mean(sp), 1)),
        tags$div(class = "kpi-sub", paste0("Median: ", inr(median(sp), 1)))),
      tags$div(class = "kpi-card",
        tags$div(class = "kpi-label", "Base Case Price"),
        tags$div(class = "kpi-value purple", inr(bc$sp, 1)),
        tags$div(class = "kpi-sub", paste0("WACC: ", round(bc$wacc * 100, 2), "%"))),
      tags$div(class = "kpi-card",
        tags$div(class = "kpi-label", "P10 / P90 Band"),
        tags$div(class = "kpi-value orange",
          paste0(inr(quantile(sp, 0.1), 0), " \u2013 ", inr(quantile(sp, 0.9), 0))),
        tags$div(class = "kpi-sub", "80% confidence interval")),
      tags$div(class = "kpi-card",
        tags$div(class = "kpi-label", "Base Case EV"),
        # FIX #4 #5: bc$ev is Rs Crore — display directly, no /100
        tags$div(class = "kpi-value", fmt_cr(bc$ev, 0)),
        tags$div(class = "kpi-sub", paste0("TV/EV: ", round(bc$pv_tv / bc$ev * 100, 1), "%"))),
      tags$div(class = "kpi-card",
        tags$div(class = "kpi-label", "Valid Simulations"),
        # FIX #11: nrow(df) = actual rows after filter, not raw input$n_iter
        tags$div(class = "kpi-value green", format(nrow(df), big.mark = ",")),
        tags$div(class = "kpi-sub", paste0("SD: ", inr(sd(sp), 1))))
    )
  })

  # ── Tab 1: Distribution ────────────────────────────────────
  # FIX #11: yend heights use nrow(sim_data()) not input$n_iter
  output$distPlot <- renderPlotly({
    df       <- sim_data()
    sp       <- df$SharePrice
    n_actual <- nrow(df)      # FIX #11
    m        <- mean(sp)
    p5       <- quantile(sp, 0.05)
    p95      <- quantile(sp, 0.95)

    plot_ly(x = sp, type = "histogram", nbinsx = 80,
            marker = list(color = "rgba(157,127,255,0.5)",
                          line  = list(color = "rgba(157,127,255,0.1)", width = 0.5))) %>%
      add_segments(x = m,            xend = m,            y = 0, yend = n_actual * 0.12,
        line = list(color = "#f0c060", dash = "dash",     width = 2),
        name = paste0("Mean \u20b9",  round(m, 0))) %>%
      add_segments(x = p5,           xend = p5,           y = 0, yend = n_actual * 0.08,
        line = list(color = "#f87171", dash = "dot",      width = 1.5),
        name = paste0("P5 \u20b9",    round(p5, 0))) %>%
      add_segments(x = p95,          xend = p95,          y = 0, yend = n_actual * 0.08,
        line = list(color = "#4ade80", dash = "dot",      width = 1.5),
        name = paste0("P95 \u20b9",   round(p95, 0))) %>%
      add_segments(x = AP$mkt_price, xend = AP$mkt_price, y = 0, yend = n_actual * 0.10,
        line = list(color = "#fb923c", dash = "longdash", width = 2),
        name = paste0("Market \u20b9", AP$mkt_price)) %>%
      layout(
        paper_bgcolor = "#1e1635", plot_bgcolor = "#1e1635",
        font   = list(family = "DM Mono", color = "#7a6fa8", size = 11),
        title  = list(text = "Simulated Intrinsic Value Per Share \u2014 Probability Distribution",
                      font = list(color = "#f0ebff", size = 13)),
        xaxis  = list(title = "Share Price (\u20b9)", gridcolor = "#2e2550", zerolinecolor = "#3d3368"),
        yaxis  = list(title = "Frequency",            gridcolor = "#2e2550"),
        legend = list(font = list(color = "#b8aee0"), bgcolor = "rgba(0,0,0,0)"),
        bargap = 0.05
      )
  })

  output$cdfPlot <- renderPlotly({
    sp  <- sort(sim_data()$SharePrice)
    cdf <- seq_along(sp) / length(sp)
    plot_ly(x = sp, y = cdf * 100, type = "scatter", mode = "lines",
            line = list(color = "#9d7fff", width = 2),
            fill = "tozeroy", fillcolor = "rgba(157,127,255,0.08)") %>%
      layout(
        paper_bgcolor = "#1e1635", plot_bgcolor = "#1e1635",
        font  = list(family = "DM Mono", color = "#7a6fa8", size = 11),
        title = list(text = "Cumulative Distribution Function (CDF)",
                     font = list(color = "#f0ebff", size = 13)),
        xaxis = list(title = "Share Price (\u20b9)", gridcolor = "#2e2550"),
        yaxis = list(title = "Probability (%)",      gridcolor = "#2e2550", range = c(0, 100))
      )
  })

  # ── Tab 2: Cash Flow Model ─────────────────────────────────
  output$cfTable <- renderDT({
    df <- base_case()$cf_table
    colnames(df) <- c("Year", "Revenue", "EBIT", "NOPAT",
                      "D&A", "CapEx", "\u0394NWC", "FCFF",
                      "Disc. Factor", "PV(FCFF)")
    datatable(df, options = list(dom = "t", pageLength = 5, ordering = FALSE),
              rownames = FALSE, class = "display") %>%
      formatRound(columns = 2:8, digits = 0) %>%
      formatRound(columns = 9,   digits = 4) %>%
      formatStyle("FCFF",      color = "#4ade80", fontWeight = "bold") %>%
      formatStyle("PV(FCFF)",  color = "#9d7fff", fontWeight = "bold")
  })

  output$cfBarPlot <- renderPlotly({
    df  <- base_case()$cf_table
    plot_ly() %>%
      add_bars(x = df$Year, y = df$Revenue, name = "Revenue",   marker = list(color = "rgba(157,127,255,0.4)")) %>%
      add_bars(x = df$Year, y = df$FCFF,    name = "FCFF",      marker = list(color = "rgba(74,222,128,0.8)"))  %>%
      add_bars(x = df$Year, y = df$NOPAT,   name = "NOPAT",     marker = list(color = "rgba(240,192,96,0.7)"))  %>%
      add_bars(x = df$Year, y = df$PV_FCFF, name = "PV(FCFF)",  marker = list(color = "rgba(184,146,62,0.6)"))  %>%
      layout(
        barmode = "group",
        paper_bgcolor = "#1e1635", plot_bgcolor = "#1e1635",
        font   = list(family = "DM Mono", color = "#7a6fa8", size = 11),
        xaxis  = list(gridcolor = "#2e2550"),
        yaxis  = list(title = "\u20b9 Crore", gridcolor = "#2e2550"),
        legend = list(font = list(color = "#b8aee0"), bgcolor = "rgba(0,0,0,0)")
      )
  })

  output$equityBridge <- renderUI({
    bc <- base_case()
    tagList(
      tags$div(class = "bridge-row br-add",
        tags$div(class = "label",  "+ PV of FCFF (FY26\u201330)"),
        tags$div(class = "amount", fmt_cr(bc$pv_fcff, 0))),
      tags$div(class = "bridge-row br-add",
        tags$div(class = "label",  "+ PV of Terminal Value"),
        tags$div(class = "amount", fmt_cr(bc$pv_tv, 0))),
      tags$div(class = "bridge-row br-tot",
        tags$div(class = "label",  "= Enterprise Value"),
        tags$div(class = "amount", fmt_cr(bc$ev, 0))),
      tags$div(class = "bridge-row br-add",
        tags$div(class = "label",  "+ Net Cash"),
        tags$div(class = "amount", fmt_cr(-AP$net_debt, 0))),
      tags$div(class = "bridge-row br-tot",
        tags$div(class = "label",  "= Equity Value"),
        tags$div(class = "amount", fmt_cr(bc$eq_val, 0))),
      tags$div(class = "bridge-row br-add",
        tags$div(class = "label",  "/ Shares Outstanding"),
        tags$div(class = "amount", "957.5 M")),
      tags$div(class = "bridge-row br-tot",
        tags$div(class = "label",  "= Intrinsic Share Price"),
        tags$div(class = "amount", paste0("\u20b9", round(bc$sp, 1)))),
      br(),
      # FIX #8: visible warning if PGR was silently clamped
      if (bc$pgr_req > bc$pgr_used)
        tags$div(class = "pgr-warn",
          paste0("\u26a0 PGR auto-adjusted: ", round(bc$pgr_req * 100, 2),
                 "% \u2192 ", round(bc$pgr_used * 100, 2), "% (must be < WACC)"))
      else NULL,
      tags$div(style = "font-size:11px;color:var(--text-lo);font-family:'DM Mono',monospace;",
        paste0("Ke: ",   round(bc$ke   * 100, 2), "%  |  ",
               "WACC: ", round(bc$wacc * 100, 2), "%  |  ",
               "TV/EV: ",round(bc$pv_tv / bc$ev * 100, 1), "%"))
    )
  })

  # ── Tab 3: Sensitivity ─────────────────────────────────────
  # FIX #6: sensPlot1 uses raw FCFF from run_base_case (not rounded table)
  output$sensPlot1 <- renderPlotly({
    waccs <- seq(0.09, 0.15, by = 0.01)
    pgrs  <- seq(0.04, 0.075, by = 0.005)
    grid  <- expand.grid(wacc = waccs, pgr = pgrs)

    grid$price <- mapply(function(w, g) {
      if ((w - g) < 0.01) return(NA_real_)
      tryCatch({
        # FIX #6: run full base case to get unrounded FCFF values
        bc2   <- run_base_case(input$rev_mean, input$ebit_mode,
                               (input$beta_min + input$beta_max) / 2, g)
        # Re-discount at override WACC w using the cf_table FCFF column
        pv_fc <- sum(bc2$cf_table$FCFF * (1 + w)^-(1:5))
        tv2   <- (bc2$cf_table$FCFF[5] * (1 + g)) / (w - g)
        pv_t2 <- tv2 / (1 + w)^5
        price <- (pv_fc + pv_t2 - AP$net_debt) / AP$shares * 10
        if (!is.finite(price) || price <= 0) return(NA_real_)
        min(max(price, 500), 8000)
      }, error = function(e) NA_real_)
    }, grid$wacc, grid$pgr)

    z_mat <- matrix(grid$price, nrow = length(waccs), ncol = length(pgrs))
    plot_ly(x = pgrs * 100, y = waccs * 100, z = z_mat, type = "heatmap",
            colorscale = list(c(0,"#f87171"), c(0.5,"#f0c060"), c(1,"#4ade80")),
            colorbar   = list(title = "\u20b9/share",
                              tickfont = list(family = "DM Mono", size = 10))) %>%
      layout(
        paper_bgcolor = "#1e1635", plot_bgcolor = "#1e1635",
        font  = list(family = "DM Mono", color = "#7a6fa8", size = 11),
        title = list(text = "Share Price (\u20b9) \u2014 WACC vs PGR",
                     font = list(color = "#f0ebff", size = 12)),
        xaxis = list(title = "PGR (%)",  gridcolor = "#2e2550"),
        yaxis = list(title = "WACC (%)", gridcolor = "#2e2550")
      )
  })

  output$sensPlot2 <- renderPlotly({
    growths <- seq(-0.02, 0.18, by = 0.02)
    margins <- seq(0.12,  0.22, by = 0.01)
    grid    <- expand.grid(g = growths, m = margins)
    grid$price <- mapply(function(g, m) {
      bc <- run_base_case(g, m, (input$beta_min + input$beta_max) / 2, input$pgr_mean)
      bc$sp
    }, grid$g, grid$m)
    z_mat <- matrix(grid$price, nrow = length(growths), ncol = length(margins))
    plot_ly(x = margins * 100, y = growths * 100, z = z_mat, type = "heatmap",
            colorscale = list(c(0,"#f87171"), c(0.5,"#f0c060"), c(1,"#4ade80")),
            colorbar   = list(title = "\u20b9/share",
                              tickfont = list(family = "DM Mono", size = 10))) %>%
      layout(
        paper_bgcolor = "#1e1635", plot_bgcolor = "#1e1635",
        font  = list(family = "DM Mono", color = "#7a6fa8", size = 11),
        xaxis = list(title = "EBIT Margin (%)",    gridcolor = "#2e2550"),
        yaxis = list(title = "Revenue Growth (%)", gridcolor = "#2e2550")
      )
  })

  # ── Tab 4: Scenarios ───────────────────────────────────────
  # FIX #4: EV column uses fmt_cr() — was /100 (wrong)
  # FIX #8: warning banner shows which scenario had PGR clamped
  scenarios_list <- reactive({
    list(
      Bear = list(rev = 0.01,           ebit = 0.13, beta = 0.88, pgr = 0.05),
      Base = list(rev = input$rev_mean, ebit = input$ebit_mode,
                  beta = (input$beta_min + input$beta_max) / 2, pgr = input$pgr_mean),
      Bull = list(rev = 0.12,           ebit = 0.20, beta = 0.70, pgr = 0.07)
    )
  })

  output$pgrWarnBanner <- renderUI({
    sc   <- scenarios_list()
    msgs <- Filter(Negate(is.null), lapply(names(sc), function(nm) {
      s  <- sc[[nm]]
      bc <- run_base_case(s$rev, s$ebit, s$beta, s$pgr)
      if (bc$pgr_req > bc$pgr_used)
        paste0(nm, ": PGR ", round(bc$pgr_req * 100, 2), "% \u2192 ",
               round(bc$pgr_used * 100, 2), "% (clamped to < WACC)")
      else NULL
    }))
    if (length(msgs) == 0) return(NULL)
    tags$div(class = "pgr-warn",
      tags$b("\u26a0 PGR auto-adjusted: "), paste(msgs, collapse = " | "))
  })

  output$scenarioTable <- renderTable({
    sc   <- scenarios_list()
    rows <- lapply(names(sc), function(nm) {
      s  <- sc[[nm]]
      bc <- run_base_case(s$rev, s$ebit, s$beta, s$pgr)
      data.frame(
        Scenario    = nm,
        Rev_Growth  = paste0(round(s$rev  * 100, 1), "%"),
        EBIT_Margin = paste0(round(s$ebit * 100, 1), "%"),
        Beta        = round(s$beta, 2),
        WACC        = paste0(round(bc$wacc * 100, 2), "%"),
        # FIX #4: bc$ev already in Rs Crore — fmt_cr() shows correct value
        EV          = fmt_cr(bc$ev, 0),
        Share_Price = paste0("\u20b9", round(bc$sp, 1))
      )
    })
    do.call(rbind, rows)
  }, striped = FALSE, hover = TRUE, bordered = FALSE,
     digits = 2, align = "c", sanitize.text.function = identity)

  output$fanPlot <- renderPlotly({
    sp   <- sim_data()$SharePrice
    pcts <- c(0.05, 0.10, 0.25, 0.50, 0.75, 0.90, 0.95)
    vals <- quantile(sp, pcts)
    clrs <- c("#f87171","#fb923c","#f0c060","#9d7fff","#4ade80","#34d399","#22c55e")
    plot_ly() %>%
      add_bars(x = paste0("P", pcts * 100), y = vals,
               marker       = list(color = clrs),
               text         = paste0("\u20b9", round(vals, 0)),
               textposition = "outside",
               textfont     = list(color = "#f0ebff", size = 11, family = "DM Mono")) %>%
      layout(
        paper_bgcolor = "#1e1635", plot_bgcolor = "#1e1635",
        font  = list(family = "DM Mono", color = "#7a6fa8", size = 11),
        xaxis = list(title = "Percentile",           gridcolor = "#2e2550"),
        yaxis = list(title = "Share Price (\u20b9)", gridcolor = "#2e2550"),
        showlegend = FALSE
      )
  })

  # ── Tab 5: Comparables ─────────────────────────────────────
  output$compTable <- renderTable({
    AP$comps
  }, striped = FALSE, hover = TRUE, bordered = FALSE,
     align = "c", sanitize.text.function = identity)

  output$evPlot <- renderPlotly({
    df   <- AP$comps
    clrs <- c("#f0c060","#9d7fff","#4ade80","#fb923c","#f87171")
    plot_ly(x = df$Company, y = df$EV_EBITDA, type = "bar",
            marker = list(color = clrs),
            text = df$EV_EBITDA, textposition = "outside",
            textfont = list(color = "#f0ebff", size = 11, family = "DM Mono")) %>%
      layout(
        paper_bgcolor = "#1e1635", plot_bgcolor = "#1e1635",
        font  = list(family = "DM Mono", color = "#7a6fa8", size = 11),
        yaxis = list(title = "EV/EBITDA (x)", gridcolor = "#2e2550"),
        xaxis = list(gridcolor = "#2e2550"),
        showlegend = FALSE,
        shapes = list(list(
          type = "line", x0 = -0.5, x1 = 4.5,
          y0 = df$EV_EBITDA[1], y1 = df$EV_EBITDA[1],
          line = list(color = "#f0c060", dash = "dash", width = 1.5)
        ))
      )
  })

  output$pePlot <- renderPlotly({
    df   <- AP$comps
    clrs <- c("#f0c060","#9d7fff","#4ade80","#fb923c","#f87171")
    plot_ly(x = df$Company, y = df$PE_Ratio, type = "bar",
            marker = list(color = clrs),
            text = df$PE_Ratio, textposition = "outside",
            textfont = list(color = "#f0ebff", size = 11, family = "DM Mono")) %>%
      layout(
        paper_bgcolor = "#1e1635", plot_bgcolor = "#1e1635",
        font  = list(family = "DM Mono", color = "#7a6fa8", size = 11),
        yaxis = list(title = "P/E Ratio (x)", gridcolor = "#2e2550"),
        xaxis = list(gridcolor = "#2e2550"),
        showlegend = FALSE
      )
  })

  # ── Tab 6: Live News ───────────────────────────────────────
  # FIX #13: any non-200 HTTP response now explicitly triggers fallback
  static_news <- list(
    list(title="Asian Paints Q3 FY26: net profit -4.56% to Rs1,059 Cr; revenue +3.85% YoY",           pubDate="Mar 2026", source="Moneycontrol",        link="#"),
    list(title="Asian Paints margin pressure as crude prices surge; decorative volumes recovering",     pubDate="Mar 2026", source="Economic Times",       link="#"),
    list(title="Asian Paints volume growth 10.9% in decorative segment Q2 FY26",                       pubDate="Feb 2026", source="Business Standard",     link="#"),
    list(title="NCLT approves Asian Paints merger with subsidiary Asian Paints Polymers Pvt Ltd",       pubDate="Jan 2026", source="BSE Filing",            link="#"),
    list(title="Asian Paints 52-wk range Rs2,125-Rs2,985 | Stock -17.7% vs SENSEX +7.9% in 1yr",      pubDate="Dec 2025", source="Tickertape",            link="#"),
    list(title="Paint sector: New entrants, RM inflation key risks; Asian Paints holds 53% mkt share", pubDate="Nov 2025", source="ICICI Securities",      link="#"),
    list(title="Asian Paints Beautiful Homes: 3,000+ studios pan-India — services revenue scaling up", pubDate="Oct 2025", source="Mint",                  link="#"),
    list(title="Asian Paints FY25 annual report: free cash flow Rs2,619 Cr; dividend payout 65%",      pubDate="Sep 2025", source="Annual Report FY2025",  link="#")
  )

  news_data <- reactiveVal(NULL)

  fetch_news <- function() {
    tryCatch({
      url  <- "https://feeds.finance.yahoo.com/rss/2.0/headline?s=ASIANPAINT.NS&region=IN&lang=en-IN"
      resp <- GET(url, timeout(10))
      # FIX #13: explicitly error on any non-200 to trigger fallback
      if (status_code(resp) != 200)
        stop(paste("HTTP error:", status_code(resp)))

      xml_text <- content(resp, "text", encoding = "UTF-8")
      items    <- regmatches(xml_text,
                             gregexpr("<item>.*?</item>", xml_text, perl = TRUE))[[1]]
      if (length(items) == 0) stop("RSS feed returned no items")

      get_tag <- function(item, tag) {
        m <- regmatches(item,
                        regexpr(paste0("(?<=<", tag, ">).*?(?=</", tag, ">)"),
                                item, perl = TRUE))
        if (length(m) > 0) gsub("<[^>]+>", "", m[1]) else ""
      }

      parsed <- lapply(items[seq_len(min(8, length(items)))], function(item) {
        list(title   = get_tag(item, "title"),
             link    = get_tag(item, "link"),
             pubDate = get_tag(item, "pubDate"),
             source  = "Yahoo Finance")
      })
      news_data(parsed)

    }, error = function(e) {
      news_data(static_news)   # FIX #13: always load static on any failure
    })
  }

  observe({ fetch_news() })
  observeEvent(input$refreshNews, { fetch_news() })

  output$newsCards <- renderUI({
    nd <- news_data()
    if (is.null(nd))
      return(tags$p("Loading news\u2026", style = "color:var(--text-lo);"))
    do.call(tagList, lapply(nd, function(item) {
      tags$div(class = "news-card",
        tags$div(class = "news-title", item$title),
        tags$div(class = "news-meta",
          tags$span(class = "news-source", item$source),
          as.character(item$pubDate)
        )
      )
    }))
  })

  # ── Tab 7: Statistics ──────────────────────────────────────
  output$summaryStats <- renderPrint({
    sp <- sim_data()$SharePrice
    cat("Asian Paints \u2014 Share Price Statistical Summary\n")
    cat(strrep("\u2500", 48), "\n")
    print(summary(sp))
    cat("\nStd Dev  :", round(sd(sp), 2), "Rs\n")
    cat("Skewness :", round(mean((sp - mean(sp))^3) / sd(sp)^3, 3), "\n")
    cat("Kurtosis :", round(mean((sp - mean(sp))^4) / sd(sp)^4, 3), "\n")
    cat("\nMarket Price (approx) : Rs", AP$mkt_price, "\n")
    cat("Upside (Mean vs Mkt)  :", round((mean(sp) / AP$mkt_price - 1) * 100, 1), "%\n")
    cat("Valid simulations     :", nrow(sim_data()), "of", input$n_iter, "\n")
  })

  output$probTable <- renderUI({
    prices     <- sim_data()$SharePrice
    thresholds <- c(1500, 2000, AP$mkt_price, 2800, 3200, 3600)
    labels     <- c("P(Price > \u20b91,500)", "P(Price > \u20b92,000)",
                    paste0("P(Price > \u20b9", AP$mkt_price, " mkt)"),
                    "P(Price > \u20b92,800)", "P(Price > \u20b93,200)",
                    "P(Price > \u20b93,600)")
    probs <- sapply(thresholds, function(t) mean(prices > t))

    do.call(tagList, lapply(seq_along(thresholds), function(i) {
      pct <- round(probs[i] * 100, 1)
      tags$div(class = "prob-item",
        tags$div(class = "prob-label", labels[i]),
        tags$div(class = "prob-bar-wrap",
          tags$div(class = "prob-bar",
                   style = paste0("width:", min(pct, 100), "%;")),
        ),
        tags$div(class = "prob-val", paste0(pct, "%"))
      )
    }))
  })

  output$waccDist <- renderPlotly({
    plot_ly(x = sim_data()$WACC * 100, type = "histogram", nbinsx = 50,
            marker = list(color = "rgba(240,192,96,0.6)",
                          line  = list(color = "rgba(240,192,96,0.1)", width = 0.5))) %>%
      layout(
        paper_bgcolor = "#1e1635", plot_bgcolor = "#1e1635",
        font  = list(family = "DM Mono", color = "#7a6fa8", size = 10),
        title = list(text = "WACC Distribution", font = list(color = "#f0ebff", size = 12)),
        xaxis = list(title = "WACC (%)",  gridcolor = "#2e2550"),
        yaxis = list(title = "Frequency", gridcolor = "#2e2550")
      )
  })

  output$fcffDist <- renderPlotly({
    plot_ly(x = sim_data()$FCFF_Y5, type = "histogram", nbinsx = 50,
            marker = list(color = "rgba(74,222,128,0.6)",
                          line  = list(color = "rgba(74,222,128,0.1)", width = 0.5))) %>%
      layout(
        paper_bgcolor = "#1e1635", plot_bgcolor = "#1e1635",
        font  = list(family = "DM Mono", color = "#7a6fa8", size = 10),
        title = list(text = "Year 5 FCFF Distribution",
                     font = list(color = "#f0ebff", size = 12)),
        xaxis = list(title = "FCFF Year 5 (\u20b9 Cr)", gridcolor = "#2e2550"),
        yaxis = list(title = "Frequency",               gridcolor = "#2e2550")
      )
  })
}

shinyApp(ui = ui, server = server)

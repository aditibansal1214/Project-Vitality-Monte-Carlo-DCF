# ============================================================
#  PROJECT VITALITY — Premium Monte Carlo DCF Dashboard
#  Target: PulsePoint AI  |  Acquirer: Global Health Systems
# ============================================================

library(shiny)
library(triangle)
library(ggplot2)
library(dplyr)
library(scales)
library(DT)
library(plotly)

# ============================================================
# CONSTANTS
# ============================================================
REV_0     <- 50
TAX_RATE  <- 0.21
DA_PCT    <- 0.04
CAPEX_PCT <- 0.08
NWC_PCT   <- 0.03
RF        <- 0.042
MRP       <- 0.055
RD        <- 0.07
W_D       <- 0.15
W_E       <- 0.85
NET_DEBT  <- 15
SHARES    <- 5

run_dcf <- function(rev_growth, ebit_margin, beta, pgr) {
  ke   <- RF + beta * MRP
  wacc <- W_E * ke + W_D * RD * (1 - TAX_RATE)
  revs  <- REV_0 * (1 + rev_growth)^(1:5)
  ebit  <- revs * ebit_margin
  nopat <- ebit * (1 - TAX_RATE)
  da    <- revs * DA_PCT
  capex <- revs * CAPEX_PCT
  nwc   <- revs * NWC_PCT
  fcff  <- nopat + da - capex - nwc
  df    <- 1 / (1 + wacc)^(1:5)
  pv    <- fcff * df
  tv    <- fcff[5] * (1 + pgr) / (wacc - pgr)
  pv_tv <- tv * df[5]
  ev    <- sum(pv) + pv_tv
  eq    <- ev - NET_DEBT
  sp    <- eq / SHARES
  list(cf_table=data.frame(
    Year=paste0("Y",1:5), Revenue=round(revs,2), EBIT=round(ebit,2),
    NOPAT=round(nopat,2), DA=round(da,2), CapEx=round(capex,2),
    dNWC=round(nwc,2), FCFF=round(fcff,2), PV_Factor=round(df,4), PV_FCFF=round(pv,2)
  ), wacc=wacc, ke=ke, pv_fcff=sum(pv), tv=tv, pv_tv=pv_tv, ev=ev, eq_val=eq, sp=sp)
}

# ============================================================
# UI
# ============================================================
ui <- fluidPage(
  tags$head(
    tags$style(HTML('
      @import url("https://fonts.googleapis.com/css2?family=Syne:wght@400;600;700;800&family=DM+Mono:wght@300;400;500&family=DM+Sans:wght@300;400;500&display=swap");

      :root {
        --bg:       #03070f;
        --bg2:      #060d1a;
        --bg3:      #091222;
        --border:   rgba(0,200,255,0.08);
        --border2:  rgba(0,200,255,0.18);
        --cyan:     #00c8ff;
        --cyan2:    #00e5ff;
        --green:    #00ff9d;
        --amber:    #ffb800;
        --red:      #ff4d6d;
        --purple:   #bf6bff;
        --text:     #a8c0d6;
        --texthi:   #e8f4ff;
        --textlo:   #3a5470;
      }

      *, *::before, *::after { box-sizing: border-box; margin: 0; padding: 0; }

      body {
        background: var(--bg);
        color: var(--text);
        font-family: "DM Sans", sans-serif;
        min-height: 100vh;
        overflow-x: hidden;
      }

      /* animated grid background */
      body::before {
        content: "";
        position: fixed; inset: 0;
        background-image:
          linear-gradient(rgba(0,200,255,0.03) 1px, transparent 1px),
          linear-gradient(90deg, rgba(0,200,255,0.03) 1px, transparent 1px);
        background-size: 40px 40px;
        pointer-events: none; z-index: 0;
      }
      body::after {
        content: "";
        position: fixed; inset: 0;
        background: radial-gradient(ellipse 80% 50% at 50% -10%, rgba(0,200,255,0.07) 0%, transparent 70%);
        pointer-events: none; z-index: 0;
      }

      /* ====== HEADER ====== */
      .hdr {
        position: relative; z-index: 10;
        padding: 0 36px;
        height: 64px;
        display: flex; align-items: center; justify-content: space-between;
        border-bottom: 1px solid var(--border2);
        background: linear-gradient(180deg, rgba(0,200,255,0.04) 0%, transparent 100%);
        backdrop-filter: blur(20px);
      }
      .hdr-left { display: flex; align-items: center; gap: 20px; }
      .hdr-logo {
        font-family: "Syne", sans-serif;
        font-size: 15px; font-weight: 800;
        color: var(--cyan2);
        letter-spacing: 3px;
        text-transform: uppercase;
        display: flex; align-items: center; gap: 10px;
      }
      .hdr-logo-icon {
        width: 28px; height: 28px;
        background: linear-gradient(135deg, var(--cyan), var(--purple));
        border-radius: 6px;
        display: flex; align-items: center; justify-content: center;
        font-size: 14px;
        box-shadow: 0 0 16px rgba(0,200,255,0.4);
        animation: pulse-glow 3s ease-in-out infinite;
      }
      @keyframes pulse-glow {
        0%,100% { box-shadow: 0 0 16px rgba(0,200,255,0.4); }
        50%      { box-shadow: 0 0 28px rgba(0,200,255,0.7), 0 0 50px rgba(0,200,255,0.2); }
      }
      .hdr-divider {
        width: 1px; height: 24px;
        background: var(--border2);
      }
      .hdr-sub {
        font-family: "DM Mono", monospace;
        font-size: 10px; color: var(--textlo);
        letter-spacing: 1px;
        line-height: 1.6;
      }
      .hdr-sub span { color: var(--cyan); }
      .hdr-right { display: flex; gap: 8px; align-items: center; }
      .chip {
        font-family: "DM Mono", monospace;
        font-size: 9px; letter-spacing: 1.5px;
        text-transform: uppercase;
        padding: 4px 10px; border-radius: 4px;
        border: 1px solid;
      }
      .chip-cyan  { color: var(--cyan);  border-color: rgba(0,200,255,0.25);  background: rgba(0,200,255,0.06); }
      .chip-green { color: var(--green); border-color: rgba(0,255,157,0.25);  background: rgba(0,255,157,0.06); }
      .chip-amber { color: var(--amber); border-color: rgba(255,184,0,0.25);  background: rgba(255,184,0,0.06); }

      /* ====== LAYOUT ====== */
      .body-wrap {
        position: relative; z-index: 1;
        display: flex; min-height: calc(100vh - 64px);
      }

      /* ====== SIDEBAR ====== */
      .sb {
        width: 260px; flex-shrink: 0;
        background: var(--bg2);
        border-right: 1px solid var(--border);
        padding: 24px 18px 40px;
        overflow-y: auto;
        display: flex; flex-direction: column; gap: 6px;
      }
      .sb::-webkit-scrollbar { width: 3px; }
      .sb::-webkit-scrollbar-thumb { background: var(--border2); border-radius: 2px; }

      .sb-group {
        background: var(--bg3);
        border: 1px solid var(--border);
        border-radius: 10px;
        padding: 14px 14px 10px;
        margin-bottom: 6px;
      }
      .sb-group-title {
        font-family: "DM Mono", monospace;
        font-size: 8px; font-weight: 500;
        text-transform: uppercase; letter-spacing: 2.5px;
        color: var(--cyan);
        margin-bottom: 12px;
        padding-bottom: 8px;
        border-bottom: 1px solid var(--border);
        display: flex; align-items: center; gap: 6px;
      }
      .sb-group-title::before {
        content: ""; width: 4px; height: 4px;
        background: var(--cyan); border-radius: 50%;
        box-shadow: 0 0 6px var(--cyan);
      }

      /* slider overrides */
      .irs--shiny .irs-bar {
        background: linear-gradient(90deg, var(--cyan), var(--purple)) !important;
        border-top-color: transparent !important; border-bottom-color: transparent !important;
        height: 3px !important;
      }
      .irs--shiny .irs-line { background: rgba(0,200,255,0.1) !important; height: 3px !important; }
      .irs--shiny .irs-handle {
        background: var(--bg) !important;
        border: 2px solid var(--cyan) !important;
        box-shadow: 0 0 8px rgba(0,200,255,0.5) !important;
        width: 14px !important; height: 14px !important;
        top: 21px !important;
      }
      .irs--shiny .irs-single {
        background: rgba(0,200,255,0.15) !important;
        border: 1px solid rgba(0,200,255,0.3) !important;
        color: var(--cyan) !important;
        font-family: "DM Mono", monospace !important;
        font-size: 10px !important;
        border-radius: 4px !important;
      }
      .irs--shiny .irs-min, .irs--shiny .irs-max {
        background: transparent !important;
        color: var(--textlo) !important;
        font-family: "DM Mono", monospace !important;
        font-size: 9px !important;
      }
      .irs--shiny .irs-grid-text { color: var(--textlo) !important; font-size: 8px !important; }

      label {
        color: var(--textlo) !important;
        font-size: 10px !important;
        font-family: "DM Mono", monospace !important;
        letter-spacing: 0.5px !important;
        margin-bottom: 2px !important;
      }
      .form-control {
        background: var(--bg) !important;
        border: 1px solid var(--border2) !important;
        color: var(--cyan) !important;
        border-radius: 6px !important;
        font-family: "DM Mono", monospace !important;
        font-size: 11px !important;
        height: 32px !important;
      }

      /* RUN BUTTON */
      #runSim {
        width: 100%; margin-top: 4px;
        background: linear-gradient(135deg, #003d5c, #005f8a);
        border: 1px solid rgba(0,200,255,0.4);
        color: var(--cyan2);
        font-family: "Syne", sans-serif;
        font-size: 11px; font-weight: 700;
        letter-spacing: 3px; text-transform: uppercase;
        padding: 12px; border-radius: 8px;
        cursor: pointer;
        transition: all 0.3s ease;
        position: relative; overflow: hidden;
      }
      #runSim::before {
        content: "";
        position: absolute; inset: 0;
        background: linear-gradient(135deg, rgba(0,200,255,0.1), rgba(191,107,255,0.1));
        opacity: 0; transition: opacity 0.3s;
      }
      #runSim:hover { 
        border-color: var(--cyan);
        box-shadow: 0 0 20px rgba(0,200,255,0.3), 0 0 40px rgba(0,200,255,0.1);
        transform: translateY(-1px);
      }
      #runSim:hover::before { opacity: 1; }

      /* constants display */
      .const-grid {
        display: grid; grid-template-columns: 1fr 1fr;
        gap: 4px; margin-top: 4px;
      }
      .const-item {
        background: var(--bg); border: 1px solid var(--border);
        border-radius: 5px; padding: 6px 8px;
      }
      .const-label {
        font-family: "DM Mono", monospace;
        font-size: 8px; color: var(--textlo);
        text-transform: uppercase; letter-spacing: 0.5px;
      }
      .const-val {
        font-family: "DM Mono", monospace;
        font-size: 11px; font-weight: 500;
        color: var(--texthi); margin-top: 1px;
      }

      /* ====== MAIN ====== */
      .main {
        flex: 1; min-width: 0;
        padding: 20px 24px 40px;
        display: flex; flex-direction: column; gap: 16px;
      }

      /* ====== KPI ROW ====== */
      .kpi-row {
        display: grid;
        grid-template-columns: repeat(6, 1fr);
        gap: 10px;
      }
      .kpi {
        background: var(--bg2);
        border: 1px solid var(--border);
        border-radius: 10px;
        padding: 14px 14px 12px;
        position: relative; overflow: hidden;
        transition: transform 0.2s, border-color 0.2s;
        cursor: default;
      }
      .kpi::before {
        content: ""; position: absolute;
        top: 0; left: 0; right: 0; height: 2px;
      }
      .kpi:hover { transform: translateY(-3px); border-color: var(--border2); }
      .kpi-c::before  { background: linear-gradient(90deg, var(--cyan), transparent); }
      .kpi-g::before  { background: linear-gradient(90deg, var(--green), transparent); }
      .kpi-a::before  { background: linear-gradient(90deg, var(--amber), transparent); }
      .kpi-r::before  { background: linear-gradient(90deg, var(--red), transparent); }
      .kpi-p::before  { background: linear-gradient(90deg, var(--purple), transparent); }
      .kpi-label {
        font-family: "DM Mono", monospace;
        font-size: 8px; text-transform: uppercase;
        letter-spacing: 1.5px; color: var(--textlo);
        margin-bottom: 6px;
      }
      .kpi-val {
        font-family: "Syne", sans-serif;
        font-size: 22px; font-weight: 700;
        color: var(--texthi); line-height: 1;
      }
      .kpi-c .kpi-val  { color: var(--cyan); }
      .kpi-g .kpi-val  { color: var(--green); }
      .kpi-a .kpi-val  { color: var(--amber); }
      .kpi-r .kpi-val  { color: var(--red); }
      .kpi-p .kpi-val  { color: var(--purple); }
      .kpi-sub {
        font-family: "DM Mono", monospace;
        font-size: 9px; color: var(--textlo);
        margin-top: 4px;
      }
      /* glow orb behind kpi */
      .kpi::after {
        content: ""; position: absolute;
        width: 60px; height: 60px; border-radius: 50%;
        right: -10px; bottom: -20px;
        filter: blur(20px); opacity: 0.15;
      }
      .kpi-c::after { background: var(--cyan); }
      .kpi-g::after { background: var(--green); }
      .kpi-a::after { background: var(--amber); }
      .kpi-r::after { background: var(--red); }
      .kpi-p::after { background: var(--purple); }

      /* ====== TABS ====== */
      .nav-tabs {
        border-bottom: 1px solid var(--border2) !important;
        display: flex; gap: 0;
      }
      .nav-tabs > li > a {
        color: var(--textlo) !important;
        background: transparent !important;
        border: none !important;
        border-bottom: 2px solid transparent !important;
        font-family: "Syne", sans-serif !important;
        font-size: 11px !important; font-weight: 600 !important;
        letter-spacing: 1.5px !important; text-transform: uppercase !important;
        padding: 10px 18px !important;
        border-radius: 0 !important;
        transition: color 0.2s !important;
      }
      .nav-tabs > li.active > a,
      .nav-tabs > li > a:hover {
        color: var(--cyan2) !important;
        background: transparent !important;
        border-bottom: 2px solid var(--cyan2) !important;
      }
      .tab-content { padding-top: 16px; }

      /* ====== PANELS ====== */
      .panel {
        background: var(--bg2);
        border: 1px solid var(--border);
        border-radius: 12px; padding: 18px;
        margin-bottom: 12px;
        position: relative; overflow: hidden;
      }
      .panel::before {
        content: ""; position: absolute;
        top: 0; left: 20px; right: 20px; height: 1px;
        background: linear-gradient(90deg, transparent, rgba(0,200,255,0.2), transparent);
      }
      .panel-hdr {
        display: flex; align-items: center;
        justify-content: space-between;
        margin-bottom: 14px;
      }
      .panel-title {
        font-family: "DM Mono", monospace;
        font-size: 9px; text-transform: uppercase;
        letter-spacing: 2px; color: var(--textlo);
        display: flex; align-items: center; gap: 8px;
      }
      .panel-title::before {
        content: ""; width: 3px; height: 3px;
        background: var(--cyan); border-radius: 50%;
        box-shadow: 0 0 4px var(--cyan);
      }

      /* ====== EQUITY BRIDGE ====== */
      .bridge { display: flex; flex-direction: column; gap: 3px; }
      .br {
        display: flex; justify-content: space-between; align-items: center;
        padding: 9px 12px; border-radius: 6px;
        font-family: "DM Mono", monospace; font-size: 11px;
        transition: background 0.15s;
      }
      .br:hover { filter: brightness(1.1); }
      .br-add  { background: rgba(0,255,157,0.05); color: #00ff9d; border-left: 2px solid rgba(0,255,157,0.3); }
      .br-sub  { background: rgba(255,77,109,0.05); color: #ff4d6d; border-left: 2px solid rgba(255,77,109,0.3); }
      .br-tot  {
        background: rgba(0,200,255,0.07);
        color: var(--cyan2); font-weight: 500;
        border: 1px solid rgba(0,200,255,0.2);
        border-radius: 8px; margin: 4px 0;
        font-size: 12px;
      }
      .br-neu  { color: var(--textlo); padding: 6px 12px; font-size: 10px; }
      .bridge-meta {
        margin-top: 10px; padding-top: 10px;
        border-top: 1px solid var(--border);
        display: grid; grid-template-columns: 1fr 1fr 1fr;
        gap: 6px;
      }
      .bm-item {
        text-align: center;
        font-family: "DM Mono", monospace;
      }
      .bm-label { font-size: 8px; color: var(--textlo); text-transform: uppercase; letter-spacing: 1px; }
      .bm-val   { font-size: 13px; color: var(--cyan); font-weight: 500; margin-top: 2px; }

      /* ====== STATS BOX ====== */
      .stats-pre {
        font-family: "DM Mono", monospace;
        font-size: 11px; color: var(--text);
        line-height: 2; white-space: pre-wrap;
        background: var(--bg3); border: 1px solid var(--border);
        border-radius: 8px; padding: 14px 16px;
      }

      /* ====== SCENARIO TABLE ====== */
      .shiny-html-output table {
        width: 100%; border-collapse: collapse;
        font-family: "DM Mono", monospace; font-size: 11px;
      }
      .shiny-html-output table th {
        background: var(--bg3); color: var(--cyan);
        padding: 10px 14px; text-align: center;
        font-size: 8px; text-transform: uppercase;
        letter-spacing: 1.5px;
        border-bottom: 1px solid var(--border2);
      }
      .shiny-html-output table td {
        padding: 9px 14px; text-align: center;
        color: var(--text);
        border-bottom: 1px solid var(--border);
      }
      .shiny-html-output table tr:hover td {
        background: rgba(0,200,255,0.03);
        color: var(--texthi);
      }

      /* ====== DATATABLE ====== */
      .dataTables_wrapper { color: var(--text); font-size: 11px; }
      table.dataTable { background: transparent !important; font-family: "DM Mono", monospace; }
      table.dataTable thead th {
        background: var(--bg3) !important; color: var(--cyan) !important;
        border-bottom: 1px solid var(--border2) !important;
        font-size: 9px; text-transform: uppercase; letter-spacing: 1px;
        padding: 9px 10px !important;
      }
      table.dataTable tbody tr { background: transparent !important; border-bottom: 1px solid var(--border) !important; }
      table.dataTable tbody tr:hover td { background: rgba(0,200,255,0.04) !important; }
      table.dataTable tbody td { padding: 8px 10px !important; color: var(--text); border: none !important; }
      .dataTables_info, .dataTables_length, .dataTables_filter, .dataTables_paginate {
        color: var(--textlo) !important; font-size: 10px !important; font-family: "DM Mono", monospace !important;
      }

      /* decision table row colors */
      .rec-under  { color: #00ff9d !important; font-weight: 500; }
      .rec-fair   { color: var(--cyan) !important; }
      .rec-margin { color: var(--amber) !important; }
      .rec-syn    { color: #ff9500 !important; }
      .rec-hi     { color: var(--red) !important; }
      .rec-rej    { color: #ff0055 !important; font-weight: 700; }

      /* ====== NOTIFICATION ====== */
      .shiny-notification {
        background: var(--bg2) !important;
        border-left: 3px solid var(--cyan) !important;
        color: var(--cyan) !important;
        font-family: "DM Mono", monospace !important;
        font-size: 11px !important;
        border-radius: 8px !important;
      }

      /* scrollbar global */
      ::-webkit-scrollbar { width: 4px; height: 4px; }
      ::-webkit-scrollbar-track { background: var(--bg); }
      ::-webkit-scrollbar-thumb { background: var(--border2); border-radius: 2px; }

      @media (max-width: 900px) {
        .body-wrap { flex-direction: column; }
        .sb { width: 100%; }
        .kpi-row { grid-template-columns: repeat(3,1fr); }
      }
    '))
  ),
  
  # ===== HEADER =====
  tags$div(class="hdr",
           tags$div(class="hdr-left",
                    tags$div(class="hdr-logo",
                             tags$div(class="hdr-logo-icon", "⚡"),
                             "Project Vitality"
                    ),
                    tags$div(class="hdr-divider"),
                    tags$div(class="hdr-sub",
                             "PulsePoint AI Acquisition", tags$br(),
                             tags$span("Global Health Systems"), " | M&A Valuation Engine"
                    )
           ),
           tags$div(class="hdr-right",
                    tags$span(class="chip chip-cyan",  "HealthTech AI"),
                    tags$span(class="chip chip-green", "Cardiac Monitoring"),
                    tags$span(class="chip chip-amber", "10,000 Simulations")
           )
  ),
  
  tags$div(class="body-wrap",
           
           # ===== SIDEBAR =====
           tags$div(class="sb",
                    
                    tags$div(class="sb-group",
                             tags$div(class="sb-group-title", "Revenue Growth"),
                             sliderInput("rev_mean", "Mean", min=5,  max=40, value=20, step=1, post="%"),
                             sliderInput("rev_sd",   "σ Std Dev", min=1, max=15, value=5, step=0.5, post="%")
                    ),
                    
                    tags$div(class="sb-group",
                             tags$div(class="sb-group-title", "EBIT Margin — Triangular"),
                             sliderInput("ebit_min",  "Floor",  min=5,  max=18, value=10, step=1, post="%"),
                             sliderInput("ebit_mode", "Mode",   min=10, max=25, value=15, step=1, post="%"),
                             sliderInput("ebit_max",  "Ceiling",min=15, max=35, value=22, step=1, post="%")
                    ),
                    
                    tags$div(class="sb-group",
                             tags$div(class="sb-group-title", "Beta — Uniform"),
                             sliderInput("beta_min", "Min β", min=0.8,  max=1.4, value=1.20, step=0.05),
                             sliderInput("beta_max", "Max β", min=1.3,  max=2.2, value=1.70, step=0.05)
                    ),
                    
                    tags$div(class="sb-group",
                             tags$div(class="sb-group-title", "Perpetuity Growth"),
                             sliderInput("pgr_mean", "Mean", min=1,   max=5,   value=3.0, step=0.1, post="%"),
                             sliderInput("pgr_sd",   "σ",   min=0.1, max=2,   value=0.6, step=0.1, post="%")
                    ),
                    
                    tags$div(class="sb-group",
                             tags$div(class="sb-group-title", "Engine"),
                             numericInput("n_sim", "Iterations", value=10000, min=1000, max=100000, step=1000),
                             actionButton("runSim", "▶  EXECUTE SIMULATION")
                    ),
                    
                    tags$div(class="sb-group",
                             tags$div(class="sb-group-title", "Deal Constants"),
                             tags$div(class="const-grid",
                                      tags$div(class="const-item", tags$div(class="const-label","Yr-0 Rev"),  tags$div(class="const-val","$50M")),
                                      tags$div(class="const-item", tags$div(class="const-label","Tax"),       tags$div(class="const-val","21%")),
                                      tags$div(class="const-item", tags$div(class="const-label","Net Debt"),  tags$div(class="const-val","$15M")),
                                      tags$div(class="const-item", tags$div(class="const-label","Shares"),    tags$div(class="const-val","5M")),
                                      tags$div(class="const-item", tags$div(class="const-label","Rf"),        tags$div(class="const-val","4.2%")),
                                      tags$div(class="const-item", tags$div(class="const-label","MRP"),       tags$div(class="const-val","5.5%")),
                                      tags$div(class="const-item", tags$div(class="const-label","Rd"),        tags$div(class="const-val","7.0%")),
                                      tags$div(class="const-item", tags$div(class="const-label","GHS Fund"),  tags$div(class="const-val","$1.5B"))
                             )
                    )
           ),
           
           # ===== MAIN =====
           tags$div(class="main",
                    
                    # KPI ROW
                    tags$div(class="kpi-row",
                             tags$div(class="kpi kpi-c",
                                      tags$div(class="kpi-label","Base WACC"),
                                      tags$div(class="kpi-val", uiOutput("kpi_wacc")),
                                      tags$div(class="kpi-sub","cost of capital")),
                             tags$div(class="kpi kpi-g",
                                      tags$div(class="kpi-label","Base Share Price"),
                                      tags$div(class="kpi-val", uiOutput("kpi_sp")),
                                      tags$div(class="kpi-sub","static DCF")),
                             tags$div(class="kpi kpi-a",
                                      tags$div(class="kpi-label","MC Median Price"),
                                      tags$div(class="kpi-val", uiOutput("kpi_median")),
                                      tags$div(class="kpi-sub","monte carlo")),
                             tags$div(class="kpi kpi-p",
                                      tags$div(class="kpi-label","Enterprise Value"),
                                      tags$div(class="kpi-val", uiOutput("kpi_ev")),
                                      tags$div(class="kpi-sub","base case EV")),
                             tags$div(class="kpi kpi-r",
                                      tags$div(class="kpi-label","P(Price < $9.62)"),
                                      tags$div(class="kpi-val", uiOutput("kpi_prob_low")),
                                      tags$div(class="kpi-sub","downside risk")),
                             tags$div(class="kpi kpi-g",
                                      tags$div(class="kpi-label","P(Price > $15)"),
                                      tags$div(class="kpi-val", uiOutput("kpi_prob_high")),
                                      tags$div(class="kpi-sub","upside probability"))
                    ),
                    
                    # TABS
                    tabsetPanel(id="tabs",
                                
                                # TAB 1 — MONTE CARLO
                                tabPanel("Monte Carlo",
                                         tags$div(class="panel",
                                                  tags$div(class="panel-hdr",
                                                           tags$div(class="panel-title","Share Price Distribution — Simulated Outcomes")
                                                  ),
                                                  plotlyOutput("histPlot", height="320px")
                                         ),
                                         fluidRow(
                                           column(6, tags$div(class="panel",
                                                              tags$div(class="panel-title","Cumulative Probability (CDF)"),
                                                              plotlyOutput("cdfPlot", height="250px")
                                           )),
                                           column(6, tags$div(class="panel",
                                                              tags$div(class="panel-title","Percentile Fan Chart"),
                                                              plotlyOutput("fanPlot", height="250px")
                                           ))
                                         )
                                ),
                                
                                # TAB 2 — BASE CASE DCF
                                tabPanel("Base Case DCF",
                                         fluidRow(
                                           column(7, tags$div(class="panel",
                                                              tags$div(class="panel-title","5-Year FCFF Projection Table"),
                                                              DTOutput("cfTable")
                                           )),
                                           column(5, tags$div(class="panel",
                                                              tags$div(class="panel-title","Equity Value Bridge"),
                                                              uiOutput("equityBridge")
                                           ))
                                         ),
                                         tags$div(class="panel",
                                                  tags$div(class="panel-title","FCFF Component Waterfall by Year"),
                                                  plotlyOutput("waterfallPlot", height="270px")
                                         )
                                ),
                                
                                # TAB 3 — SENSITIVITY
                                tabPanel("Sensitivity",
                                         fluidRow(
                                           column(6, tags$div(class="panel",
                                                              tags$div(class="panel-title","WACC × PGR Heatmap"),
                                                              plotlyOutput("sensPlot1", height="290px")
                                           )),
                                           column(6, tags$div(class="panel",
                                                              tags$div(class="panel-title","Revenue Growth × EBIT Margin Heatmap"),
                                                              plotlyOutput("sensPlot2", height="290px")
                                           ))
                                         ),
                                         tags$div(class="panel",
                                                  tags$div(class="panel-title","Tornado — Variable Impact on Share Price"),
                                                  plotlyOutput("tornadoPlot", height="260px")
                                         )
                                ),
                                
                                # TAB 4 — SCENARIOS
                                tabPanel("Scenarios",
                                         tags$div(class="panel",
                                                  tags$div(class="panel-title","Bear / Base / Bull Scenario Matrix"),
                                                  tableOutput("scenarioTable")
                                         ),
                                         tags$div(class="panel",
                                                  tags$div(class="panel-title","Scenario Share Price Comparison"),
                                                  plotlyOutput("scenarioBar", height="280px")
                                         )
                                ),
                                
                                # TAB 5 — DISTRIBUTIONS
                                tabPanel("Distributions",
                                         fluidRow(
                                           column(4, tags$div(class="panel",
                                                              tags$div(class="panel-title","WACC Distribution"),
                                                              plotlyOutput("waccDist", height="220px")
                                           )),
                                           column(4, tags$div(class="panel",
                                                              tags$div(class="panel-title","Year-5 FCFF Distribution"),
                                                              plotlyOutput("fcffDist", height="220px")
                                           )),
                                           column(4, tags$div(class="panel",
                                                              tags$div(class="panel-title","Enterprise Value Distribution"),
                                                              plotlyOutput("evDist", height="220px")
                                           ))
                                         ),
                                         tags$div(class="panel",
                                                  tags$div(class="panel-title","Full Statistical Summary"),
                                                  tags$div(class="stats-pre", verbatimTextOutput("summaryStats"))
                                         )
                                ),
                                
                                # TAB 6 — GHS DECISION
                                tabPanel("GHS Decision",
                                         fluidRow(
                                           column(6, tags$div(class="panel",
                                                              tags$div(class="panel-title","Bid Price — Probability of Overpaying"),
                                                              plotlyOutput("bidProbPlot", height="290px")
                                           )),
                                           column(6, tags$div(class="panel",
                                                              tags$div(class="panel-title","Required Synergies to Justify Premium"),
                                                              plotlyOutput("synergyPlot", height="290px")
                                           ))
                                         ),
                                         tags$div(class="panel",
                                                  tags$div(class="panel-title","GHS Bid Decision Matrix"),
                                                  tableOutput("decisionTable")
                                         )
                                )
                    )
           )
  )
)

# ============================================================
# PLOT THEME HELPER
# ============================================================
pt <- function() {
  list(
    paper_bgcolor = "rgba(0,0,0,0)",
    plot_bgcolor  = "rgba(0,0,0,0)",
    font = list(family="DM Mono", color="#3a5470", size=10),
    margin = list(l=50, r=16, t=10, b=46)
  )
}
ax <- function(title="") {
  list(title=title, gridcolor="rgba(0,200,255,0.05)",
       zeroline=FALSE, color="#3a5470",
       linecolor="rgba(0,200,255,0.1)")
}

# ============================================================
# SERVER
# ============================================================
server <- function(input, output, session) {
  
  sim_data <- eventReactive(input$runSim, {
    n  <- input$n_sim
    rg <- rnorm(n, input$rev_mean/100,  input$rev_sd/100)
    em <- rtriangle(n, input$ebit_min/100, input$ebit_max/100, input$ebit_mode/100)
    bt <- runif(n, input$beta_min, input$beta_max)
    pg <- rnorm(n, input$pgr_mean/100, input$pgr_sd/100)
    results <- mapply(function(r,e,b,p) {
      tryCatch({
        ke   <- RF + b*MRP
        wacc <- W_E*ke + W_D*RD*(1-TAX_RATE)
        if(wacc<=p) return(rep(NA,5))
        revs <- REV_0*(1+r)^(1:5)
        fcff <- revs*e*(1-TAX_RATE) + revs*DA_PCT - revs*CAPEX_PCT - revs*NWC_PCT
        df   <- 1/(1+wacc)^(1:5)
        pv   <- sum(fcff*df)
        tv   <- fcff[5]*(1+p)/(wacc-p)
        ev   <- pv + tv/(1+wacc)^5
        eq   <- ev - NET_DEBT
        c(wacc, fcff[5], ev, eq, eq/SHARES)
      }, error=function(e) rep(NA,5))
    }, rg, em, bt, pg)
    df <- as.data.frame(t(results))
    names(df) <- c("WACC","FCFF_Y5","EV","EquityVal","SharePrice")
    na.omit(df)
  }, ignoreNULL=FALSE)
  
  base_case <- reactive({
    run_dcf(input$rev_mean/100, input$ebit_mode/100,
            (input$beta_min+input$beta_max)/2, input$pgr_mean/100)
  })
  
  # KPIs
  output$kpi_wacc      <- renderUI(tags$span(percent(base_case()$wacc, 0.01)))
  output$kpi_sp        <- renderUI(tags$span(dollar(base_case()$sp, 0.01)))
  output$kpi_ev        <- renderUI(tags$span(paste0("$",round(base_case()$ev,1),"M")))
  output$kpi_median    <- renderUI(tags$span(dollar(median(sim_data()$SharePrice,na.rm=TRUE),0.01)))
  output$kpi_prob_low  <- renderUI(tags$span(percent(mean(sim_data()$SharePrice<9.62,na.rm=TRUE),0.1)))
  output$kpi_prob_high <- renderUI(tags$span(percent(mean(sim_data()$SharePrice>15,na.rm=TRUE),0.1)))
  
  # ---- HISTOGRAM ----
  output$histPlot <- renderPlotly({
    sp  <- sim_data()$SharePrice
    p5  <- quantile(sp,.05,na.rm=TRUE)
    p95 <- quantile(sp,.95,na.rm=TRUE)
    med <- median(sp,na.rm=TRUE)
    bc  <- base_case()$sp
    th  <- pt()
    plot_ly() %>%
      add_histogram(x=sp, nbinsx=90,
                    marker=list(color="rgba(0,200,255,0.25)",
                                line=list(color="rgba(0,200,255,0.5)",width=0.4))) %>%
      layout(
        paper_bgcolor=th$paper_bgcolor, plot_bgcolor=th$plot_bgcolor,
        font=th$font, margin=th$margin,
        xaxis=ax("Share Price  ($)"),
        yaxis=ax("Frequency"),
        showlegend=FALSE,
        shapes=list(
          list(type="line",x0=p5, x1=p5, y0=0,y1=1,yref="paper",
               line=list(color="#ff4d6d",dash="dot",width=1.5)),
          list(type="line",x0=p95,x1=p95,y0=0,y1=1,yref="paper",
               line=list(color="#00ff9d",dash="dot",width=1.5)),
          list(type="line",x0=med,x1=med,y0=0,y1=1,yref="paper",
               line=list(color="#ffb800",width=2)),
          list(type="line",x0=bc, x1=bc, y0=0,y1=1,yref="paper",
               line=list(color="#bf6bff",dash="dash",width=2))
        ),
        annotations=list(
          list(x=p5, y=.92,yref="paper",text="P5",   showarrow=FALSE,
               font=list(color="#ff4d6d",size=9,family="DM Mono"),xanchor="right"),
          list(x=p95,y=.92,yref="paper",text="P95",  showarrow=FALSE,
               font=list(color="#00ff9d",size=9,family="DM Mono"),xanchor="left"),
          list(x=med,y=.82,yref="paper",text="Median",showarrow=FALSE,
               font=list(color="#ffb800",size=9,family="DM Mono"),xanchor="left"),
          list(x=bc, y=.82,yref="paper",text="Base", showarrow=FALSE,
               font=list(color="#bf6bff",size=9,family="DM Mono"),xanchor="right")
        )
      )
  })
  
  # ---- CDF ----
  output$cdfPlot <- renderPlotly({
    sp  <- sort(sim_data()$SharePrice)
    cdf <- seq_along(sp)/length(sp)
    th  <- pt()
    plot_ly(x=sp,y=cdf,type="scatter",mode="lines",
            line=list(color="#00c8ff",width=2.5)) %>%
      layout(paper_bgcolor=th$paper_bgcolor, plot_bgcolor=th$plot_bgcolor,
             font=th$font, margin=th$margin,
             xaxis=ax("Share Price ($)"),
             yaxis=ax("Cumulative Probability") |> c(list(tickformat=".0%")),
             shapes=list(list(type="line",x0=9.62,x1=9.62,y0=0,y1=1,
                              yref="paper",line=list(color="#bf6bff",dash="dot",width=1.5))))
  })
  
  # ---- FAN ----
  output$fanPlot <- renderPlotly({
    sp   <- sim_data()$SharePrice
    pcts <- c(.05,.10,.25,.50,.75,.90,.95)
    vals <- quantile(sp,pcts,na.rm=TRUE)
    cols <- c("#ff4d6d","#ff7b45","#ffb800","#00c8ff","#00d4aa","#00ff9d","#00e564")
    th   <- pt()
    plot_ly(x=paste0("P",pcts*100), y=vals, type="bar",
            marker=list(color=cols,line=list(color="rgba(0,0,0,0.3)",width=0.5)),
            text=dollar(vals,.01), textposition="outside",
            textfont=list(color="#a8c0d6",size=10,family="DM Mono")) %>%
      layout(paper_bgcolor=th$paper_bgcolor, plot_bgcolor=th$plot_bgcolor,
             font=th$font, margin=th$margin,
             xaxis=ax("Percentile"), yaxis=ax("Share Price ($)"),
             showlegend=FALSE)
  })
  
  # ---- CF TABLE ----
  output$cfTable <- renderDT({
    datatable(base_case()$cf_table, rownames=FALSE,
              options=list(dom="t",pageLength=5,ordering=FALSE),
              class="compact")
  })
  
  # ---- EQUITY BRIDGE ----
  output$equityBridge <- renderUI({
    bc <- base_case()
    mk <- function(v) paste0("$",formatC(round(v,1),format="f",digits=1,big.mark=","),"M")
    tagList(
      tags$div(class="bridge",
               tags$div(class="br br-add", tags$span("+ PV of FCFF (Yr 1–5)"), tags$span(mk(bc$pv_fcff))),
               tags$div(class="br br-add", tags$span("+ PV of Terminal Value"),  tags$span(mk(bc$pv_tv))),
               tags$div(class="br br-tot", tags$span("= Enterprise Value"),       tags$span(mk(bc$ev))),
               tags$div(class="br br-sub", tags$span("— Net Debt"),               tags$span(mk(NET_DEBT))),
               tags$div(class="br br-tot", tags$span("= Equity Value"),           tags$span(mk(bc$eq_val))),
               tags$div(class="br br-neu", tags$span("÷ Shares Outstanding"),     tags$span("5.0 M")),
               tags$div(class="br br-tot", tags$span("= Intrinsic Share Price"),  tags$span(dollar(bc$sp,.01)))
      ),
      tags$div(class="bridge-meta",
               tags$div(class="bm-item",
                        tags$div(class="bm-label","Ke"),
                        tags$div(class="bm-val", percent(bc$ke,.01))),
               tags$div(class="bm-item",
                        tags$div(class="bm-label","WACC"),
                        tags$div(class="bm-val", percent(bc$wacc,.01))),
               tags$div(class="bm-item",
                        tags$div(class="bm-label","TV / EV"),
                        tags$div(class="bm-val", percent(bc$pv_tv/bc$ev,.1)))
      )
    )
  })
  
  # ---- WATERFALL ----
  output$waterfallPlot <- renderPlotly({
    tbl <- base_case()$cf_table; th <- pt()
    plot_ly() %>%
      add_bars(x=tbl$Year, y=tbl$NOPAT,  name="NOPAT",  marker=list(color="rgba(0,200,255,0.6)")) %>%
      add_bars(x=tbl$Year, y=tbl$DA,     name="+ D&A",   marker=list(color="rgba(0,255,157,0.5)")) %>%
      add_bars(x=tbl$Year, y=-tbl$CapEx, name="- CapEx", marker=list(color="rgba(255,77,109,0.5)")) %>%
      add_bars(x=tbl$Year, y=-tbl$dNWC,  name="- ΔNWC",  marker=list(color="rgba(255,184,0,0.4)")) %>%
      add_lines(x=tbl$Year, y=tbl$FCFF, name="FCFF",
                line=list(color="#bf6bff",width=2.5),
                mode="lines+markers", marker=list(size=7,color="#bf6bff")) %>%
      layout(barmode="relative",
             paper_bgcolor=th$paper_bgcolor, plot_bgcolor=th$plot_bgcolor,
             font=th$font, margin=th$margin,
             xaxis=ax(""), yaxis=ax("$M"),
             legend=list(orientation="h",y=1.1,font=list(size=9,color="#3a5470")))
  })
  
  # ---- SENSITIVITY 1 ----
  output$sensPlot1 <- renderPlotly({
    waccs <- seq(.07,.16,by=.01); pgrs <- seq(.01,.04,by=.005)
    grid  <- expand.grid(w=waccs,p=pgrs)
    grid$price <- mapply(function(w,p){
      if(w<=p) return(NA)
      bc  <- base_case(); tbl <- bc$cf_table
      pv  <- sum(tbl$FCFF/(1+w)^(1:5))
      tv  <- (tbl$FCFF[5]*(1+p))/(w-p)
      (pv + tv/(1+w)^5 - NET_DEBT)/SHARES
    }, grid$w, grid$p)
    z <- matrix(grid$price,nrow=length(waccs),ncol=length(pgrs))
    th <- pt()
    plot_ly(x=pgrs*100,y=waccs*100,z=z,type="heatmap",
            colorscale=list(c(0,"#ff4d6d"),c(.5,"#ffb800"),c(1,"#00ff9d")),
            colorbar=list(title=list(text="$/share",font=list(color="#3a5470",size=9)),
                          tickfont=list(family="DM Mono",size=9,color="#3a5470"))) %>%
      layout(paper_bgcolor=th$paper_bgcolor, plot_bgcolor=th$plot_bgcolor,
             font=th$font, margin=th$margin,
             xaxis=ax("PGR (%)"), yaxis=ax("WACC (%)"))
  })
  
  # ---- SENSITIVITY 2 ----
  output$sensPlot2 <- renderPlotly({
    growths <- seq(.05,.35,by=.025); margins <- seq(.08,.25,by=.015)
    grid    <- expand.grid(g=growths,m=margins)
    grid$price <- mapply(function(g,m) {
      run_dcf(g,m,(input$beta_min+input$beta_max)/2,input$pgr_mean/100)$sp
    }, grid$g, grid$m)
    z  <- matrix(grid$price,nrow=length(growths),ncol=length(margins))
    th <- pt()
    plot_ly(x=margins*100,y=growths*100,z=z,type="heatmap",
            colorscale=list(c(0,"#ff4d6d"),c(.5,"#ffb800"),c(1,"#00ff9d")),
            colorbar=list(title=list(text="$/share",font=list(color="#3a5470",size=9)),
                          tickfont=list(family="DM Mono",size=9,color="#3a5470"))) %>%
      layout(paper_bgcolor=th$paper_bgcolor, plot_bgcolor=th$plot_bgcolor,
             font=th$font, margin=th$margin,
             xaxis=ax("EBIT Margin (%)"), yaxis=ax("Revenue Growth (%)"))
  })
  
  # ---- TORNADO ----
  output$tornadoPlot <- renderPlotly({
    base_sp <- base_case()$sp
    mid_beta <- (input$beta_min+input$beta_max)/2
    mid_pgr  <- input$pgr_mean/100
    vars <- list(
      "Revenue Growth" = c(run_dcf(.08,input$ebit_mode/100,mid_beta,mid_pgr)$sp,
                           run_dcf(.32,input$ebit_mode/100,mid_beta,mid_pgr)$sp),
      "EBIT Margin"    = c(run_dcf(input$rev_mean/100,.09,mid_beta,mid_pgr)$sp,
                           run_dcf(input$rev_mean/100,.22,mid_beta,mid_pgr)$sp),
      "Beta"           = c(run_dcf(input$rev_mean/100,input$ebit_mode/100,1.20,mid_pgr)$sp,
                           run_dcf(input$rev_mean/100,input$ebit_mode/100,1.70,mid_pgr)$sp),
      "Perp Growth"    = c(run_dcf(input$rev_mean/100,input$ebit_mode/100,mid_beta,.015)$sp,
                           run_dcf(input$rev_mean/100,input$ebit_mode/100,mid_beta,.040)$sp)
    )
    labels  <- names(vars)
    lo_vals <- sapply(vars, function(v) v[1] - base_sp)
    hi_vals <- sapply(vars, function(v) v[2] - base_sp)
    ord <- order(abs(hi_vals - lo_vals))
    th  <- pt()
    plot_ly() %>%
      add_bars(y=labels[ord], x=lo_vals[ord], orientation="h", name="Downside",
               marker=list(color="rgba(255,77,109,0.65)")) %>%
      add_bars(y=labels[ord], x=hi_vals[ord], orientation="h", name="Upside",
               marker=list(color="rgba(0,255,157,0.65)")) %>%
      layout(barmode="overlay",
             paper_bgcolor=th$paper_bgcolor, plot_bgcolor=th$plot_bgcolor,
             font=th$font,
             margin=list(l=110,r=20,t=10,b=46),
             xaxis=ax("Δ Share Price ($) vs Base") |> c(list(zeroline=TRUE,zerolinecolor="rgba(0,200,255,0.2)")),
             yaxis=ax(""),
             legend=list(orientation="h",y=1.1,font=list(size=9,color="#3a5470")))
  })
  
  # ---- SCENARIOS ----
  sc_data <- reactive({
    scenarios <- list(
      Bear = list(rev=.08,  ebit=.10, beta=1.65, pgr=.015),
      Base = list(rev=input$rev_mean/100, ebit=input$ebit_mode/100,
                  beta=(input$beta_min+input$beta_max)/2, pgr=input$pgr_mean/100),
      Bull = list(rev=.30,  ebit=.22, beta=1.25, pgr=.040)
    )
    lapply(names(scenarios), function(nm) {
      s  <- scenarios[[nm]]; bc <- run_dcf(s$rev,s$ebit,s$beta,s$pgr)
      data.frame(Scenario=nm,
                 Rev_Growth=paste0(round(s$rev*100,1),"%"),
                 EBIT_Margin=paste0(round(s$ebit*100,1),"%"),
                 Beta=round(s$beta,2),
                 WACC=paste0(round(bc$wacc*100,2),"%"),
                 EV=paste0("$",round(bc$ev,1),"M"),
                 Share_Price=paste0("$",round(bc$sp,2)),
                 sp_num=bc$sp)
    }) %>% bind_rows()
  })
  
  output$scenarioTable <- renderTable({
    sc_data() %>% select(-sp_num)
  }, striped=FALSE, hover=TRUE, bordered=FALSE, align="c",
  sanitize.text.function=identity)
  
  output$scenarioBar <- renderPlotly({
    df   <- sc_data()
    cols <- c("#ff4d6d","#00c8ff","#00ff9d")
    th   <- pt()
    plot_ly(x=df$Scenario, y=df$sp_num, type="bar",
            marker=list(color=cols, line=list(color="rgba(0,0,0,0.3)",width=0.5)),
            text=paste0("$",round(df$sp_num,2)),
            textposition="outside",
            textfont=list(color="#a8c0d6",size=11,family="DM Mono")) %>%
      layout(paper_bgcolor=th$paper_bgcolor, plot_bgcolor=th$plot_bgcolor,
             font=th$font, margin=th$margin,
             xaxis=ax(""), yaxis=ax("Share Price ($)"),
             showlegend=FALSE,
             shapes=list(list(type="line",x0=-.5,x1=2.5,y0=9.62,y1=9.62,
                              line=list(color="#bf6bff",dash="dot",width=1.5))),
             annotations=list(list(x=2.3,y=10.1,text="Base $9.62",
                                   showarrow=FALSE,font=list(color="#bf6bff",size=9,family="DM Mono"))))
  })
  
  # ---- DISTRIBUTIONS ----
  mk_hist <- function(x, col, xtitle) {
    th <- pt()
    plot_ly(x=x, type="histogram", nbinsx=50,
            marker=list(color=col, line=list(color=gsub("0.6","0.1",col),width=0.4))) %>%
      layout(paper_bgcolor=th$paper_bgcolor, plot_bgcolor=th$plot_bgcolor,
             font=th$font, margin=th$margin,
             xaxis=ax(xtitle), yaxis=ax("Frequency"))
  }
  output$waccDist <- renderPlotly(mk_hist(sim_data()$WACC*100,  "rgba(255,184,0,0.6)",  "WACC (%)"))
  output$fcffDist <- renderPlotly(mk_hist(sim_data()$FCFF_Y5,   "rgba(0,255,157,0.6)",  "FCFF Yr 5 ($M)"))
  output$evDist   <- renderPlotly(mk_hist(sim_data()$EV,        "rgba(191,107,255,0.6)","Enterprise Value ($M)"))
  
  output$summaryStats <- renderPrint({
    sp <- sim_data()$SharePrice
    cat("PulsePoint AI — Monte Carlo Share Price\n")
    cat("=========================================\n")
    cat(sprintf("  N Simulations : %s\n",   format(length(sp),big.mark=",")))
    cat(sprintf("  Mean          : $%.2f\n", mean(sp)))
    cat(sprintf("  Median        : $%.2f\n", median(sp)))
    cat(sprintf("  Std Deviation : $%.2f\n", sd(sp)))
    cat(sprintf("  Min           : $%.2f\n", min(sp)))
    cat(sprintf("  Max           : $%.2f\n", max(sp)))
    cat(sprintf("  P5  / P95     : $%.2f  /  $%.2f\n", quantile(sp,.05), quantile(sp,.95)))
    cat(sprintf("  P25 / P75     : $%.2f  /  $%.2f\n", quantile(sp,.25), quantile(sp,.75)))
    sk <- mean((sp-mean(sp))^3)/sd(sp)^3
    ku <- mean((sp-mean(sp))^4)/sd(sp)^4
    cat(sprintf("  Skewness      : %.3f\n", sk))
    cat(sprintf("  Kurtosis      : %.3f\n", ku))
    cat("-----------------------------------------\n")
    cat(sprintf("  P(sp < $9.62) : %.1f%%\n", mean(sp<9.62)*100))
    cat(sprintf("  P(sp > $12)   : %.1f%%\n", mean(sp>12)*100))
    cat(sprintf("  P(sp > $15)   : %.1f%%\n", mean(sp>15)*100))
    cat(sprintf("  P(sp > $20)   : %.1f%%\n", mean(sp>20)*100))
  })
  
  # ---- GHS DECISION ----
  output$bidProbPlot <- renderPlotly({
    sp   <- sim_data()$SharePrice
    bids <- seq(8,20,by=.5)
    prob <- sapply(bids, function(b) mean(sp<b,na.rm=TRUE)*100)
    th   <- pt()
    plot_ly(x=bids,y=prob,type="scatter",mode="lines",
            line=list(color="#00c8ff",width=2.5),
            fill="tozeroy", fillcolor="rgba(0,200,255,0.06)") %>%
      layout(paper_bgcolor=th$paper_bgcolor, plot_bgcolor=th$plot_bgcolor,
             font=th$font, margin=th$margin,
             xaxis=ax("GHS Bid Price ($/share)"),
             yaxis=ax("P(Overpaying) %"),
             shapes=list(
               list(type="line",x0=9.62,x1=9.62,y0=0,y1=100,
                    line=list(color="#bf6bff",dash="dash",width=1.5)),
               list(type="line",x0=12,x1=12,y0=0,y1=100,
                    line=list(color="#ffb800",dash="dot",width=1.5))
             ),
             annotations=list(
               list(x=9.62,y=88,text="$9.62 base",showarrow=FALSE,
                    font=list(color="#bf6bff",size=9,family="DM Mono")),
               list(x=12,y=78,text="$12 threshold",showarrow=FALSE,
                    font=list(color="#ffb800",size=9,family="DM Mono"))
             ))
  })
  
  output$synergyPlot <- renderPlotly({
    med_sp <- median(sim_data()$SharePrice, na.rm=TRUE)
    bids   <- seq(10,22,by=1)
    syn    <- pmax((bids-med_sp)*SHARES, 0)
    cols   <- ifelse(syn<15,"rgba(0,255,157,0.7)",
                     ifelse(syn<40,"rgba(255,184,0,0.7)","rgba(255,77,109,0.7)"))
    th <- pt()
    plot_ly(x=bids,y=syn,type="bar",
            marker=list(color=cols,line=list(color="rgba(0,0,0,0.3)",width=0.5)),
            text=paste0("$",round(syn,1),"M"),
            textposition="outside",
            textfont=list(color="#a8c0d6",size=9,family="DM Mono")) %>%
      layout(paper_bgcolor=th$paper_bgcolor, plot_bgcolor=th$plot_bgcolor,
             font=th$font, margin=th$margin,
             xaxis=ax("Bid Price ($/share)"),
             yaxis=ax("Synergies Required ($M)"),
             showlegend=FALSE)
  })
  
  output$decisionTable <- renderTable({
    sp     <- sim_data()$SharePrice
    med_sp <- median(sp,na.rm=TRUE)
    bids   <- c(9,10,11,12,13,14,15)
    data.frame(
      `Bid ($/sh)` = paste0("$",bids),
      `Premium`    = paste0(round((bids/9.62-1)*100,1),"%"),
      `P(Overpay)` = paste0(round(sapply(bids,function(b) mean(sp<b,na.rm=TRUE))*100,1),"%"),
      `Synergy`    = paste0("$",round(pmax((bids-med_sp)*SHARES,0),1),"M"),
      `Signal`     = c("✅ Undervalued","✅ Fair Value","⚠️ Marginal",
                       "⚠️ Needs Synergies","🔴 High Risk","🔴 Very High Risk","❌ Reject")
    )
  }, striped=FALSE, hover=TRUE, bordered=FALSE, align="c",
  sanitize.text.function=identity)
}

# ============================================================
shinyApp(ui = ui, server = server)
# 📊 Project Vitality — Monte Carlo DCF Simulation
### M&A Valuation of PulsePoint AI | Built in R Shiny
*Guided by Prof. Amar Rao*

## 🏥 Background
Global Health Systems (GHS) is evaluating a buyout of **PulsePoint AI**,
a HealthTech startup in AI-powered cardiac diagnostics.
This app performs a 5-year DCF valuation with a Monte Carlo simulation
to capture valuation uncertainty.

## 📐 Base Case Results
| Metric | Value |
|---|---|
| WACC | 11.18% |
| Enterprise Value | ~$63.1M |
| Equity Value | ~$48.1M |
| Share Price (Base) | ~$9.62 |

## 🎲 Monte Carlo Parameters
| Variable | Distribution | Parameters |
|---|---|---|
| Revenue Growth | Normal | μ=20%, σ=5% |
| EBIT Margin | Triangular | Min=10%, Mode=15%, Max=22% |
| Beta | Uniform | 1.20 – 1.70 |
| Perpetuity Growth Rate | Normal | μ=3%, σ=0.6% |

## 🚀 How to Run
```r
# Install dependencies
install.packages(c("shiny", "ggplot2", "triangle"))

# Run the app
shiny::runApp("app.R")
```

## 🛠️ Built With
- R + Shiny
- ggplot2 for visualization

Linke to the simulation - https://aditibansal12.shinyapps.io/ProjectVitality/

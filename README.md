# Production Planning Group 1

R Shiny application for the production planning methods of EMU341
(Nahmias & Olsen, *Production and Operations Analysis*).

Every module opens with an example from the slides, the textbook or the
worksheets. Users can upload their own data as Excel (.xlsx, .xls) or CSV
(comma or semicolon). The Home page lists the columns each file needs.

## Forecasting

Moving average, weighted moving average, simple exponential smoothing, seasonal
factors (quick and dirty), Holt's method, seasonal decomposition with centered
moving averages, Winters' method, and Box-Jenkins (AR, MA, ARMA, ARIMA) with
ACF/PACF plots and parameter estimates. Parameters are entered by hand, or the
app searches for the values with the smallest MAD, MSE or MAPE. A comparison tab
shows the methods on the same data and periods.

## Aggregate Planning

Plan Setup holds the demand, working days, K and the costs for all plans: chase,
level and mixed plans, linear programming (overtime, idle time, subcontracting)
and the transportation method. Each plan is shown with fractional and with whole
workers. There is also a comparison of all plans, and disaggregation with the
square-root rule.

## Facility Layout and Facility Location

From-to chart, assignment model (Hungarian method, step by step), pairwise
exchange (CRAFT idea), weighted factor rating, break-even analysis, load-distance
and centre of gravity, and the single new facility problem (weighted median and
Weiszfeld iterations).

## Inventory Planning

ABC analysis, EOQ and reorder point, production lot size (EPQ), all-units
quantity discount and the newsvendor model.

## Running the app

```r
install.packages(c("shiny", "readxl", "lpSolve"))
shiny::runApp()
```

# =============================================================================
# Home page: what is in the app and which columns an uploaded file needs.
# =============================================================================

home_ui <- function() {
  row <- function(menu, module, file) tags$tr(tags$td(menu), tags$td(module), tags$td(file))
  tagList(
    h3("Production Planning - Group 1"),
    p("Choose a method from the menus above. Every module opens with an example, so the",
      "results can be seen at once. Then upload your own data as an Excel (.xlsx, .xls) or CSV file."),
    h4("What should the file look like?"),
    p("The first row has the column names. Extra columns are fine, and comma or semicolon",
      "CSV files both work. The names below are examples; in most modules you can also",
      "choose the columns yourself."),
    tags$table(
      class = "table table-striped", style = "max-width: 1000px;",
      tags$thead(tags$tr(tags$th("Menu"), tags$th("Module"), tags$th("Columns in the file"))),
      tags$tbody(
        row("Forecasting", "All methods",
            "One numeric column with the series, in time order (e.g. Month, Sales)"),
        row("Aggregate Planning", "Plan Setup (shared by all plans)",
            "Period name, Demand, Working days"),
        row("Aggregate Planning", "Square-root Disaggregation",
            "Family, Setup cost, Annual demand"),
        row("Facility Layout", "From-to Chart",
            "Two square tables: trips and distances (two sheets or two files)"),
        row("Facility Layout", "Assignment Model",
            "Machines in the rows, locations in the columns; M = not allowed"),
        row("Facility Layout", "Pairwise Exchange",
            "Department, x, y and a square flow table (two sheets or two files)"),
        row("Facility Location", "Weighted Factor Rating", "Factor, Weight, one column per site"),
        row("Facility Location", "Break-even Analysis", "Site, Fixed cost, Variable cost"),
        row("Facility Location", "Load-Distance, Single New Facility",
            "Name, x, y, Load (or Weight); candidate sites as an optional second table"),
        row("Inventory Planning", "ABC Analysis", "Item code, Annual demand, Unit cost"),
        row("Inventory Planning", "EOQ, EPQ, Quantity Discount",
            "One row per item: demand, ordering or setup cost, holding cost, lead time, ..."),
        row("Inventory Planning", "Quantity Discount: price breaks", "Minimum quantity, Unit price"),
        row("Inventory Planning", "Newsvendor: demand table", "Demand, Probability (or frequency)")
      )
    )
  )
}

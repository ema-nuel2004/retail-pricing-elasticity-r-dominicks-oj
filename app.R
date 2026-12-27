# Dashboard inputs
library(shiny)
library(bslib)
library(plotly)
load_analysis <- function() {
  old <- setwd(if (file.exists("scripts/03_price_optimization.R")) "." else "..")
  on.exit(setwd(old))
  source("scripts/03_price_optimization.R", local = parent.frame())
}
load_analysis()
money <- scales::dollar_format(accuracy = 1)
pct <- scales::percent_format(accuracy = .1)
palette_oj <- c("#667584", "#D55E00", "#0072B2", "#008765", "#79549C")
ids <- paste0("price_", products$id)
metrics <- c("Gross margin ($)" = "margin", "Revenue ($)" = "revenue",
             "Volume (64 oz)" = "volume", "Margin rate" = "rate")
short <- c("TP64", "TP96", "FN64", "T64", "MM64", "MM96", "CH64",
           "TF64", "FG64", "D64", "D128")

# Layout
ui <- page_sidebar(
  title = "Orange juice | Pricing lab", fillable = FALSE,
  theme = bs_theme(version = 5, primary = "#00665B", bg = "#F3F6F7", fg = "#142F41"),
  sidebar = sidebar(
    width = 300,
    selectInput("focus", "Demand focus", c("All products", brands)),
    sliderInput("shock", "Wholesale cost increase", 0, 30, 10, post = "%"),
    selectInput("metric", "Compare products by", metrics),
    tags$hr(), h5("Custom shelf prices"),
    p("Changes apply to all products, even when the view is filtered."),
    layout_columns(actionButton("pilot", "Use pilot"), actionButton("reset", "Reset")),
    lapply(products$id, function(i) {
      sliderInput(ids[i], brands[i], -10, 30, 0, step = .1, post = "%")
    })
  ),
  tags$style("body{font-variant-numeric:tabular-nums} .card{border:0} .table{font-size:.9rem}"),
  p("Custom plan · Average store-week · All 11 products"),
  layout_columns(
    value_box("Revenue", textOutput("sales"), theme = "#153B52"),
    value_box("64 oz equivalents", textOutput("units"), theme = "#155771"),
    value_box("Gross margin", textOutput("profit"), theme = "#00665B"),
    value_box("Margin rate", textOutput("rate"), theme = "#384C65"),
    col_widths = c(3, 3, 3, 3)
  ),
  card(card_header("Category comparison"), tableOutput("summary"),
       card_footer("Flat raises every price by the cost inflation rate. Optimized moves are capped at 15% and the historical 95th percentile. Pilot targets at least 95% of category volume and 90% per product. Custom sliders round down to 0.1 percentage points when loading the pilot.")),
  card(card_header("Product economics"), plotlyOutput("bars", height = "380px")),
  card(card_header("Demand response to a 1% price increase"),
       plotlyOutput("heat", height = "510px"),
       card_footer("Rows show demand. Columns show the price that changes. Blue indicates a decline and orange an increase. Hover for product names and 95% intervals.")),
  p("Illustrative cost is 60% of baseline price. Large manual changes extrapolate historical relationships. Estimates are observational.")
)

# Scenario engine
server <- function(input, output, session) {
  shock <- reactive(input$shock / 100)
  plans <- reactive(policies(shock()))
  set_moves <- function(x) {
    for (i in seq_len(n)) updateSliderInput(session, ids[i], value = round(100 * x[i], 1))
  }
  observeEvent(input$reset, set_moves(zero))
  observeEvent(input$pilot, set_moves(floor(1000 * plans()$move[plans()$policy == "Pilot"]) / 1000))
  custom <- reactive({
    moves <- vapply(ids, function(id) as.numeric(req(input[[id]])), numeric(1))
    simulate_prices(unname(moves) / 100, shock()) |> mutate(policy = "Custom")
  })
  kpi <- reactive(totals(custom()))
  output$sales <- renderText(money(kpi()$revenue))
  output$units <- renderText(scales::comma(kpi()$volume, accuracy = 1))
  output$profit <- renderText(money(kpi()$margin))
  output$rate <- renderText(pct(kpi()$rate))
  scenarios <- reactive({
    bind_rows(plans(), custom()) |>
      mutate(policy = factor(policy, levels = unique(policy)))
  })
  output$summary <- renderTable({
    compare(scenarios()) |>
      transmute(Plan = as.character(policy), Revenue = money(revenue),
                Volume = scales::comma(volume, accuracy = 1),
                Margin = money(margin), Rate = pct(rate),
                `Margin vs. hold` = money(margin - margin[policy == "Status quo"]))
  }, striped = TRUE, align = "lrrrrr")
  selected <- reactive(if (input$focus == "All products") seq_len(n) else match(input$focus, brands))

  # Product comparison
  output$bars <- renderPlotly({
    d <- scenarios() |>
      filter(id %in% selected(), policy != "Pre-shock") |>
      mutate(code = factor(short[id], levels = short), y = .data[[input$metric]],
             tip = paste(brand, policy, if (input$metric == "rate") pct(y) else
                           scales::comma(y, accuracy = .01), sep = "<br>"))
    plot_ly(d, x = ~code, y = ~y, color = ~policy, colors = palette_oj,
            type = "bar", text = ~tip, hoverinfo = "text", textposition = "none") |>
      layout(barmode = "group", xaxis = list(title = ""),
             yaxis = list(title = names(metrics)[metrics == input$metric],
                          tickformat = if (input$metric == "rate") ".0%" else ",.0f"),
             legend = list(orientation = "h", y = - .18)) |>
      config(displayModeBar = FALSE)
  })

  # Elasticity matrix
  output$heat <- renderPlotly({
    rows <- rev(selected())
    tips <- with(effects, sprintf("%s demand<br>%s price<br>%.2f [%.2f, %.2f]",
                                 demand, driver, estimate, lower, upper))
    plot_ly(x = short, y = short[rows], z = E[rows, , drop = FALSE],
            text = matrix(tips, n, byrow = TRUE)[rows, , drop = FALSE],
            type = "heatmap", hoverinfo = "text", zmin = -3.2, zmax = .8,
            colorscale = list(list(0, "#0068A6"), list(.8, "#F7F7F4"), list(1, "#D55E00")),
            colorbar = list(title = "Effect"), xgap = 2, ygap = 2) |>
      layout(xaxis = list(title = "Price changed", type = "category"),
             yaxis = list(title = "Demand", type = "category")) |>
      config(displayModeBar = FALSE)
  })
}
shinyApp(ui, server)

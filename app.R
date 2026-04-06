# Name: Madhubala A Reg.No: 23MID0028
# CSI 3005 Advanced Data Visualization Techniques

library(shiny)
library(ggplot2)
library(dplyr)
library(plotly)
library(DT)
library(shinydashboard)
library(corrplot)

# load and clean data
raw = read.csv("auto-mpg.csv", stringsAsFactors = FALSE)
cars = raw
cars$horsepower = suppressWarnings(as.numeric(cars$horsepower))
cars$horsepower[is.na(cars$horsepower)] = median(cars$horsepower, na.rm = TRUE)
cars$year = 1900 + cars$model.year
cars$region = factor(cars$origin, levels = c(1,2,3), labels = c("USA","Europe","Japan"))
cars$cyl_group = factor(cars$cylinders)
colnames(cars)[colnames(cars) == "car.name"] = "car_name"

year_choices   = sort(unique(cars$year))
region_choices = levels(cars$region)
cyl_choices    = levels(cars$cyl_group)

# ui
ui = dashboardPage(
  skin = "blue",
  dashboardHeader(
    title = tags$div(tags$span("Auto-MPG Dashboard", style = "font-size:15px; font-weight:bold;")),
    titleWidth = 280,
    tags$li(
      class = "dropdown",
      tags$div(style = "padding:10px 20px; color:#fff; font-size:12px; line-height:1.4;",
               tags$b("Madhubala A"), tags$br(), "Reg.No: 23MID0028")
    )
  ),
  
  dashboardSidebar(
    width = 260,
    tags$div(
      style = "padding:15px 12px 5px;",
      tags$p(tags$b("Madhubala A"), style = "margin:0; color:#b8c7ce;"),
      tags$p("Reg.No: 23MID0028", style = "margin:0; color:#8aa4af; font-size:12px;"),
      tags$hr(style = "border-color:#334152; margin:10px 0;")
    ),
    sidebarMenu(
      menuItem("Overview",      tabName = "overview",  icon = icon("chart-line")),
      menuItem("MPG Trends",    tabName = "trends",    icon = icon("chart-area")),
      menuItem("Comparisons",   tabName = "compare",   icon = icon("chart-bar")),
      menuItem("Relationships", tabName = "relations", icon = icon("circle-dot")),
      menuItem("Distributions", tabName = "dist",      icon = icon("wave-square")),
      menuItem("Data Explorer", tabName = "data",      icon = icon("table"))
    ),
    tags$hr(style = "border-color:#334152; margin:5px 0;"),
    tags$div(style = "padding:0 12px;",
             tags$p("FILTERS", style = "color:#8aa4af; font-size:11px; font-weight:bold; letter-spacing:1px; margin-bottom:5px;"),
             sliderInput("yr_range", "Model Year",
                         min = min(year_choices), max = max(year_choices),
                         value = c(min(year_choices), max(year_choices)), step = 1, sep = ""),
             checkboxGroupInput("region_filter", "Region",   choices = region_choices, selected = region_choices),
             checkboxGroupInput("cyl_filter",   "Cylinders", choices = cyl_choices,    selected = cyl_choices),
             sliderInput("mpg_range", "MPG Range",
                         min = floor(min(cars$mpg)), max = ceiling(max(cars$mpg)),
                         value = c(floor(min(cars$mpg)), ceiling(max(cars$mpg)))),
             actionButton("reset_btn", "Reset Filters", icon = icon("rotate-left"),
                          style = "width:100%; margin-top:5px; background:#1e8bc3; color:#fff; border:none;")
    )
  ),
  
  dashboardBody(
    tags$head(tags$style(HTML("
      .content-wrapper, .main-footer { background:#f4f6f9; }
      .info-box { min-height:80px; }
      .info-box-number { font-size:24px; }
      .info-box-text { font-size:12px; }
      .box { border-radius:6px; }
      .box-title { font-size:14px; font-weight:600; }
      .student-badge {
        background:#1e8bc3; color:#fff; padding:4px 12px;
        border-radius:20px; font-size:12px; display:inline-block; margin-bottom:8px;
      }
    "))),
    
    tabItems(
      
      # overview tab
      tabItem(tabName = "overview",
              tags$div(class = "student-badge", "Madhubala A  Reg.No: 23MID0028"),
              fluidRow(
                infoBoxOutput("box_total",   width = 3),
                infoBoxOutput("box_avg_mpg", width = 3),
                infoBoxOutput("box_avg_hp",  width = 3),
                infoBoxOutput("box_regions", width = 3)
              ),
              fluidRow(
                box(title = "MPG Trend Over Model Years", width = 8, solidHeader = TRUE, status = "primary",
                    plotlyOutput("p_trend_overview", height = 300)),
                box(title = "Cars by Region", width = 4, solidHeader = TRUE, status = "info",
                    plotlyOutput("p_region_pie", height = 300))
              ),
              fluidRow(
                box(title = "Key Insights", width = 12, solidHeader = TRUE, status = "success",
                    uiOutput("insights_text"))
              )
      ),
      
      # trends tab
      tabItem(tabName = "trends",
              tags$div(class = "student-badge", "Madhubala A  Reg.No: 23MID0028"),
              fluidRow(
                box(title = "Avg MPG by Model Year", width = 12, solidHeader = TRUE, status = "primary",
                    plotlyOutput("p_mpg_year", height = 380))
              ),
              fluidRow(
                box(title = "Avg MPG by Year and Region",    width = 6, solidHeader = TRUE, status = "info",
                    plotlyOutput("p_mpg_year_region", height = 320)),
                box(title = "Avg MPG by Year and Cylinders", width = 6, solidHeader = TRUE, status = "warning",
                    plotlyOutput("p_mpg_year_cyl", height = 320))
              )
      ),
      
      # comparisons tab
      tabItem(tabName = "compare",
              tags$div(class = "student-badge", "Madhubala A  Reg.No: 23MID0028"),
              fluidRow(
                box(title = "Avg MPG by Region",    width = 6, solidHeader = TRUE, status = "primary",
                    plotlyOutput("p_region_bar", height = 300)),
                box(title = "Avg MPG by Cylinders", width = 6, solidHeader = TRUE, status = "warning",
                    plotlyOutput("p_cyl_bar", height = 300))
              ),
              fluidRow(
                box(title = "MPG Distribution by Cylinders", width = 12, solidHeader = TRUE, status = "info",
                    plotlyOutput("p_box_cyl", height = 340))
              )
      ),
      
      # relationships tab
      tabItem(tabName = "relations",
              tags$div(class = "student-badge", "Madhubala A  Reg.No: 23MID0028"),
              fluidRow(
                column(4,
                       selectInput("x_var", "X-Axis Variable",
                                   choices = c("horsepower","weight","displacement","acceleration"),
                                   selected = "horsepower"),
                       selectInput("color_var", "Color By",
                                   choices = c("region","cyl_group"), selected = "region"),
                       checkboxInput("show_lm", "Show Trend Line", value = TRUE)
                ),
                column(8,
                       box(title = "Scatter Plot: MPG vs Selected Variable",
                           width = 12, solidHeader = TRUE, status = "primary",
                           plotlyOutput("p_scatter", height = 380))
                )
              ),
              fluidRow(
                box(title = "Correlation Heatmap", width = 12, solidHeader = TRUE, status = "success",
                    plotOutput("p_corr", height = 340))
              )
      ),
      
      # distributions tab
      tabItem(tabName = "dist",
              tags$div(class = "student-badge", "Madhubala A  Reg.No: 23MID0028"),
              fluidRow(
                column(4,
                       selectInput("dist_var", "Variable",
                                   choices = c("mpg","horsepower","weight","displacement","acceleration"),
                                   selected = "mpg"),
                       sliderInput("bin_count", "Bins", min = 5, max = 60, value = 25)
                ),
                column(8,
                       box(title = "Histogram", width = 12, solidHeader = TRUE, status = "primary",
                           plotlyOutput("p_hist", height = 320))
                )
              ),
              fluidRow(
                box(title = "Density Plot by Region", width = 6, solidHeader = TRUE, status = "info",
                    plotlyOutput("p_density", height = 300)),
                box(title = "Variable Summary", width = 6, solidHeader = TRUE, status = "success",
                    verbatimTextOutput("dist_summary"))
              )
      ),
      
      # data explorer tab
      tabItem(tabName = "data",
              tags$div(class = "student-badge", "Madhubala A  Reg.No: 23MID0028"),
              fluidRow(
                box(title = "Filtered Dataset", width = 12, solidHeader = TRUE, status = "primary",
                    DTOutput("data_table"))
              )
      )
    )
  )
)

# server
server = function(input, output, session) {
  
  # reactive filter
  filt = reactive({
    df = cars
    df = df[df$year      >= input$yr_range[1]  & df$year      <= input$yr_range[2],  ]
    df = df[df$region    %in% input$region_filter, ]
    df = df[df$cyl_group %in% input$cyl_filter,    ]
    df = df[df$mpg       >= input$mpg_range[1] & df$mpg       <= input$mpg_range[2], ]
    df
  })
  
  # reset all filters
  observeEvent(input$reset_btn, {
    updateSliderInput(session, "yr_range",  value = c(min(year_choices), max(year_choices)))
    updateSliderInput(session, "mpg_range", value = c(floor(min(cars$mpg)), ceiling(max(cars$mpg))))
    updateCheckboxGroupInput(session, "region_filter", selected = region_choices)
    updateCheckboxGroupInput(session, "cyl_filter",    selected = cyl_choices)
  })
  
  # info boxes
  output$box_total = renderInfoBox({
    infoBox("Total Cars", nrow(filt()), icon = icon("car"), color = "blue")
  })
  output$box_avg_mpg = renderInfoBox({
    infoBox("Avg MPG", round(mean(filt()$mpg), 1), icon = icon("gas-pump"), color = "green")
  })
  output$box_avg_hp = renderInfoBox({
    infoBox("Avg Horsepower", round(mean(filt()$horsepower), 1), icon = icon("bolt"), color = "yellow")
  })
  output$box_regions = renderInfoBox({
    infoBox("Regions", length(unique(filt()$region)), icon = icon("globe"), color = "purple")
  })
  
  # overview trend
  output$p_trend_overview = renderPlotly({
    df = filt() %>% group_by(year) %>% summarise(avg_mpg = mean(mpg), .groups = "drop")
    plot_ly(df, x = ~year, y = ~avg_mpg, type = "scatter", mode = "lines+markers",
            line   = list(color = "#2196F3", width = 2.5),
            marker = list(color = "#1565C0", size = 7),
            hovertemplate = "Year: %{x}<br>Avg MPG: %{y:.2f}<extra></extra>") %>%
      layout(xaxis = list(title = "Model Year"), yaxis = list(title = "Avg MPG"),
             plot_bgcolor = "white", paper_bgcolor = "white")
  })
  
  # region pie
  output$p_region_pie = renderPlotly({
    df = filt() %>% count(region)
    plot_ly(df, labels = ~region, values = ~n, type = "pie",
            marker = list(colors = c("#2196F3","#4CAF50","#FF9800")),
            hovertemplate = "%{label}: %{value} cars<extra></extra>") %>%
      layout(showlegend = TRUE, paper_bgcolor = "white")
  })
  
  # key insights
  output$insights_text = renderUI({
    df    = filt()
    best  = df %>% group_by(region) %>% summarise(avg = mean(mpg)) %>% arrange(desc(avg)) %>% slice(1)
    worst = df %>% group_by(region) %>% summarise(avg = mean(mpg)) %>% arrange(avg)         %>% slice(1)
    bc    = df[which.max(df$mpg), ]
    wc    = df[which.min(df$mpg), ]
    y70   = round(mean(df$mpg[df$year == 1970]), 1)
    y82   = round(mean(df$mpg[df$year == 1982]), 1)
    tags$ul(style = "font-size:14px; line-height:2;",
            tags$li(paste("Best fuel efficiency region:", best$region,  "with avg", round(best$avg,  1), "MPG")),
            tags$li(paste("Worst fuel efficiency region:", worst$region, "with avg", round(worst$avg, 1), "MPG")),
            tags$li(paste("Most efficient car:", bc$car_name, "at", bc$mpg, "MPG")),
            tags$li(paste("Least efficient car:", wc$car_name, "at", wc$mpg, "MPG")),
            tags$li(paste("MPG improved from", y70, "in 1970 to", y82, "in 1982"))
    )
  })
  
  # mpg by year full trend
  output$p_mpg_year = renderPlotly({
    df = filt() %>% group_by(year) %>% summarise(avg_mpg = mean(mpg), n = n(), .groups = "drop")
    plot_ly(df, x = ~year, y = ~avg_mpg, type = "scatter", mode = "lines+markers",
            text = ~paste("Year:", year, "<br>Avg MPG:", round(avg_mpg,2), "<br>Cars:", n),
            hoverinfo = "text",
            line = list(color = "#1565C0", width = 2), marker = list(size = 8)) %>%
      layout(xaxis = list(title = "Model Year"), yaxis = list(title = "Avg MPG"),
             plot_bgcolor = "white", paper_bgcolor = "white")
  })
  
  # mpg by year and region
  output$p_mpg_year_region = renderPlotly({
    df = filt() %>% group_by(year, region) %>% summarise(avg_mpg = mean(mpg), .groups = "drop")
    plot_ly(df, x = ~year, y = ~avg_mpg, color = ~region, type = "scatter", mode = "lines+markers",
            hovertemplate = "Year: %{x}<br>Avg MPG: %{y:.2f}<extra></extra>") %>%
      layout(xaxis = list(title = "Year"), yaxis = list(title = "Avg MPG"),
             plot_bgcolor = "white", paper_bgcolor = "white")
  })
  
  # mpg by year and cylinders
  output$p_mpg_year_cyl = renderPlotly({
    df = filt() %>% group_by(year, cyl_group) %>% summarise(avg_mpg = mean(mpg), .groups = "drop")
    plot_ly(df, x = ~year, y = ~avg_mpg, color = ~cyl_group, type = "scatter", mode = "lines+markers",
            hovertemplate = "Year: %{x}<br>Avg MPG: %{y:.2f}<extra></extra>") %>%
      layout(xaxis = list(title = "Year"), yaxis = list(title = "Avg MPG"),
             plot_bgcolor = "white", paper_bgcolor = "white")
  })
  
  # region bar
  output$p_region_bar = renderPlotly({
    df = filt() %>% group_by(region) %>% summarise(avg_mpg = round(mean(mpg),2), .groups = "drop")
    plot_ly(df, x = ~region, y = ~avg_mpg, type = "bar", color = ~region,
            colors = c("#2196F3","#4CAF50","#FF9800"),
            hovertemplate = "%{x}: %{y:.2f} MPG<extra></extra>") %>%
      layout(xaxis = list(title = "Region"), yaxis = list(title = "Avg MPG"),
             showlegend = FALSE, plot_bgcolor = "white", paper_bgcolor = "white")
  })
  
  # cylinder bar
  output$p_cyl_bar = renderPlotly({
    df = filt() %>% group_by(cyl_group) %>% summarise(avg_mpg = round(mean(mpg),2), .groups = "drop")
    plot_ly(df, x = ~cyl_group, y = ~avg_mpg, type = "bar",
            marker = list(color = "#7B1FA2"),
            hovertemplate = "%{x} cyl: %{y:.2f} MPG<extra></extra>") %>%
      layout(xaxis = list(title = "Cylinders"), yaxis = list(title = "Avg MPG"),
             plot_bgcolor = "white", paper_bgcolor = "white")
  })
  
  # box plot cylinders
  output$p_box_cyl = renderPlotly({
    plot_ly(filt(), x = ~cyl_group, y = ~mpg, type = "box", color = ~cyl_group,
            hovertemplate = "Cyl: %{x}<br>MPG: %{y}<extra></extra>") %>%
      layout(xaxis = list(title = "Cylinders"), yaxis = list(title = "MPG"),
             showlegend = FALSE, plot_bgcolor = "white", paper_bgcolor = "white")
  })
  
  # scatter plot with fixed trend line
  output$p_scatter = renderPlotly({
    df    = filt()
    xv    = input$x_var
    cv    = input$color_var
    xvals = df[[xv]]
    cvals = df[[cv]]
    
    p = plot_ly(df, x = xvals, y = ~mpg, color = cvals,
                type = "scatter", mode = "markers",
                text = paste(df$car_name, "<br>MPG:", df$mpg, "<br>", xv, ":", xvals),
                hoverinfo = "text",
                marker = list(size = 7, opacity = 0.7))
    
    if (input$show_lm) {
      xseq    = seq(min(xvals), max(xvals), length.out = 100)
      slope   = cov(xvals, df$mpg) / var(xvals)
      intcept = mean(df$mpg) - slope * mean(xvals)
      ypred   = intcept + slope * xseq
      p = p %>% add_lines(x = xseq, y = ypred, name = "Trend",
                          line = list(color = "black", dash = "dash"), inherit = FALSE)
    }
    
    p %>% layout(xaxis = list(title = xv), yaxis = list(title = "MPG"),
                 plot_bgcolor = "white", paper_bgcolor = "white")
  })
  
  # correlation heatmap
  output$p_corr = renderPlot({
    df = filt()[, c("mpg","cylinders","displacement","horsepower","weight","acceleration")]
    if (nrow(df) < 3) return(NULL)
    cm = cor(df)
    corrplot(cm, method = "color", type = "upper", tl.col = "black", tl.srt = 45,
             addCoef.col = "black", number.cex = 0.75,
             col = colorRampPalette(c("#e74c3c","white","#2980b9"))(200))
  })
  
  # histogram
  output$p_hist = renderPlotly({
    df = filt()
    vv = input$dist_var
    plot_ly(df, x = df[[vv]], type = "histogram", nbinsx = input$bin_count,
            marker = list(color = "#4CAF50", line = list(color = "white", width = 1)),
            hovertemplate = paste(vv, ": %{x}<br>Count: %{y}<extra></extra>")) %>%
      layout(xaxis = list(title = vv), yaxis = list(title = "Count"),
             plot_bgcolor = "white", paper_bgcolor = "white")
  })
  
  # density by region
  output$p_density = renderPlotly({
    df   = filt()
    vv   = input$dist_var
    cols = c("USA" = "#2196F3", "Europe" = "#4CAF50", "Japan" = "#FF9800")
    p    = plot_ly()
    for (r in unique(df$region)) {
      sub = df[df$region == r, ]
      if (nrow(sub) < 2) next
      d   = density(sub[[vv]])
      p   = p %>% add_lines(x = d$x, y = d$y, name = as.character(r),
                            line = list(color = cols[as.character(r)], width = 2))
    }
    p %>% layout(xaxis = list(title = vv), yaxis = list(title = "Density"),
                 plot_bgcolor = "white", paper_bgcolor = "white")
  })
  
  # summary stats
  output$dist_summary = renderPrint({
    df  = filt()
    vv  = input$dist_var
    cat("Variable:", vv, "\n")
    print(summary(df[[vv]]))
    cat("\nSD:", round(sd(df[[vv]]), 3), "\n")
    q1  = quantile(df[[vv]], 0.25)
    q3  = quantile(df[[vv]], 0.75)
    iqr = q3 - q1
    out = sum(df[[vv]] < (q1 - 1.5*iqr) | df[[vv]] > (q3 + 1.5*iqr))
    cat("Outliers (IQR):", out, "\n")
  })
  
  # data table
  output$data_table = renderDT({
    df = filt()[, c("car_name","mpg","cylinders","displacement",
                    "horsepower","weight","acceleration","year","region")]
    datatable(df, filter = "top", rownames = FALSE,
              options = list(pageLength = 15, scrollX = TRUE)) %>%
      formatRound(c("mpg","horsepower","displacement","acceleration"), digits = 1)
  })
}

shinyApp(ui = ui, server = server)
# app.R — SW PA Tech Workforce Dashboard
# =============================================================================

library(shiny)
library(tidyverse)
library(plotly)
library(bslib)
library(zoo)

# =============================================================================
# LOAD PRE-PROCESSED DATA
# =============================================================================

data_sw_pa <- readRDS("data_sw_pa.rds")
qcew_county <- readRDS("qcew_county.rds")
overall_salary <- readRDS("overall_salary.rds")
industry_list <- readRDS("industry_list.rds")
tech_density_smooth <- readRDS("tech_density_smooth.rds")
salary_by_industry_smooth <- readRDS("salary_by_industry_smooth.rds")
tech_estimates_precomputed <- readRDS("tech_estimates.rds")

# =============================================================================
# CUSTOM THEME
# =============================================================================

app_theme <- bs_theme(
  version = 5,
  bootswatch = "flatly",
  base_font = font_google("Source Sans Pro"),
  heading_font = font_google("Playfair Display"),
  primary = "#2C3E50",
  secondary = "#18BC9C",
  success = "#18BC9C",
  info = "#3498DB",
  bg = "#F8F9FA",
  fg = "#2C3E50"
)

palette_main <- c("#2C3E50", "#18BC9C", "#E74C3C", "#3498DB", "#F39C12",
                  "#9B59B6", "#1ABC9C", "#E67E22", "#34495E", "#16A085")

plotly_layout <- function(p, title = "") {
  p %>% layout(
    title = list(text = title, font = list(family = "Playfair Display", size = 18, color = "#2C3E50")),
    font = list(family = "Source Sans Pro", color = "#2C3E50"),
    paper_bgcolor = "rgba(0,0,0,0)",
    plot_bgcolor = "rgba(0,0,0,0)",
    xaxis = list(gridcolor = "#E0E0E0", zerolinecolor = "#E0E0E0"),
    yaxis = list(gridcolor = "#E0E0E0", zerolinecolor = "#E0E0E0"),
    hoverlabel = list(
      bgcolor = "#2C3E50",
      font = list(family = "Source Sans Pro", size = 13, color = "white"),
      bordercolor = "#18BC9C"
    ),
    margin = list(t = 60, b = 40, l = 60, r = 20)
  )
}

county_choices <- c("All Counties", sort(unique(data_sw_pa$County.name)))

# =============================================================================
# UI
# =============================================================================

ui <- page_navbar(
  title = tags$span(
    style = "font-family: 'Playfair Display', serif; font-weight: 700; letter-spacing: 0.5px;",
    "SW PA Tech Workforce"
  ),
  theme = app_theme,
  bg = "#2C3E50",
  footer = tags$footer(
    style = "text-align: center; padding: 12px; background-color: #2C3E50; color: #95A5A6; font-size: 0.85em;",
    "Data Sources: U.S. Census Bureau, American Community Survey (ACS) | U.S. Bureau of Labor Statistics, Quarterly Census of Employment and Wages (QCEW)"
  ),
  nav_panel(
    title = "Overview", icon = icon("chart-line"),
    layout_columns(
      col_widths = c(3, 3, 3, 3),
      value_box(title = "Avg Tech Salary",
                value = paste0("$", formatC(round(overall_salary$avg_salary_tech), format = "d", big.mark = ",")),
                showcase = icon("dollar-sign"), theme = "primary"),
      value_box(title = "Avg Non-Tech Salary",
                value = paste0("$", formatC(round(overall_salary$avg_salary_non_tech), format = "d", big.mark = ",")),
                showcase = icon("users"), theme = "secondary"),
      value_box(title = "Tech Premium",
                value = paste0("+", round((overall_salary$avg_salary_tech / overall_salary$avg_salary_non_tech - 1) * 100, 1), "%"),
                showcase = icon("arrow-trend-up"), theme = "success"),
      value_box(
        title  = paste0("SW PA Tech Workforce ", max(tech_density_smooth$YEAR)),
        value  = paste0(
          round(
            weighted.mean(
              tech_density_smooth$tech_pct_smooth[tech_density_smooth$YEAR == max(tech_density_smooth$YEAR)],
              tech_density_smooth$acs_total_workers[tech_density_smooth$YEAR == max(tech_density_smooth$YEAR)]
            ),
            2
          ),
          "% Density"
        ),
        p(paste0(
          "Est. Count: ",
          formatC(
            round(sum(
              tech_estimates_precomputed$est_tech_workers[
                tech_estimates_precomputed$YEAR == max(tech_estimates_precomputed$YEAR)
              ],
              na.rm = TRUE
            )),
            format = "d", big.mark = ","
          )
        )),
        showcase = icon("microchip"),
        theme = "info"
      )
    ),
    layout_columns(col_widths = 12,
                   card(card_body(selectInput("overview_county", "County", choices = county_choices, selected = "All Counties", width = "300px")))),
    layout_columns(col_widths = c(8, 4),
                   card(card_header(class = "bg-primary text-white", "Overall Tech Worker Density (3-Year Rolling Avg)"),
                        card_body(plotlyOutput("overview_total_plot", height = "400px"))),
                   card(card_header(class = "bg-primary text-white", "Tech Density by Industry (Latest Year)"),
                        card_body(plotlyOutput("overview_bar_plot", height = "400px"))))
  ),
  
  nav_panel(title = "Tech Density", icon = icon("magnifying-glass-chart"),
            layout_sidebar(
              sidebar = sidebar(title = "Filters", width = 280,
                                selectInput("density_county", "County", choices = county_choices, selected = "All Counties"),
                                selectInput("density_industries", "Industries", choices = industry_list, selected = industry_list, multiple = TRUE),
                                radioButtons("density_view", "View", choices = c("Faceted" = "facet", "Overlaid" = "overlay"), selected = "facet")),
              card(card_header(class = "bg-primary text-white", "Tech Worker Density by Industry — 3-Year Rolling Avg (%)"),
                   card_body(plotlyOutput("density_plot", height = "550px"))))
  ),
  
  nav_panel(title = "Salary", icon = icon("money-bill-trend-up"),
            layout_sidebar(
              sidebar = sidebar(title = "Filters", width = 280,
                                selectInput("salary_county", "County", choices = county_choices, selected = "All Counties"),
                                selectInput("salary_industries", "Industries", choices = industry_list, selected = industry_list, multiple = TRUE),
                                radioButtons("salary_view", "View",
                                             choices = c("Tech vs Industry Avg" = "comparison", "Tech Premium %" = "premium"), selected = "comparison")),
              card(card_header(class = "bg-primary text-white", "Salary Analysis — 3-Year Rolling Avg"),
                   card_body(plotlyOutput("salary_plot", height = "550px"))))
  ),
  
  nav_panel(title = "Counties", icon = icon("map-location-dot"),
            layout_sidebar(
              sidebar = sidebar(title = "Filters", width = 280,
                                selectInput("county_select", "Counties", choices = sort(unique(data_sw_pa$County.name)),
                                            selected = sort(unique(data_sw_pa$County.name)), multiple = TRUE),
                                radioButtons("county_metric", "Metric", choices = c("Tech %" = "pct", "Tech Workers" = "count"), selected = "pct")),
              card(card_header(class = "bg-primary text-white", "County-Level Tech Workforce (3-Year Rolling Avg)"),
                   card_body(plotlyOutput("county_plot", height = "550px"))))
  ),
  
  nav_panel(title = "Data", icon = icon("table"),
            layout_columns(col_widths = 12,
                           card(card_body(selectInput("table_county", "County", choices = county_choices, selected = "All Counties", width = "300px")))),
            card(card_header(class = "bg-primary text-white", "Combined Summary Table (Smoothed)"),
                 card_body(div(style = "overflow-x: auto;", tableOutput("summary_table")))))
)

# =============================================================================
# SERVER
# =============================================================================

server <- function(input, output, session) {
  
  # --- Helpers ---
  filter_acs <- function(df, county_input) {
    if (county_input == "All Counties") return(df)
    df %>% filter(County.name == county_input)
  }
  
  filter_qcew <- function(county_input) {
    if (county_input == "All Counties") {
      qcew_county %>% group_by(year, qcew_industry) %>%
        summarise(qcew_employment = sum(qcew_employment), .groups = "drop")
    } else {
      qcew_county %>% filter(County.name == county_input) %>%
        group_by(year, qcew_industry) %>%
        summarise(qcew_employment = sum(qcew_employment), .groups = "drop")
    }
  }
  
  compute_density <- function(county_input) {
    if (county_input == "All Counties") {
      return(tech_density_smooth)
    }
    filter_acs(data_sw_pa, county_input) %>%
      filter(!industry_sector %in% c("Not in labor force", "Other")) %>%
      group_by(YEAR, industry_sector) %>%
      summarise(acs_total_workers = sum(adjusted_weight),
                acs_tech_workers = sum(adjusted_weight[is_tech_worker]), .groups = "drop") %>%
      mutate(tech_pct = acs_tech_workers / acs_total_workers * 100) %>%
      arrange(industry_sector, YEAR) %>%
      group_by(industry_sector) %>%
      mutate(tech_pct_smooth = rollmean(tech_pct, k = 3, fill = NA, align = "right")) %>%
      ungroup() %>%
      filter(!is.na(tech_pct_smooth))
  }
  
  compute_estimates <- function(county_input) {
    if (county_input == "All Counties") {
      return(tech_estimates_precomputed %>% filter(!is.na(tech_pct_smooth)))
    }
    density <- compute_density(county_input)
    qcew <- filter_qcew(county_input)
    density %>%
      left_join(qcew, by = c("YEAR" = "year", "industry_sector" = "qcew_industry")) %>%
      mutate(
        est_tech_workers = qcew_employment * (tech_pct_smooth / 100),
        est_non_tech_workers = qcew_employment - est_tech_workers
      )
  }
  
  compute_salary <- function(county_input) {
    if (county_input == "All Counties") {
      return(salary_by_industry_smooth)
    }
    filter_acs(data_sw_pa, county_input) %>%
      filter(!industry_sector %in% c("Not in labor force", "Other"),
             INCWAGE > 0, INCWAGE < 999999) %>%
      group_by(YEAR, industry_sector) %>%
      summarise(
        avg_salary_industry = weighted.mean(INCWAGE, adjusted_weight),
        avg_salary_tech = if (sum(is_tech_worker) > 0) weighted.mean(INCWAGE[is_tech_worker], adjusted_weight[is_tech_worker]) else NA_real_,
        avg_salary_non_tech = if (sum(!is_tech_worker) > 0) weighted.mean(INCWAGE[!is_tech_worker], adjusted_weight[!is_tech_worker]) else NA_real_,
        n_tech = sum(is_tech_worker), .groups = "drop") %>%
      mutate(
        tech_premium = avg_salary_tech - avg_salary_industry,
        tech_premium_pct = (avg_salary_tech / avg_salary_industry - 1) * 100
      ) %>%
      arrange(industry_sector, YEAR) %>%
      group_by(industry_sector) %>%
      mutate(
        avg_salary_tech_smooth = rollmean(avg_salary_tech, k = 3, fill = NA, align = "right"),
        avg_salary_industry_smooth = rollmean(avg_salary_industry, k = 3, fill = NA, align = "right"),
        tech_premium_pct_smooth = (avg_salary_tech_smooth / avg_salary_industry_smooth - 1) * 100
      ) %>%
      ungroup() %>%
      filter(!is.na(avg_salary_tech_smooth))
  }
  
  # =========================================================================
  # TAB 1: OVERVIEW
  # =========================================================================
  
  output$overview_total_plot <- renderPlotly({
    density <- compute_density(input$overview_county)
    
    # Sum QCEW-scaled tech worker estimates across industries for each year.
    estimates <- compute_estimates(input$overview_county) %>%
      group_by(YEAR) %>%
      summarise(total_tech_workers = sum(est_tech_workers, na.rm = TRUE),
                .groups = "drop")
    
    df <- density %>%
      group_by(YEAR) %>%
      summarise(tech_pct_smooth = weighted.mean(tech_pct_smooth, acs_total_workers),
                .groups = "drop") %>%
      left_join(estimates, by = "YEAR")
    
    plot_ly(df, x = ~YEAR) %>%
      add_trace(y = ~tech_pct_smooth, type = "scatter", mode = "lines+markers", name = "Tech Density",
                line = list(color = "#18BC9C", width = 3), marker = list(color = "#18BC9C", size = 8),
                text = ~paste0("Total Tech Workers: ",
                               formatC(round(total_tech_workers), format = "d", big.mark = ",")),
                hovertemplate = "<b>%{x}</b><br>Tech Density: %{y:.2f}%<br>%{text}<extra></extra>") %>%
      plotly_layout("Overall Tech Worker Density (3-Year Rolling Avg)") %>%
      layout(yaxis = list(title = "% Tech Workers", range = c(0, 15)))
  })
  
  output$overview_bar_plot <- renderPlotly({
    density <- compute_density(input$overview_county)
    latest_year <- max(density$YEAR)
    df <- density %>% filter(YEAR == latest_year) %>% arrange(tech_pct_smooth)
    colors <- palette_main[((seq_len(nrow(df)) - 1) %% length(palette_main)) + 1]
    plot_ly(df, y = ~reorder(industry_sector, tech_pct_smooth), x = ~tech_pct_smooth,
            type = "bar", orientation = "h", marker = list(color = colors),
            hovertemplate = "<b>%{y}</b><br>Tech Density: %{x:.2f}%<extra></extra>") %>%
      plotly_layout(paste0("Tech Density by Industry (", latest_year, ")")) %>%
      layout(yaxis = list(title = ""), xaxis = list(title = "% Tech Workers", range = c(0, NA)))
  })
  
  # =========================================================================
  # TAB 2: TECH DENSITY (with estimated tech workers on hover)
  # =========================================================================
  
  output$density_plot <- renderPlotly({
    density <- compute_density(input$density_county)
    estimates <- compute_estimates(input$density_county)
    
    df <- density %>%
      left_join(
        estimates %>% select(YEAR, industry_sector, est_tech_workers, qcew_employment),
        by = c("YEAR", "industry_sector")
      ) %>%
      filter(industry_sector %in% input$density_industries)
    if (nrow(df) == 0) return(plotly_empty())
    
    if (input$density_view == "overlay") {
      p <- plot_ly()
      industries <- sort(unique(df$industry_sector))
      for (i in seq_along(industries)) {
        sub <- df %>% filter(industry_sector == industries[i])
        p <- p %>% add_trace(data = sub, x = ~YEAR, y = ~tech_pct_smooth, type = "scatter", mode = "lines+markers",
                             name = industries[i], line = list(color = palette_main[((i-1) %% length(palette_main))+1], width = 2),
                             marker = list(size = 6),
                             text = ~paste0("Est. Tech Workers: ", formatC(round(est_tech_workers), format = "d", big.mark = ",")),
                             hovertemplate = paste0("<b>", industries[i], "</b><br>Year: %{x}<br>Tech Density: %{y:.2f}%<br>%{text}<extra></extra>"))
      }
      p %>% plotly_layout("Tech Worker Density by Industry (3-Year Rolling Avg)") %>%
        layout(yaxis = list(title = "% Tech Workers"), legend = list(font = list(size = 10)))
    } else {
      plots <- lapply(sort(unique(df$industry_sector)), function(ind) {
        sub <- df %>% filter(industry_sector == ind)
        plot_ly(sub, x = ~YEAR, y = ~tech_pct_smooth, type = "scatter", mode = "lines+markers",
                line = list(color = "#18BC9C", width = 2), marker = list(color = "#2C3E50", size = 6),
                text = ~paste0("Est. Tech Workers: ", formatC(round(est_tech_workers), format = "d", big.mark = ",")),
                hovertemplate = paste0("<b>", ind, "</b><br>Year: %{x}<br>Tech Density: %{y:.2f}%<br>%{text}<extra></extra>")) %>%
          layout(annotations = list(text = ind, xref = "paper", yref = "paper", x = 0.5, y = 1.05,
                                    showarrow = FALSE, font = list(size = 11, family = "Source Sans Pro")),
                 xaxis = list(title = ""),
                 yaxis = list(title = "", range = c(0, 25)))
      })
      subplot(plots, nrows = ceiling(length(plots)/3), shareX = TRUE) %>%
        plotly_layout("Tech Worker Density by Industry (3-Year Rolling Avg)") %>%
        layout(showlegend = FALSE)
    }
  })
  
  # =========================================================================
  # TAB 3: SALARY
  # =========================================================================
  
  output$salary_plot <- renderPlotly({
    df <- compute_salary(input$salary_county) %>%
      filter(industry_sector %in% input$salary_industries)
    if (nrow(df) == 0) return(plotly_empty())
    
    if (input$salary_view == "comparison") {
      plots <- lapply(sort(unique(df$industry_sector)), function(ind) {
        sub <- df %>% filter(industry_sector == ind, !is.na(avg_salary_tech_smooth))
        plot_ly(sub, x = ~YEAR) %>%
          add_trace(y = ~avg_salary_tech_smooth, type = "scatter", mode = "lines+markers",
                    name = "Tech", legendgroup = "Tech", showlegend = (ind == sort(unique(df$industry_sector))[1]),
                    line = list(color = "#18BC9C", width = 2), marker = list(color = "#18BC9C", size = 6),
                    hovertemplate = paste0("<b>", ind, " — Tech</b><br>Year: %{x}<br>Salary: $%{y:,.0f}<extra></extra>")) %>%
          add_trace(y = ~avg_salary_industry_smooth, type = "scatter", mode = "lines+markers",
                    name = "Industry Avg", legendgroup = "Industry Avg", showlegend = (ind == sort(unique(df$industry_sector))[1]),
                    line = list(color = "#E74C3C", width = 2, dash = "dash"), marker = list(color = "#E74C3C", size = 6),
                    hovertemplate = paste0("<b>", ind, " — Industry Avg</b><br>Year: %{x}<br>Salary: $%{y:,.0f}<extra></extra>")) %>%
          layout(annotations = list(text = ind, xref = "paper", yref = "paper", x = 0.5, y = 1.05,
                                    showarrow = FALSE, font = list(size = 11, family = "Source Sans Pro")),
                 xaxis = list(title = ""),
                 yaxis = list(title = ""))
      })
      subplot(plots, nrows = ceiling(length(plots)/3), shareX = TRUE, shareY = TRUE) %>%
        plotly_layout("Tech Worker Salary vs Industry Average (3-Year Rolling Avg)")
    } else {
      plots <- lapply(sort(unique(df$industry_sector)), function(ind) {
        sub <- df %>% filter(industry_sector == ind, !is.na(tech_premium_pct_smooth))
        plot_ly(sub, x = ~YEAR, y = ~tech_premium_pct_smooth, type = "scatter", mode = "lines+markers",
                line = list(color = "#F39C12", width = 2), marker = list(color = "#2C3E50", size = 6),
                hovertemplate = paste0("<b>", ind, "</b><br>Year: %{x}<br>Premium: %{y:.1f}%<extra></extra>")) %>%
          layout(annotations = list(text = ind, xref = "paper", yref = "paper", x = 0.5, y = 1.05,
                                    showarrow = FALSE, font = list(size = 11, family = "Source Sans Pro")),
                 shapes = list(list(type = "line", x0 = 0, x1 = 1, xref = "paper", y0 = 0, y1 = 0,
                                    line = list(color = "#BDC3C7", dash = "dash"))),
                 xaxis = list(title = ""),
                 yaxis = list(title = ""))
      })
      subplot(plots, nrows = ceiling(length(plots)/3), shareX = TRUE, shareY = TRUE) %>%
        plotly_layout("Tech Salary Premium (3-Year Rolling Avg)")
    }
  })
  
  # =========================================================================
  # TAB 4: COUNTIES
  # =========================================================================
  
  output$county_plot <- renderPlotly({
    county_data <- data_sw_pa %>%
      filter(!industry_sector %in% c("Not in labor force", "Other"), County.name %in% input$county_select) %>%
      group_by(YEAR, County.name) %>%
      summarise(total_workers = sum(adjusted_weight), tech_workers = sum(adjusted_weight[is_tech_worker]),
                tech_pct = tech_workers / total_workers * 100, .groups = "drop") %>%
      arrange(County.name, YEAR) %>%
      group_by(County.name) %>%
      mutate(
        tech_pct_smooth = rollmean(tech_pct, k = 3, fill = NA, align = "right"),
        tech_workers_smooth = rollmean(tech_workers, k = 3, fill = NA, align = "right")
      ) %>%
      ungroup() %>%
      filter(!is.na(tech_pct_smooth)) %>%
      mutate(county_short = str_remove(County.name, " PA$"))
    
    y_var <- if (input$county_metric == "pct") ~tech_pct_smooth else ~tech_workers_smooth
    y_label <- if (input$county_metric == "pct") "Tech %" else "Tech Workers"
    fmt <- if (input$county_metric == "pct") "%{y:.2f}%" else "%{y:,.0f}"
    
    p <- plot_ly()
    counties <- sort(unique(county_data$county_short))
    for (i in seq_along(counties)) {
      sub <- county_data %>% filter(county_short == counties[i])
      p <- p %>% add_trace(data = sub, x = ~YEAR, y = y_var, type = "scatter", mode = "lines+markers",
                           name = counties[i], line = list(color = palette_main[((i-1) %% length(palette_main))+1], width = 2),
                           marker = list(size = 6),
                           hovertemplate = paste0("<b>", counties[i], "</b><br>Year: %{x}<br>", y_label, ": ", fmt, "<extra></extra>"))
    }
    p %>% plotly_layout(paste0("County-Level ", y_label, " (3-Year Rolling Avg)")) %>%
      layout(yaxis = list(title = y_label), legend = list(font = list(size = 10)))
  })
  
  # =========================================================================
  # TAB 5: DATA TABLE
  # =========================================================================
  
  output$summary_table <- renderTable({
    estimates <- compute_estimates(input$table_county)
    salary <- compute_salary(input$table_county)
    
    estimates %>%
      left_join(salary %>% select(YEAR, industry_sector, avg_salary_industry_smooth, avg_salary_tech_smooth, tech_premium_pct_smooth),
                by = c("YEAR", "industry_sector")) %>%
      select(Year = YEAR, Industry = industry_sector,
             `Tech % (Smooth)` = tech_pct_smooth, `QCEW Employment` = qcew_employment,
             `Est. Tech Workers` = est_tech_workers,
             `Avg Industry Salary` = avg_salary_industry_smooth,
             `Avg Tech Salary` = avg_salary_tech_smooth,
             `Tech Premium %` = tech_premium_pct_smooth) %>%
      mutate(
        `Tech % (Smooth)` = round(`Tech % (Smooth)`, 2),
        `QCEW Employment` = ifelse(is.na(`QCEW Employment`), "N/A",
                                   formatC(round(`QCEW Employment`), format = "d", big.mark = ",")),
        `Est. Tech Workers` = ifelse(is.na(`Est. Tech Workers`), "N/A",
                                     formatC(round(`Est. Tech Workers`), format = "d", big.mark = ",")),
        `Avg Industry Salary` = ifelse(is.na(`Avg Industry Salary`), "N/A",
                                       paste0("$", formatC(round(`Avg Industry Salary`), format = "d", big.mark = ","))),
        `Avg Tech Salary` = ifelse(is.na(`Avg Tech Salary`), "N/A",
                                   paste0("$", formatC(round(`Avg Tech Salary`), format = "d", big.mark = ","))),
        `Tech Premium %` = ifelse(is.na(`Tech Premium %`), "N/A", round(`Tech Premium %`, 1))
      ) %>%
      arrange(Year, Industry)
  }, striped = TRUE, hover = TRUE, bordered = TRUE, width = "100%")
}

# =============================================================================
shinyApp(ui = ui, server = server)
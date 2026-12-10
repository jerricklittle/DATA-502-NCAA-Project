# Willamette Athletics Spending Dashboard
# Run with the "Run App" button in RStudio, or shiny::runApp()
#
# Expected folder layout (adjust DATA_DIR below if yours differs):
#   app.R
#   www/Bearcat.png
#   clean_data/
#     nwc_sports_ds.csv, nwc_instLevel_ds.csv

library(shiny)
library(shinydashboard)
library(tidyverse)
library(plotly)
library(scales)

# ---- Data ---------------------------------------------------------------
DATA_DIR <- if (dir.exists("clean_data")) "clean_data" else "../clean_data"

nwc_sports <- read_csv(file.path(DATA_DIR, "nwc_sports_ds.csv"),   show_col_types = FALSE)
nwc_instLevel <- read_csv(file.path(DATA_DIR, "nwc_instLevel_ds.csv"), show_col_types = FALSE)

nwc_sports <- nwc_sports %>%
  mutate(
    school_year = paste0(year - 1, "-", year)
  )
nwc_instLevel <- nwc_instLevel %>%
  mutate(
    school_year = paste0(year - 1, "-", year)
  )

# Sports shown in the dashboard (names must match the `sport` column)
keep_sports <- c(
  "Men's Football",
  "Men's Soccer", "Women's Soccer",
  "Men's Baseball", "Women's Softball",
  "Women's Lacrosse",
  "Men's Basketball", "Women's Basketball",
  "Women's Volleyball"
)
win_pct_sports <- nwc_sports %>% filter(sport %in% keep_sports)

wu <- "Willamette University"
nwc <- c( # NWC teams with the exception of Willamette
  "Linfield University", "George Fox University", "Whitworth University",
  "Whitman College", "Pacific University", "University of Puget Sound",
  "Pacific Lutheran University", "Lewis & Clark College"
)

nwc_colors <- c(
  "George Fox University"       = "#002D62",
  "Lewis & Clark College"       = "#F26D21",
  "Linfield University"         = "#5B2C83",
  "Pacific Lutheran University" = "#000000",
  "Pacific University"          = "#E4002B",
  "University of Puget Sound"   = "#7F1734",
  "Whitman College"             = "#1D5FA8",
  "Whitworth University"        = "#CE1126",
  "Willamette University"       = "#C6AA76"
)

school_labels <- c(
  "Willamette University" = "WU", "University of Puget Sound" = "UPS",
  "Lewis & Clark College" = "L&C", "Pacific Lutheran University" = "PLU",
  "Pacific University" = "Pacific", "Whitworth University" = "Whitworth",
  "George Fox University" = "GFU", "Linfield University" = "Linfield",
  "Whitman College" = "Whitman"
)

# ---- Willamette theme ---------------------------------------------------
# Change these values to re-tint the whole dashboard.
wu_maroon      <- "#7A1F2B"
wu_gold        <- "#C6AA76"
wu_maroon_dark <- "#5C1720"

# Logo
logo_src <- "Bearcat.png"

wu_css <- sprintf("
  .skin-red .main-header .logo,
  .skin-red .main-header .navbar { background-color: %1$s; }
  .skin-red .main-header .logo:hover { background-color: %2$s; }
  .skin-red .main-header .navbar .sidebar-toggle:hover { background-color: %2$s; }
  .skin-red .main-header { border-bottom: 3px solid %3$s; }
  .skin-red .main-sidebar { background-color: %2$s; }
  .skin-red .sidebar-menu > li.active > a,
  .skin-red .sidebar-menu > li:hover > a {
    background: %1$s; color: #fff; border-left-color: %3$s; }
  .skin-red .sidebar-menu > li > a { color: #f1dfe2; }
  .content-wrapper, .right-side { background-color: #faf6f6; }
  .box.box-danger { border-top-color: %3$s; }
  .box.box-solid.box-danger > .box-header { background: %1$s; background-color: %1$s; }
  .box.box-solid.box-danger { border: 1px solid %1$s; }
  .box-title, .logo { font-family: Georgia, 'Times New Roman', serif; }
  .wu-brand { display: flex; align-items: center; justify-content: center; gap: 8px; }
  .wu-brand img { height: 34px; width: auto; }
  .selectize-input.focus { border-color: %1$s; box-shadow: 0 0 4px %1$s55; }
  a { color: %1$s; }
  .team-photo { width: 100%%; height: 340px; object-fit: cover; border-radius: 4px; }
  .photo-caption { text-align: center; margin-top: 8px; font-family: Georgia, 'Times New Roman', serif; }
  .overview-text { font-size: 16px; line-height: 1.55; }
  .small-box.bg-red { background-color: %1$s !important; }
  .small-box.bg-yellow { background-color: %3$s !important; }
  .small-box.bg-yellow h3, .small-box.bg-yellow p { color: %2$s !important; }
  .small-box h3 { font-family: Georgia, 'Times New Roman', serif; }
  .goal-callout { margin-top: 18px; padding: 14px 16px; border-left: 5px solid %3$s; background: #f5eeee; border-radius: 4px; }
  .goal-callout h4 { margin: 0 0 6px 0; font-family: Georgia, 'Times New Roman', serif; color: %1$s; }
", wu_maroon, wu_maroon_dark, wu_gold)

# Budget breakdown used on the "Budget Mix" tab (computed once)
expense_breakdown <- nwc_instLevel %>%
  mutate(
    hc_salaries =
      coalesce(real_salary_hdc_men * NUM_HDCOACH_MEN, 0) +
      coalesce(real_salary_hdc_women * NUM_HDCOACH_WOMEN, 0) +
      coalesce(real_salary_hdc_coed * NUM_HDCOACH_COED, 0),
    ac_salaries =
      coalesce(real_salary_asc_men * NUM_ASCOACH_MEN, 0) +
      coalesce(real_salary_asc_women * NUM_ASCOACH_WOMEN, 0) +
      coalesce(real_salary_asc_coed * NUM_ASCOACH_COED, 0),
    recruiting = coalesce(real_recruit_exp, 0),
    operating = real_opexp,
    other = real_grnd_expense - operating - recruiting - hc_salaries - ac_salaries
  )

# sports that willamette competed in 2025, the problem is that track changed groupings
sport_counts <- table(nwc_sports$sport[
  nwc_sports$institution_name == "Willamette University" & nwc_sports$year == 2025
])
sports_all <- sort(names(sport_counts))

sports_nwc <- sort(unique(win_pct_sports$sport[!is.na(win_pct_sports$win_pct)]))

# Years shown on the animated plots
YEAR_MIN <- 2015
YEAR_MAX <- 2025

default_sport <- sports_all[1]

# Small helper for a written takeaway box. Not currently used in the UI; to show
# one, add e.g. takeaway("Your text here") after a tab's plot box.
takeaway <- function(txt) {
  box(width = 12, status = "danger", title = "Takeaway", solidHeader = FALSE,
      collapsible = TRUE, p(txt))
}

# ---- UI -----------------------------------------------------------------
# ---- UI -----------------------------------------------------------------
ui <- dashboardPage(
  skin = "red",
  
  dashboardHeader(
    title = div(class = "wu-brand",
                img(src = logo_src, alt = "Willamette University"),
                span("WU Athletics")),
    titleWidth = 260
  ),
  
  dashboardSidebar(
    width = 260,
    sidebarMenu(
      id = "tabs",
      menuItem("Introduction", tabName = "intro", icon = icon("star")),
      menuItem("Background", tabName = "background", icon = icon("book-open")),
      menuItem("Spending Over Time", tabName = "p1", icon = icon("clock")),
      menuItem("Budget Breakdown", tabName = "p2", icon = icon("chart-pie")),
      menuItem("Spending vs. Win Rate", tabName = "p3", icon = icon("trophy")),
      menuItem("Conclusion", tabName = "conclusion", icon = icon("flag-checkered"))
    )
  ),
  
  dashboardBody(
    tags$head(tags$style(HTML(wu_css))),
    
    tabItems(
      
      # INTRODUCTION ------------------------------------------------------
      tabItem(
        tabName = "intro",
        
        # Presenters and central message
        fluidRow(
          box(
            width = 3, status = "danger",
            img(src = "PLU_Game.jpg", class = "team-photo",
                style = "object-position: 10% center;",
                alt = "Jerrick Little playing football"),
            div(class = "photo-caption",
                strong("Jerrick Little"), br(),
                "WU Football RB")
          ),
          
          box(
            width = 6, status = "danger", solidHeader = TRUE,
            title = "The McIlroy-Lewis All-Sports Trophy",
            
            div(class = "overview-text",
                h3("A decade of falling short of the top half",
                   style = paste0("color:", wu_maroon,
                                  "; font-family: Georgia; font-weight: bold;")),
                
                p("The McIlroy-Lewis All-Sports Trophy recognizes overall athletic excellence among Northwest Conference institutions each academic year."),
                
                p(strong("Since 2016, Willamette has not finished in the top half of the standings.")),
                
                tags$hr()
            ),   
            div(class = "goal-callout",
                h4("Our central recommendation",
                   style = paste0("color:", wu_maroon,
                                  "; font-family: Georgia;")),
                
                p("Willamette should evaluate how its athletic budget is allocated and prioritize investment in areas where it falls behind NWC peers to strengthen the student-athlete experience and support competitive success.")
            )
          ),
          
          box(
            width = 3, status = "danger",
            img(src = "Jenna_photo2.jpeg", class = "team-photo",
                style = "object-position: 45% center;",
                alt = "Jenna Hopkins playing softball"),
            div(class = "photo-caption",
                strong("Jenna Hopkins"), br(),
                "WU Softball INF")
          )
        ),
        
        # Headline statistics
        fluidRow(
          valueBox(
            "1994",
            "Willamette's last McIlroy-Lewis All-Sports Trophy",
            icon = icon("trophy"),
            color = "yellow",
            width = 4
          ),
          
          valueBox(
            "7th of 9",
            "Willamette's 2025-26 All-Sports finish",
            icon = icon("ranking-star"),
            color = "red",
            width = 4
          ),
          
          valueBox(
            "Since 2016",
            "Willamette has ranked 5th or lower",
            icon = icon("poo"),
            color = "yellow",
            width = 4
          )
        ),
        
        # Introduction navigation
        fluidRow(
          box(
            width = 12, status = "danger",
            div(style = "text-align: center; padding: 8px;",
                h4("Explore the analysis"),
                actionLink("go_background", "Start with the background"),
                "  |  ",
                actionLink("go_spend", "Explore the spending trends"),
                "  |  ",
                actionLink("go_budget", "Explore the budget breakdown"),
                "  |  ",
                actionLink("go_win", "Explore spending and performance")
            )
          )
        )
      ),
      
      # BACKGROUND --------------------------------------------------------
      tabItem(
        tabName = "background",
        
        fluidRow(
          box(
            width = 12, status = "danger", solidHeader = TRUE,
            title = "The Question We Investigated",
            
            h3(
              "How has Willamette's athletic performance and budget investment compared with other NWC schools over the past decade?",
              style = paste0("color:", wu_maroon,
                             "; font-family: Georgia;")
            )
          )
        ),
        
        fluidRow(
          box(
            width = 4, status = "danger",
            title = "Athletic Spending",
            icon("database"),
            p("Athletic department data came from the U.S. Department of Education's Equity in Athletics Data Analysis (EADA) tool.")
          ),
          
          box(
            width = 4, status = "danger",
            title = "Athletic Performance",
            icon("trophy"),
            p("Conference winning percentages were scraped from Northwest Conference school athletics websites.")
          ),
          
          box(
            width = 4, status = "danger",
            title = "Inflation Adjustment",
            icon("dollar-sign"),
            p("Historical financial values were adjusted to 2025 dollars using the Higher Education Price Index (HEPI), published by the Commonfund Institute.")
          )
        ),
        
        fluidRow(
          box(
            width = 12, status = "danger", solidHeader = TRUE,
            title = "What We Measured",
            
            fluidRow(
              column(
                width = 6,
                h4("Financial measures",
                   style = paste0("color:", wu_maroon, ";")),
                tags$ul(
                  tags$li(strong("Total expenses:"), " Overall institutional athletic spending."),
                  tags$li(strong("Operating expenses per athlete:"), " Operating expenses relative to the number of student-athletes."),
                  tags$li(strong("Coaching salaries:"), " Head and assistant coach salary expenses."),
                  tags$li(strong("Recruiting and other expenses:"), " Additional categories within the athletic department budget.")
                )
              ),
              
              column(
                width = 6,
                h4("Performance measure",
                   style = paste0("color:", wu_maroon, ";")),
                tags$ul(
                  tags$li(strong("Conference winning percentage:"), " The proportion of conference competitions won."),
                  tags$li(strong("NWC comparisons:"), " Willamette's spending is compared with the median of the other NWC institutions.")
                )
              )
            )
          )
        )
      ),
      # Plot 1 -----------------------------------------------------------
      tabItem("p1",
              box(width = 3, title = "Filters", status = "danger", solidHeader = TRUE,
                  selectInput("p1_sport", "Sport", choices = c("All Sports", sports_all), selected = "All Sports")),
              box(width = 9, plotlyOutput("p1_plot", height = "520px"))
      ),
      # Plot 2 -----------------------------------------------------------
      tabItem("p2",
              box(width = 12, plotlyOutput("p2_plot", height = "520px"),
                  helpText("Press Play or drag the slider under the plot to move through the years."))
      ),
      # Plot 3 -----------------------------------------------------------
      tabItem("p3",
              box(width = 3, title = "Filters", status = "danger", solidHeader = TRUE,
                  radioButtons("p3_metric", "Spending measure",
                               choices = c("Operating expense per athlete" = "real_opexp_athlete",
                                           "Total expenses" = "real_expense")),
                  selectInput("p3_sport", "Sport", choices = c("All Sports", sports_nwc),
                              selected = "All Sports"),
                  helpText("Press Play or drag the slider under the plot to move through the years.")),
              box(width = 9, plotlyOutput("p3_plot", height = "560px"))
      ),
      # CONCLUSION -------------------------------------------------------
      tabItem(
        tabName = "conclusion",
        
        fluidRow(
          box(
            width = 12, status = "danger", solidHeader = TRUE,
            title = "What the Evidence Suggests",
            
            h3(
              "These are some possible reasons Willamette has lagged behind in the McIlroy-Lewis All-Sports Trophy Competition:",
              style = paste0("color:", wu_maroon,
                             "; font-family: Georgia;")
            ),
            box(
              width = 4, status = "danger",
              h2("01", style = paste0("color:", wu_maroon, ";")),
              h4("Willamette historically spends less on athletics, especially since 2015")
            ),
            
            box(
              width = 4, status = "danger",
              h2("02", style = paste0("color:", wu_maroon, ";")),
              h4("Coaching salaries are competitive, but investment into athletes lags")
            ),
            
            box(
              width = 4, status = "danger",
              h2("03", style = paste0("color:", wu_maroon, ";")),
              h4("Higher athletic spending is correlated with better athletic performance")
            )
          )
        ),
        
        fluidRow(
          box(
            width = 12, status = "danger", solidHeader = TRUE,
            title = "Our Recommendation",
            
            h3(
              "Evaluate opportunities to increase investment in the areas where Willamette falls behind NWC peers, particularly operating resources that more directly support student-athletes and their teams.",
              style = paste0("color:", wu_maroon,
                             "; font-family: Georgia; font-weight: bold;")
            ),
            
            div(class = "goal-callout",
                h4("Looking Ahead"),
                p("Investing in our athletic programs is about more than improving standings. It is about creating an environment where student-athletes can thrive, compete, and fully participate in the Willamette experience. Strengthening our athletic resources supports both our competitive ambitions and our commitment to developing students through athletics.")
            )
          )
        ),
        
        fluidRow(
          box(
            width = 12, status = "danger",
            div(style = "text-align: center; padding: 8px;",
                h4("Revisit the evidence"),
                actionLink("back_spend", "Spending Over Time"),
                "  |  ",
                actionLink("back_budget", "Budget Breakdown"),
                "  |  ",
                actionLink("back_win", "Spending vs. Win Rate")
            )
          )
        )
      )
    )
  )
)

# ---- Server -------------------------------------------------------------
server <- function(input, output, session) {
  # Navigation from the Introduction page
  observeEvent(input$go_background, updateTabItems(session, "tabs", "background"))
  observeEvent(input$go_spend, updateTabItems(session, "tabs", "p1"))
  observeEvent(input$go_budget, updateTabItems(session, "tabs", "p2"))
  observeEvent(input$go_win, updateTabItems(session, "tabs", "p3"))
  
  # Navigation from the Conclusion page
  observeEvent(input$back_spend, updateTabItems(session, "tabs", "p1"))
  observeEvent(input$back_budget, updateTabItems(session, "tabs", "p2"))
  observeEvent(input$back_win, updateTabItems(session, "tabs", "p3"))
  
  # Plot 1: expenses by year
    output$p1_plot <- renderPlotly({
      if (input$p1_sport == "All Sports") {
        pts <- nwc_instLevel %>%
          filter(institution_name %in% nwc) %>%
          mutate(
            real_expense = real_grnd_expense,
            hover = paste0(
              "<b>", institution_name, "</b><br>",
              "Year: ", year, "<br>",
              "Total Expenses: ", dollar(real_expense)
            )
          )
        wu_pts <- nwc_instLevel %>%
          filter(institution_name == wu) %>%
          mutate(
            real_expense = real_grnd_expense,
            hover = paste0(
              "<b>", institution_name, "</b><br>",
              "Year: ", year, "<br>",
              "Total Expenses: ", dollar(real_expense)
            )
          )
      } else {
        pts <- nwc_sports %>%
          filter(sport == input$p1_sport, institution_name %in% nwc) %>%
          mutate(
            hover = paste0(
              "<b>", institution_name, "</b><br>",
              "Year: ", year, "<br>",
              "Total Expenses: ", dollar(real_expense)
            )
          )
        wu_pts <- nwc_sports %>%
          filter(sport == input$p1_sport, institution_name == wu) %>%
          mutate(
            hover = paste0(
              "<b>", institution_name, "</b><br>",
              "Year: ", year, "<br>",
              "Total Expenses: ", dollar(real_expense)
            )
          )
      }
      shiny::validate(need(nrow(pts) > 0, "No data for this sport."))
      
      p <- ggplot(pts, aes(x = year, y = real_expense)) +
        geom_point(alpha = .4, aes(color = "Other NWC Schools", text = hover)) +
        geom_smooth(se = FALSE, alpha = .5, aes(color = "Other NWC Schools"),
                    method = "loess", formula = y ~ x) +
        geom_point(data = wu_pts, aes(color = "Willamette University", text = hover)) +
        geom_smooth(data = wu_pts, se = FALSE, aes(color = "Willamette University"),
                    method = "loess", formula = y ~ x) +
        theme_light() +
        theme(plot.caption.position = "plot", legend.position = "top") +
        scale_y_continuous(labels = scales::label_dollar(), 
                           limits = c(0, max(bind_rows(pts, wu_pts)$real_expense, na.rm = T))) +
        scale_x_continuous(
          breaks = sort(unique(pts$year))[seq(1, length(unique(pts$year)), by = 5)],
          labels = sort(unique(pts$school_year))[seq(1, length(unique(pts$year)), by = 5)]
        ) +
        scale_color_manual(values = c("Willamette University" = wu_maroon,
                                      "Other NWC Schools" = "grey70")) +
        labs(x = "School Year", y = "Total Expenses (real $)",
             color = "Institution")
    
    # Convert ggplot to interactive Plotly
    ggplotly(p, tooltip = "text") %>%
      layout(
        title = list(text = paste0("<b>Willamette Historically Spends Less on Athletics</b>",
                                   "<br><sup>Sources: U.S. Department of Education (EADA) and the Commonfund Institute (HEPI, 2025 dollars)</sup>"),
                     xanchor = "left", x = 0, font = list(size = 17), yanchor = "top", y = 1, pad=list(t=18)),
        legend = list(orientation = "h", x = 0, xanchor = "left", y = 1),
        margin = list(t = 80)
      ) %>%
      plotly::config(displayModeBar = FALSE)
    
  })
  
  # Plot 2: Willamette's budget mix vs NWC median (dollars), animated by year
  output$p2_plot <- renderPlotly({
    d <- expense_breakdown %>%
      filter(year >= YEAR_MIN, year <= YEAR_MAX) %>%
      select(year, school_year, institution_name, operating, recruiting, hc_salaries, ac_salaries, other) %>%
      pivot_longer(c(operating, recruiting, hc_salaries, ac_salaries, other),
                   names_to = "category", values_to = "amount") %>%
      group_by(year, category) %>%
      mutate(nwc_median = median(amount[institution_name %in% nwc], na.rm = TRUE)) %>%
      ungroup() %>%
      filter(institution_name == wu) %>%
      mutate(difference = amount - nwc_median,
             category = dplyr::recode(category,
                                      operating = "Operating expenses", recruiting = "Recruiting",
                                      hc_salaries = "Head coach salaries",
                                      ac_salaries = "Assistant coach salaries",
                                      other = "Other expenses"),
             bar_color = if_else(difference > 0, wu_gold, wu_maroon),
             hover = paste0("<b>", category, "</b><br>",
                            "School Year: ", school_year, "<br>",
                            "Willamette: ", scales::dollar(amount), "<br>",
                            "NWC median: ", scales::dollar(nwc_median), "<br>",
                            "Difference: ", scales::dollar(difference))) %>%
      filter(!is.na(difference)) %>%
      # fixed category order so bars don't reshuffle while animating
      mutate(category = factor(
        category,
        levels = c("Other expenses", "Operating expenses", "Recruiting",
                   "Assistant coach salaries", "Head coach salaries")
      )) %>%
      arrange(year, category)
    shiny::validate(need(nrow(d) > 0, "No Willamette data for these years."))
    
    rng <- range(c(0, d$difference))
    pad <- 0.08 * diff(rng)
    
    plot_ly(
      d,
      x = ~difference, y = ~category,
      frame = ~school_year,
      ids = ~category,
      type = "bar", orientation = "h",
      marker = list(color = ~bar_color),
      text = ~hover, hoverinfo = "text", textposition = "none"
    ) %>%
      layout(
        margin = list(t = 60, r = 25),
        title = list(text = paste0("<b>Willamette's Direct Athlete Investment Consistently Lags Behind the NWC</b>",
                                   "<br><sup>Sources: U.S. Department of Education (EADA) and the Commonfund Institute (HEPI); Financial values adjusted to 2025 dollars.</sup>"),
                     xanchor = "left", x = 0),
        xaxis = list(title = "Difference From the NWC Median($)", tickformat = "$,.0f",
                     range = c(rng[1] - pad, rng[2] + pad), zeroline = FALSE),
        yaxis = list(title = "", automargin = TRUE),
        showlegend = FALSE,
        shapes = list(list(type = "line", x0 = 0, x1 = 0, y0 = 0, y1 = 1, yref = "paper",
                           line = list(dash = "dash", color = "black", width = 1)))
      ) %>%
      animation_opts(frame = 1700, transition = 700, easing = "cubic-in-out", redraw = FALSE) %>%
      animation_slider(currentvalue = list(prefix = "School Year: ", font = list(color = wu_maroon), xanchor = "left"), y = -.1) %>%
      animation_button(x = 1, xanchor = "right", y = -.31, yanchor = "bottom") %>%
      plotly::config(displayModeBar = FALSE)
  })
  
  # Plot 3: Win pct vs spending, animated by year (NWC schools + Willamette)
  output$p3_plot <- renderPlotly({
    req(input$p3_sport)
    metric_label <- if (input$p3_metric == "real_expense") "Total Expenses (real $)"
    else "Operating Expense per Athlete (real $)"
    
    if (input$p3_sport == "All Sports") {
      d <- nwc_instLevel %>%
        filter(
          !is.na(all_win_pct),
          year >= YEAR_MIN, year <= YEAR_MAX,
          institution_name %in% c(nwc, wu)
        ) %>%
        mutate(
          win_pct = all_win_pct,
          spend = if (input$p3_metric == "real_expense") {
            real_grnd_expense
          } else {
            real_opexp_athlete
          },
          group = factor(
            if_else(institution_name == wu,
                    "Willamette University", "Other NWC Schools"),
            levels = c("Other NWC Schools", "Willamette University")
          ),
          hover = paste0(
            "<b>", institution_name, "</b><br>",
            "School Year: ", school_year, "<br>",
            "Conference Win Rate: ", round(win_pct, 3), "<br>",
            metric_label, ": ", scales::dollar(spend)
          )
        ) %>%
        filter(!is.na(spend)) %>%
        arrange(year, group)
    } else {
      d <- win_pct_sports %>%
        filter(
          !is.na(win_pct),
          year >= YEAR_MIN, year <= YEAR_MAX,
          sport == input$p3_sport,
          institution_name %in% c(nwc, wu)
        ) %>%
        mutate(
          real_opexp_athlete = real_opexp / n_athletes,
          spend = .data[[input$p3_metric]],
          group = factor(
            if_else(institution_name == wu,
                    "Willamette University", "Other NWC Schools"),
            levels = c("Other NWC Schools", "Willamette University")
          ),
          hover = paste0(
            "<b>", institution_name, "</b><br>",
            "School Year: ", school_year, "<br>",
            "Conference Win Rate: ", round(win_pct, 3), "<br>",
            metric_label, ": ", scales::dollar(spend)
          )
        ) %>%
        filter(!is.na(spend)) %>%
        arrange(year, group)
    }
    shiny::validate(need(nrow(d) > 0, "No data for this selection."))
    
    trend <- d %>%
      group_by(school_year) %>%
      group_modify(~ {
        fit <- lm(spend ~ win_pct, data = .x)
        x_vals <- seq(0, 1, length.out = 100)
        tibble(
          win_pct = x_vals,
          spend = predict(fit, newdata = data.frame(win_pct = x_vals)),
          trace_group = "Trendline"
        )
      }) %>%
      ungroup()
    
    plot_ly(
      d,
      x = ~win_pct, y = ~spend,
      color = ~group,
      colors = c("Other NWC Schools" = "grey70", "Willamette University" = wu_maroon),
      frame = ~school_year,
      ids = ~institution_name,      # keeps each school's point identity so it glides between years
      text = ~hover, hoverinfo = "text",
      type = "scatter", mode = "markers",
      marker = list(size = 14, opacity = 0.8, line = list(color = "white", width = 1))
    ) %>%
      add_trace(
        data = trend, x = ~win_pct, y = ~spend, frame = ~school_year,
        type = "scatter", mode = "lines", inherit = FALSE, showlegend = FALSE,
        hoverinfo = "skip", line = list(color = "black", width = 2, connectgaps = F)
      ) %>%
      layout(
        title = list(text = paste0("<b>Schools That Spend More Tend to Win More</b>",
                                   "<br><sup>Sources: U.S. Department of Education (EADA) and the Commonfund Institute (HEPI, 2025 dollars)</sup>"),
                     xanchor = "left", x = 0, font = list(size = 17), yanchor = "top", y = 1, pad=list(t=18)),
        xaxis = list(title = "Conference Win Rate", zeroline = F, range = c(-0.05, 1.05)),
        yaxis = list(title = metric_label, tickprefix = "$", tickformat = ",.0f",
                     range = c(0, max(d$spend) * 1.1), nticks = 5),
        legend = list(title = list(text = "Institution"), orientation = "h", x = 0, xanchor = "left", y = 1.1),
        margin = list(t = 80, r = 25)
      ) %>%
      animation_opts(frame = 1700, transition = 700, easing = "cubic-in-out", redraw = T) %>%
      animation_slider(currentvalue = list(prefix = "School Year: ", font = list(color = wu_maroon), xanchor = "left"), y = -.1) %>%
      animation_button(x = 1, xanchor = "right", y = -.31, yanchor = "bottom") %>%
      plotly::config(displayModeBar = FALSE)
  })
}

shinyApp(ui, server)
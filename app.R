# =============================================================================
# Mount Holyoke College Enrollment Factbook
# Shiny dashboard for enrollment, race/ethnicity, first generation, and aid cohort
# reporting.
#
# Primary data source:
#   enrolled.csv (latest version May 8, 2026)
#
# Expected use:
#   This app is designed as a reusable enrollment reporting template. Future
#   replications can update the data file, institutional colors, category labels,
#   and tab-specific definitions while preserving the overall structure.
#
# Major sections:
#   1. Theme and color definitions
#   2. UI helper functions
#   3. User interface
#   4. Server logic
#
# Notes for future reuse:
#   - Keep category level vectors near the color definitions so chart/table order
#     is easy to update.
#   - Keep data cleaning and derived variables inside raw_data().
#   - Keep filtering logic centralized in filtered_data().
#   - Keep tab-specific summaries in the TAB OUTPUTS section.
# =============================================================================

library(shiny)
library(bslib)
library(dplyr)
library(DT)
library(plotly)
library(tidyr)
library(scales)
library(shinyWidgets)

# ==========================================
# 1. THEME & COLORS DEFINITION
# ==========================================

# Institutional color palette.
# These constants are reused throughout the UI, charts, tables, and custom CSS.
mhc_blue <- "#004967"
mhc_orange <- "#FF9E1B"
mhc_sky_blue <- "#00A9E0"
mhc_bright_blue <- "#0072CE"
mhc_green <- "#84BD00"
mhc_purple <- "#B30882"
mhc_dark_blue <- "#003C71"
mhc_brown <- "#804000"
mhc_gray <- "#555555"
mhc_light_gray <- "#e0e0e0"
mhc_font <- "Century Gothic, sans-serif"

# Reusable CSS builder for blue section headers.
#
# Arguments:
#   padding: Internal spacing for the header.
#   font_size: Header font size.
#   font_weight: Header font weight.
#   text_align: Text alignment.
#   mt: Top margin.
#   mb: Bottom margin.
#   extra: Optional additional CSS string appended to the style.
#
# Returns:
#   A single CSS style string used in div(style = ...).
mhc_blue_header_style <- function(
    padding = "10px",
    font_size = "16px",
    font_weight = "bold",
    text_align = "center",
    mt = "10px",
    mb = "10px",
    extra = ""
) {
  paste0(
    "background-color: ", mhc_blue, "; ",
    "color: white; ",
    "padding: ", padding, "; ",
    "font-weight: ", font_weight, "; ",
    "font-size: ", font_size, "; ",
    "text-align: ", text_align, "; ",
    "border-radius: 4px; ",
    "margin-top: ", mt, "; ",
    "margin-bottom: ", mb, "; ",
    extra
  )
}

# Bootstrap theme used by the full Shiny app.
# To replicate this app for another institution, update primary/secondary colors
# and font settings here.
mhc_theme <- bs_theme(
  version = 5,
  bootswatch = "lumen",
  primary = mhc_blue,
  secondary = mhc_orange,
  base_font = mhc_font,
  heading_font = mhc_font
)

# Color mapping for broad enrollment, first generation, and aid cohort charts.
# Names must match the category values created in raw_data() or filtered_data().
mhc_colors <- c(
  "International" = mhc_green,
  "Students of Color" = mhc_bright_blue,
  "White or Unspecified" = mhc_orange,
  "First Generation" = mhc_orange,
  "Not First Generation" = mhc_sky_blue,
  "Pell Grant-Low Income" = mhc_green,
  "Federal Loans-Middle Income" = mhc_orange,
  "No Need or International" = mhc_bright_blue
)

# Color mapping for the Multiracial View tab.
# The order of this named vector is also used as the display order for identities.
multi_colors <- c(
  "Asian" = mhc_purple,
  "Black or African American" = mhc_dark_blue,
  "American Indian/Alaska Native" = mhc_green,
  "Hispanic/Latino" = mhc_sky_blue,
  "Native Hawaiian/Pacific Islander" = mhc_brown,
  "White" = mhc_orange
)

# Ordered levels used for charts and tables.
# Keeping these as standalone vectors makes category order easier to maintain.
broad_race_levels <- c(
  "International",
  "Students of Color",
  "White or Unspecified"
)

firstgen_levels <- c(
  "First Generation",
  "Not First Generation"
)

aid_levels <- c(
  "No Need or International",
  "Federal Loans-Middle Income",
  "Pell Grant-Low Income"
)

domestic_aid_levels <- c(
  "No Federal Need Aid",
  "Federal Loans-Middle Income",
  "Pell Grant-Low Income"
)

# ==========================================
# 2. UI HELPER FUNCTIONS
# ==========================================

# Footer used at the bottom of tab cards.
#
# Arguments:
#   include_link: If TRUE, displays the shared enrollment reports folder link.
#   custom_note: Optional italicized note shown above the timestamp.
#
# Returns:
#   A styled Shiny div containing footer text, optional link, optional note, and
#   a dynamic timestamp.
mhc_footer <- function(include_link = FALSE, custom_note = NULL) {
  current_time <- format(Sys.time(), "%m/%d/%Y %I:%M:%S %p")
  div(
    style = paste0(
      "background-color: ", mhc_blue, "; color: white; padding: 15px; ",
      "text-align: center; margin-top: 15px; clear: both; border-radius: 4px;"
    ),
    if (include_link) {
      div(
        style = "margin-bottom: 12px;",
        div(
          strong("Registrar Enrollment Reports are available in this shared folder:"),
          style = "font-size: 16px; margin-bottom: 4px;"
        ),
        div(
          a(
            "https://drive.google.com/drive/folders/1ZRZZOEvCuqvUbzOGF5ydC30UMSRzLp6Z?usp=drive_link",
            href = "https://drive.google.com/drive/folders/1ZRZZOEvCuqvUbzOGF5ydC30UMSRzLp6Z?usp=drive_link",
            style = paste0("color: ", mhc_sky_blue, "; text-decoration: underline; font-size: 14px;")
          )
        )
      )
    },
    if (!is.null(custom_note)) {
      div(em(custom_note), style = "font-size: 14px; margin-bottom: 8px;")
    },
    div(
      strong(paste("Institutional Research and Effectiveness | Last Updated:", current_time)),
      style = "font-size: 14px;"
    )
  )
}

# ==========================================
# 3. USER INTERFACE
# ==========================================

# Main application UI.
#
# page_navbar() creates the top navigation tabs. A global sidebar controls filters
# used across all reporting tabs:
#   - View as counts or percentages
#   - Fiscal year range
#   - Time status
#   - Semester
#   - Academic level
#   - Enrollment status
#   - IPEDS reported gender
#   - Whether to include international race in race breakdowns
ui <- page_navbar(
  title = "Mount Holyoke College Enrollment Factbook",
  theme = mhc_theme,
  fillable = FALSE,
  
  # Custom CSS for shinyWidgets pickerInput controls.
  # This keeps dropdown styling aligned with the dashboard theme.
  header = tags$head(
    tags$style(HTML(paste0("
      .bootstrap-select > .dropdown-toggle,
      .bootstrap-select > .dropdown-toggle:active,
      .bootstrap-select > .dropdown-toggle:focus,
      .bootstrap-select > .dropdown-toggle:hover {
        background-color: #ffffff !important;
        border: 1px solid #cccccc !important;
        border-radius: 4px !important;
        color: ", mhc_gray, " !important;
        box-shadow: inset 0 1px 1px rgba(0,0,0,0.075) !important;
        height: 38px !important;
        outline: none !important;
        font-family: ", mhc_font, " !important;
      }
      .bootstrap-select .dropdown-menu li.selected a {
        background-color: ", mhc_blue, " !important;
        color: white !important;
      }
      .bootstrap-select .dropdown-menu li.selected a span.check-mark {
        color: white !important;
      }
      .bootstrap-select .bs-actionsbox .btn {
        font-family: ", mhc_font, " !important;
      }
      .bootstrap-select .dropdown-menu li a span.text {
        font-family: ", mhc_font, " !important;
      }
    ")))
  ),
  nav_spacer(),
  
  # Global filter sidebar shared by all tabs.
  sidebar = sidebar(
    title = "Explore the data",
    width = 300,
    radioButtons(
      "view_type", "View data as:",
      choices = c("Number of Students" = "count", "Percentages" = "percent")
    ),
    sliderInput(
      "year_range", "Fiscal Years:",
      min = 2010, max = 2030, value = c(2020, 2025), sep = ""
    ),
    selectInput(
      "time_status", "Time Status:",
      choices = c("All", "Full-Time", "Part-Time"),
      selected = "All"
    ),
    selectInput(
      "semester", "Semester:",
      choices = c("Fall", "Spring", "Summer", "Winter"),
      selected = "Fall"
    ),
    selectInput(
      "level", "Level:",
      choices = c("All", "Undergraduate" = "UG", "Graduate" = "GR"),
      selected = "UG"
    ),
    pickerInput(
      "enroll_status", "Enroll Status:",
      choices = c("Continuing Undergraduate", "New Transfer", "New First Year", "Undergraduate Non-Degree"),
      selected = c("Continuing Undergraduate", "New Transfer", "New First Year", "Undergraduate Non-Degree"),
      multiple = TRUE,
      options = list(
        `actions-box` = TRUE,
        `selected-text-format` = "count > 2",
        `none-selected-text` = "None Selected"
      )
    ),
    selectInput(
      "gender", "IPEDS Reported Gender:",
      choices = c("All", "Female" = "F", "Male" = "M"),
      selected = "All"
    ),
    radioButtons("include_intl", "Include International Race:", choices = c("No", "Yes"), selected = "No")
  ),
  
  # Enrollment tab:
  # Shows broad race/ethnicity enrollment chart and detailed race/ethnicity table.
  nav_panel(
    "Enrollment",
    card(full_screen = TRUE, uiOutput("header_enrollment_chart"), plotlyOutput("enrollment_chart", height = "400px")),
    card(uiOutput("header_enrollment_table"), DTOutput("enrollment_table"), mhc_footer(include_link = TRUE))
  ),
  
  # Multiracial View tab:
  # Shows all selected racial/ethnic identities. Students may appear in multiple
  # categories, so counts and percentages can total more than 100%.
  nav_panel(
    "Multiracial View",
    card(
      full_screen = TRUE,
      uiOutput("header_multi_chart"),
      uiOutput("multi_chart_ui"),
      
      # Custom legend for the grouped multiracial identity chart.
      div(
        style = paste0(
          "display: flex; flex-direction: column; align-items: center; gap: 8px; ",
          "margin-top: 10px; font-family: ", mhc_font, "; font-size: 13px;"
        ),
        div(
          style = "display: flex; justify-content: center; flex-wrap: wrap; gap: 15px;",
          lapply(names(multi_colors)[1:3], function(race) {
            div(
              style = "display: flex; align-items: center; gap: 5px;",
              div(style = paste0("width: 15px; height: 15px; background-color: ", multi_colors[[race]], ";")),
              span(race)
            )
          })
        ),
        div(
          style = "display: flex; justify-content: center; flex-wrap: wrap; gap: 15px;",
          lapply(names(multi_colors)[4:6], function(race) {
            div(
              style = "display: flex; align-items: center; gap: 5px;",
              div(style = paste0("width: 15px; height: 15px; background-color: ", multi_colors[[race]], ";")),
              span(race)
            )
          })
        )
      )
    ),
    card(
      uiOutput("header_multi_table"),
      DTOutput("multi_table"),
      mhc_footer(
        include_link = FALSE,
        custom_note = "Note. Prior to Fall 2021 U.S. legal permanent residents were counted as international students"
      )
    )
  ),
  
  # First Generation tab:
  # Excludes students with unspecified first generation status in the main chart
  # and table, then separately summarizes reported vs. unspecified records.
  nav_panel(
    "First Generation",
    card(full_screen = TRUE, uiOutput("header_firstgen_chart"), plotlyOutput("firstgen_chart", height = "400px")),
    card(
      uiOutput("header_firstgen_table"),
      DTOutput("firstgen_table"),
      div(
        style = mhc_blue_header_style(
          padding = "6px",
          font_size = "13px",
          font_weight = "bold",
          mt = "0px",
          mb = "0px",
          extra = "font-style: italic;"
        ),
        "Note. Above table and chart excludes students with unspecifed first generation status."
      ),
      DTOutput("firstgen_summary_table"),
      mhc_footer(include_link = FALSE)
    )
  ),
  
  # Aid Cohort tab:
  # Shows aid cohort enrollment for all filtered students and a separate domestic
  # aid cohort table excluding international students.
  nav_panel(
    "Aid Cohort",
    card(full_screen = TRUE, uiOutput("header_aid_chart"), plotlyOutput("aid_chart", height = "400px")),
    card(
      uiOutput("header_aid_table"),
      DTOutput("aid_table"),
      uiOutput("header_aid_domestic_table"),
      DTOutput("aid_domestic_table"),
      mhc_footer(include_link = FALSE)
    )
  ),
  
  # Data Definitions tab:
  # Static documentation shown inside the app for users interpreting the reports.
  nav_panel(
    "Data Definitions",
    card(
      HTML("
      <style>
        .data-definitions-list li {
          margin-bottom: 1.25em;
        }
        .data-definitions-list a {
          color: #0072CE;
          text-decoration: underline;
        }
        .data-definitions-note {
          margin-top: 20px;
        }
      </style>

      <ul class='data-definitions-list'>
        <li>
          <u>Enrollment</u> represents <u>IPEDS Reported Race/Ethnicity</u> categories as defined by the U.S. Department of Education - IPEDS:
          <a href='https://surveys.nces.ed.gov/ipeds/public/glossary' target='_blank'>
            https://surveys.nces.ed.gov/ipeds/public/glossary
          </a>
        </li>
        <li>
          Prior to Fall 2021, Mount Holyoke counted U.S. legal permanent residents as international students.
        </li>
        <li>
          <u>IPEDS Reported Gender</u> categories are defined by the U.S. Department of Education - IPEDS:
          <a href='https://nces.ed.gov/ipeds/Home/UseTheData' target='_blank'>
            https://nces.ed.gov/ipeds/Home/UseTheData
          </a>
        </li>
        <li>
          <b>MHC Data Source:</b> Ellucian Colleague Student/Student Profile
        </li>
        <li>
          <b>Fall data displayed is as of Mount Holyoke's enrollment census snapshot taken on October 15th of each academic year. Spring data are sourced from a snapshot taken on February 20th of each academic year.</b>
        </li>
        <li>  
          Domestic Students of Color include: American Indian/Alaska Native, Asian American, Black or African American, Hispanic/Latino, Multiple and Native Hawaiian/Pacific Islander.
        </li>  
      </ul>

      <br>

      <b>Student types include:</b>
      <ul class='data-definitions-list'>
        <li>
          <u>New First Year</u> students have no prior postsecondary undergraduate experience.
        </li>
        <li>
          <u>Continuing Undergraduates</u> are students who have completed at least one semester at Mount Holyoke.
        </li>
        <li>
          <u>New Transfer</u> students are students who are enrolled in their first semester at Mount Holyoke yet who have prior postsecondary undergraduate experience.
        </li>
        <li>
          <u>Undergraduate Non-Degree</u> includes students who are enrolled in classes, but are not pursuing an undergraduate degree.
        </li>
      </ul>

      <br>

      <b>Time Status</b>
      <ul class='data-definitions-list'>
        <li>
          <u>Full-time</u> undergraduate students are enrolled in 12 or more credits per semester.
        </li>
        <li>
          <u>Part-time</u> undergraduate students are enrolled in fewer than 12 credits per semester.
        </li>
      </ul>
    ")
    )
  )
)

# ==========================================
# 4. SERVER LOGIC
# ==========================================

server <- function(input, output, session) {
  
  # ---------------------------------------------------------
  # DYNAMIC BLUE HEADERS
  # ---------------------------------------------------------
  
  # Small helper for rendering consistent blue section headers throughout tabs.
  #
  # Arguments:
  #   text: Header text to display.
  #   mt: CSS margin-top value.
  #   mb: CSS margin-bottom value.
  blue_header <- function(text, mt = "10px", mb = "10px") {
    div(
      style = mhc_blue_header_style(mt = mt, mb = mb),
      text
    )
  }
  
  # Tab/card headers. These react to user-selected filters where appropriate.
  output$header_enrollment_chart <- renderUI({
    blue_header(paste(input$semester, "Enrollment by Race/Ethnicity (Broad)"))
  })
  
  output$header_enrollment_table <- renderUI({
    title_text <- ifelse(
      input$include_intl == "Yes",
      paste(input$semester, "Enrollment by Race/Ethnicity All Students"),
      paste(input$semester, "Enrollment by IPEDS Reported Race/Ethnicity")
    )
    blue_header(title_text, mb = "5px")
  })
  
  output$header_multi_chart <- renderUI({
    div(
      style = mhc_blue_header_style(
        padding = "10px",
        text_align = "center",
        mb = "10px",
        extra = "margin-top: 0px;"
      ),
      div(style = "font-weight: bold; font-size: 18px;", "All Ethnic and Racial Identities Selected"),
      div(style = "font-size: 14px;", "(Students may be counted in multiple categories and numbers will total more than 100%)")
    )
  })
  
  output$header_multi_table <- renderUI({
    blue_header("All Ethnic and Racial Identities Selected", mb = "5px")
  })
  
  output$header_firstgen_chart <- renderUI({
    blue_header(paste(input$semester, "Enrollment by First Generation Status"))
  })
  
  output$header_firstgen_table <- renderUI({
    blue_header(paste(input$semester, "Enrollment by First Generation Status"), mb = "5px")
  })
  
  output$header_aid_chart <- renderUI({
    blue_header(paste(input$semester, "Enrollment by Aid Cohort Status"))
  })
  
  output$header_aid_table <- renderUI({
    blue_header(paste(input$semester, "Enrollment by Aid Cohort Status"), mb = "5px")
  })
  
  output$header_aid_domestic_table <- renderUI({
    level_text <- if (input$level == "UG") {
      "Undergraduate"
    } else if (input$level == "GR") {
      "Graduate"
    } else {
      NULL
    }
    
    title_string <- paste(
      c("U.S Domestic", input$semester, level_text, "Enrollment by Aid Cohort Status"),
      collapse = " "
    )
    
    blue_header(title_string, mt = "0px", mb = "0px")
  })
  
  # ---------------------------------------------------------
  # DATA PREP & FILTERING
  # ---------------------------------------------------------
  
  # raw_data()
  #
  # Reads the enrollment file and prepares all derived variables used throughout
  # the app.
  #
  # Key tasks:
  #   - Reads enrolled.csv.
  #   - Ensures expected binary race identity columns exist and are numeric.
  #   - Creates race/ethnicity display variables.
  #   - Converts fiscal year into start/end year values.
  #   - Creates semester-year labels for table and chart headers.
  #   - Creates first generation and aid cohort display categories.
  #
  # Expected data fields include:
  #   TERM, SEMESTER, FISCAL_YEAR, RACE, ACADEMIC_LEVEL, TIME_STATUS,
  #   ENROLL_STATUS, GENDER, FIRST_GENERATION_INDICATOR, AID_COHORT,
  #   White, Asian, Black, Latinx, PacificIslander, Indiginous, Multi.
  raw_data <- reactive({
    df <- read.csv("enrolled.csv", stringsAsFactors = FALSE)
    
    # Ensure binary identity columns exist and are numeric.
    # Missing identity fields are created as 0 so downstream pivoting does not fail.
    binary_cols <- c("White", "Asian", "Black", "Latinx", "PacificIslander", "Indiginous", "Multi")
    for (col in binary_cols) {
      if (!col %in% colnames(df)) df[[col]] <- 0
      df[[col]] <- as.numeric(df[[col]])
      df[[col]][is.na(df[[col]])] <- 0
    }
    
    # Legacy race field used for historical international student handling.
    if (!"Race_Legacy_Pre_23" %in% colnames(df)) df$Race_Legacy_Pre_23 <- NA
    
    df <- df %>%
      mutate(
        # Term year parsed from TERM. Assumes TERM begins with a four-digit year.
        Term_Year = as.numeric(substr(TERM, 1, 4)),
        
        # Historical rule used before Fall 2021.
        Is_Pre_Fall_2021 = if_else(
          Term_Year < 2021 | (Term_Year == 2021 & SEMESTER %in% c("Spring", "Summer", "Winter")),
          TRUE, FALSE
        ),
        
        # Primary race display field used when international race is not included.
        Calc.Race = case_when(
          Is_Pre_Fall_2021 & !is.na(Race_Legacy_Pre_23) & Race_Legacy_Pre_23 == "International" ~ "International",
          RACE == "Multiple" ~ "Multiracial",
          TRUE ~ RACE
        ),
        
        # Alternate race display field used when international race is included.
        # International students are assigned to selected identity fields when
        # available; otherwise they are treated as unspecified.
        Calc.Race_w_IT = case_when(
          Calc.Race == "International" & Latinx == 1 ~ "Hispanic/Latino",
          Calc.Race == "International" & Multi == 1 ~ "Multiracial",
          Calc.Race == "International" & Asian == 1 ~ "Asian",
          Calc.Race == "International" & Black == 1 ~ "Black or African American",
          Calc.Race == "International" & Indiginous == 1 ~ "American Indian/Alaska Native",
          Calc.Race == "International" & PacificIslander == 1 ~ "Native Hawaiian/Pacific Islander",
          Calc.Race == "International" & White == 1 ~ "White",
          Calc.Race == "International" ~ "Unspecified",
          Calc.Race == "Asian American" ~ "Asian",
          TRUE ~ Calc.Race
        ),
        
        # Fiscal year is converted from a single end year into a displayed range.
        End_Year = as.numeric(FISCAL_YEAR),
        Start_Year = End_Year - 1,
        FISCAL_YEAR = paste0(Start_Year, "-", End_Year),
        
        # First generation status used by First Generation tab.
        First_Gen_Status = case_when(
          FIRST_GENERATION_INDICATOR == "Y" ~ "First Generation",
          FIRST_GENERATION_INDICATOR == "N" ~ "Not First Generation",
          TRUE ~ "Unspecified"
        ),
        
        # Aid cohort category used by Aid Cohort tab.
        Aid_Category = case_when(
          AID_COHORT == "Pell" ~ "Pell Grant-Low Income",
          AID_COHORT == "Sub Loans" ~ "Federal Loans-Middle Income",
          TRUE ~ "No Need or International"
        )
      )
    
    # Ordered semester-year labels, such as "Fall 2023".
    # This field is used for table columns and selected chart x-axes.
    ordered_terms <- df %>%
      arrange(Term_Year) %>%
      mutate(TH = paste(SEMESTER, Term_Year)) %>%
      pull(TH) %>%
      unique()
    
    df$Term_Header <- factor(paste(df$SEMESTER, df$Term_Year), levels = ordered_terms)
    df
  })
  
  # Update available enrollment-status options when academic level changes.
  # This prevents graduate statuses from appearing under undergraduate-only views
  # and vice versa.
  observeEvent(input$level, {
    if (input$level == "UG") {
      choices <- c("Continuing Undergraduate", "New Transfer", "New First Year", "Undergraduate Non-Degree")
    } else if (input$level == "GR") {
      choices <- c("Continuing Graduate", "New Graduate", "Graduate Non-Degree")
    } else {
      choices <- c(
        "Continuing Undergraduate", "New Transfer", "New First Year",
        "Continuing Graduate", "New Graduate",
        "Undergraduate Non-Degree", "Graduate Non-Degree"
      )
    }
    updatePickerInput(session, "enroll_status", choices = choices, selected = choices)
  })
  
  # Dynamically updates fiscal year slider bounds based on the loaded data.
  # Default range is constrained to 2020-2025 when those years exist.
  observe({
    req(raw_data())
    df <- raw_data()
    min_year <- min(df$Start_Year, na.rm = TRUE)
    max_year <- max(df$Start_Year, na.rm = TRUE)
    start_default <- max(min_year, 2020)
    end_default <- min(max_year, 2025)
    
    if (start_default > end_default) {
      start_default <- min_year
      end_default <- max_year
    }
    
    updateSliderInput(
      session, "year_range",
      min = min_year, max = max_year,
      value = c(start_default, end_default)
    )
  })
  
  # filtered_data()
  #
  # Central reactive dataset used by most tabs.
  #
  # Applies global sidebar filters:
  #   - Fiscal year range
  #   - Semester
  #   - Time status
  #   - Academic level
  #   - Enrollment status
  #   - Gender
  #   - International race inclusion option
  #
  # Also creates Display_Race and Display_Broad fields used by the Enrollment tab.
  filtered_data <- reactive({
    df <- raw_data()
    if (!is.null(input$year_range)) {
      df <- df %>% filter(Start_Year >= input$year_range[1] & Start_Year <= input$year_range[2])
    }
    if (input$semester != "All") {
      df <- df %>% filter(SEMESTER == input$semester)
    }
    if (input$time_status != "All") {
      df <- df %>% filter(TIME_STATUS == input$time_status)
    }
    if (input$level != "All") {
      df <- df %>% filter(ACADEMIC_LEVEL == input$level)
    }
    
    if (!is.null(input$enroll_status)) {
      df <- df %>% filter(ENROLL_STATUS %in% input$enroll_status)
    } else {
      df <- df %>% filter(FALSE)
    }
    
    if (input$gender != "All") {
      df <- df %>% filter(GENDER == input$gender)
    }
    
    # Race/ethnicity display logic changes depending on whether international
    # race is included in domestic race categories.
    if (input$include_intl == "Yes") {
      df <- df %>%
        mutate(
          Display_Race = Calc.Race_w_IT,
          Display_Broad = case_when(
            Display_Race %in% c("White", "Unspecified") ~ "White or Unspecified",
            Display_Race %in% c(
              "Asian", "Black or African American",
              "Hispanic/Latino", "American Indian/Alaska Native",
              "Native Hawaiian/Pacific Islander", "Multiracial"
            ) ~ "Students of Color",
            TRUE ~ "White or Unspecified"
          )
        )
    } else {
      df <- df %>%
        mutate(
          Display_Race = Calc.Race,
          Display_Broad = case_when(
            Display_Race == "International" ~ "International",
            Display_Race %in% c("White", "Unspecified") ~ "White or Unspecified",
            Display_Race %in% c(
              "Asian American", "Black or African American",
              "Hispanic/Latino", "American Indian/Alaska Native",
              "Native Hawaiian/Pacific Islander", "Multiracial"
            ) ~ "Students of Color",
            TRUE ~ "Unknown"
          )
        )
    }
    
    df
  })
  
  # ---------------------------------------------------------
  # SERVER HELPER FUNCTIONS
  # ---------------------------------------------------------
  
  # empty_plot()
  #
  # Standard no-data plotly placeholder used when a selected filter combination
  # returns no records.
  empty_plot <- function() {
    plot_ly(x = c(0), y = c(0), type = "scatter", mode = "none", hoverinfo = "none") %>%
      layout(
        xaxis = list(visible = FALSE),
        yaxis = list(visible = FALSE),
        annotations = list(
          list(
            x = 0.5, y = 0.5, text = "No data available for selected filters",
            showarrow = FALSE,
            font = list(size = 18, family = mhc_font)
          )
        ),
        plot_bgcolor = "rgba(0,0,0,0)",
        paper_bgcolor = "rgba(0,0,0,0)"
      )
  }
  
  # convert_wide_to_percent()
  #
  # Converts a wide count table into column percentages.
  #
  # Arguments:
  #   df: Wide table where the first column is a label and remaining columns are
  #       numeric counts.
  #   first_col_name: Name of the nonnumeric label column.
  #
  # Returns:
  #   A table with each numeric column divided by its column total.
  convert_wide_to_percent <- function(df, first_col_name) {
    value_cols <- setdiff(names(df), first_col_name)
    df %>%
      mutate(across(all_of(value_cols), as.numeric)) %>%
      {
        out <- .
        col_sums <- colSums(out[, value_cols, drop = FALSE], na.rm = TRUE)
        for (nm in value_cols) {
          denom <- col_sums[[nm]]
          out[[nm]] <- if (isTRUE(denom == 0)) 0 else out[[nm]] / denom
        }
        out
      }
  }
  
  # build_styled_table()
  #
  # Creates a standardized DT table with optional grand total and percent/count
  # formatting.
  #
  # Arguments:
  #   data: Table data to display.
  #   first_col_name: Name of the first descriptive column.
  #   is_percent: If TRUE, numeric values are formatted as percentages.
  #   add_grand_total: If TRUE, adds a Grand Total row using numeric column sums.
  #
  # Returns:
  #   A DT datatable object.
  build_styled_table <- function(data, first_col_name, is_percent = FALSE, add_grand_total = TRUE) {
    if (nrow(data) == 0) return(datatable(data.frame(Message = "No data available")))
    table_data <- data
    
    if (add_grand_total) {
      total_row <- table_data %>% summarise(across(where(is.numeric), sum, na.rm = TRUE))
      total_row[[first_col_name]] <- "Grand Total"
      table_data <- bind_rows(table_data, total_row)
    }
    
    num_cols <- colnames(table_data)[-1]
    
    dt <- datatable(
      table_data,
      extensions = "FixedColumns",
      options = list(
        paging = FALSE,
        searching = FALSE,
        info = FALSE,
        ordering = FALSE,
        scrollX = TRUE,
        scrollY = "350px",
        scrollCollapse = TRUE,
        fixedColumns = list(leftColumns = 1),
        columnDefs = list(list(className = "dt-center", targets = 1:length(num_cols))),
        initComplete = JS(
          "function(settings, json) {",
          "$(this.api().table().header()).css({'background-color': '#004967', 'color': '#fff', 'font-family': 'Century Gothic, sans-serif'});",
          "}"
        )
      ),
      rownames = FALSE,
      class = "row-border"
    ) %>%
      formatStyle(
        first_col_name,
        target = "row",
        fontWeight = styleEqual("Grand Total", "bold"),
        borderTop = styleEqual("Grand Total", paste0("2px solid ", mhc_blue))
      )
    
    if (is_percent) {
      dt %>% formatPercentage(columns = num_cols, digits = 1)
    } else {
      dt %>% formatCurrency(columns = num_cols, currency = "", interval = 3, mark = ",", digits = 0)
    }
  }
  
  # build_labeled_stacked_chart()
  #
  # Creates a standardized stacked bar chart with:
  #   - Internal segment labels
  #   - Total labels above each bar
  #   - Count or percent display based on input$view_type
  #   - Shared institutional styling
  #
  # Arguments:
  #   data: Long data frame containing x variable, group variable, and Count.
  #   x_var: Name of x-axis variable.
  #   group_var: Name of stacked group/category variable.
  #   color_palette: Named vector mapping group labels to colors.
  #   group_levels: Optional ordered vector of groups to control display order.
  #
  # Returns:
  #   A plotly stacked bar chart.
  build_labeled_stacked_chart <- function(data, x_var, group_var, color_palette, group_levels = NULL) {
    if (nrow(data) == 0) return(empty_plot())
    x_levels <- unique(as.character(data[[x_var]]))
    data[[x_var]] <- factor(data[[x_var]], levels = x_levels)
    
    if (is.null(group_levels)) {
      group_levels <- unique(as.character(data[[group_var]]))
    }
    
    if (input$view_type == "percent") {
      data <- data %>%
        group_by(.data[[x_var]]) %>%
        mutate(
          Total = sum(Count, na.rm = TRUE),
          Value = Count / Total
        ) %>%
        ungroup() %>%
        mutate(
          Segment_Label = ifelse(Value > 0, percent(Value, accuracy = 0.1), "")
        )
      
      totals_df <- data %>%
        distinct(.data[[x_var]], Total) %>%
        mutate(
          Total_Value = 1,
          Total_Label = percent(1, accuracy = 0.1)
        )
      
      y_axis <- list(title = "Percentage", tickformat = ".0%", range = c(0, 1.10))
      
    } else {
      data <- data %>%
        group_by(.data[[x_var]]) %>%
        mutate(
          Total = sum(Count, na.rm = TRUE),
          Value = Count
        ) %>%
        ungroup() %>%
        mutate(
          Segment_Label = ifelse(Value > 0, comma(Value), "")
        )
      
      totals_df <- data %>%
        distinct(.data[[x_var]], Total) %>%
        mutate(
          Total_Value = Total,
          Total_Label = comma(Total)
        )
      
      max_total <- max(totals_df$Total, na.rm = TRUE)
      y_axis <- list(title = "Number of Students", tickformat = ",d", range = c(0, max_total * 1.12))
    }
    
    p <- plot_ly()
    
    # Add one stacked bar trace per group/category.
    for (grp in group_levels) {
      trace_data <- data %>% filter(.data[[group_var]] == grp)
      if (nrow(trace_data) > 0) {
        p <- p %>%
          add_trace(
            data = trace_data,
            x = as.formula(paste0("~", x_var)),
            y = ~Value,
            type = "bar",
            name = grp,
            marker = list(color = unname(color_palette[grp])),
            text = ~Segment_Label,
            textposition = "inside",
            insidetextanchor = "middle",
            textfont = list(family = mhc_font, size = 13, color = "white"),
            hoverinfo = "text",
            hovertext = ~paste0(
              grp, ": ",
              if (input$view_type == "percent") percent(Value, accuracy = 0.1) else comma(Value)
            )
          )
      }
    }
    
    # Position total labels slightly above the stacked bars.
    total_y <- if (input$view_type == "percent") {
      rep(1.03, nrow(totals_df))
    } else {
      totals_df$Total_Value * 1.03
    }
    
    p %>%
      add_text(
        data = totals_df,
        x = as.formula(paste0("~", x_var)),
        y = total_y,
        text = ~Total_Label,
        textposition = "top center",
        textfont = list(family = mhc_font, size = 14, color = mhc_gray),
        hoverinfo = "skip",
        showlegend = FALSE
      ) %>%
      layout(
        barmode = "stack",
        xaxis = list(title = "", categoryorder = "array", categoryarray = x_levels),
        yaxis = y_axis,
        legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.15),
        plot_bgcolor = "rgba(0,0,0,0)",
        paper_bgcolor = "rgba(0,0,0,0)",
        font = list(family = mhc_font),
        margin = list(t = 50)
      )
  }
  
  # ---------------------------------------------------------
  # TAB OUTPUTS
  # ---------------------------------------------------------
  
  # TAB 1: ENROLLMENT
  # Broad race/ethnicity stacked bar chart.
  output$enrollment_chart <- renderPlotly({
    req(input$view_type)
    plot_data <- filtered_data() %>%
      count(FISCAL_YEAR, Display_Broad, name = "Count")
    
    plot_data$Display_Broad <- factor(
      plot_data$Display_Broad,
      levels = broad_race_levels
    )
    
    build_labeled_stacked_chart(
      plot_data,
      x_var = "FISCAL_YEAR",
      group_var = "Display_Broad",
      color_palette = mhc_colors,
      group_levels = broad_race_levels
    )
  })
  
  # Detailed race/ethnicity table.
  # Table columns are semester-year values; rows are race/ethnicity categories.
  output$enrollment_table <- renderDT({
    table_title <- ifelse(input$include_intl == "Yes", "Race/Ethnicity All Students", "IPEDS Reported Race/Ethnicity")
    table_data <- filtered_data() %>%
      count(Term_Header, Display_Race) %>%
      pivot_wider(names_from = Term_Header, values_from = n, values_fill = list(n = 0)) %>%
      rename(!!table_title := Display_Race)
    
    if (input$view_type == "percent") {
      table_data <- convert_wide_to_percent(table_data, table_title)
    }
    
    build_styled_table(table_data, table_title, is_percent = input$view_type == "percent")
  })
  
  # TAB 2: MULTIRACIAL VIEW
  
  # Prepares identity-level data for the Multiracial View tab.
  # Students may be counted in multiple identities if they selected multiple
  # race/ethnicity fields.
  multi_filtered_data <- reactive({
    df <- filtered_data()
    if (input$include_intl == "No") {
      df <- df %>% filter(Calc.Race != "International")
    }
    df %>%
      select(Term_Header, White, Asian, Black, Latinx, PacificIslander, Indiginous) %>%
      pivot_longer(
        cols = c(White, Asian, Black, Latinx, PacificIslander, Indiginous),
        names_to = "Identity",
        values_to = "Selected"
      ) %>%
      filter(Selected == 1) %>%
      mutate(
        Identity = case_when(
          Identity == "Indiginous" ~ "American Indian/Alaska Native",
          Identity == "Asian" ~ "Asian",
          Identity == "Black" ~ "Black or African American",
          Identity == "Latinx" ~ "Hispanic/Latino",
          Identity == "PacificIslander" ~ "Native Hawaiian/Pacific Islander",
          TRUE ~ Identity
        )
      ) %>%
      mutate(
        Identity = factor(
          Identity,
          levels = names(multi_colors)
        )
      ) %>%
      count(Term_Header, Identity, name = "Count")
  })
  
  # Responsive chart container.
  # Width expands based on the selected year range so grouped bars remain legible.
  output$multi_chart_ui <- renderUI({
    num_years <- input$year_range[2] - input$year_range[1] + 1
    min_w <- max(800, num_years * 250)
    div(
      style = "overflow-x: auto; width: 100%;",
      div(
        style = paste0("min-width: ", min_w, "px;"),
        plotlyOutput("multi_chart", width = "100%", height = "400px")
      )
    )
  })
  
  # Grouped bar chart for selected racial/ethnic identities.
  output$multi_chart <- renderPlotly({
    req(input$view_type)
    plot_data <- multi_filtered_data() %>%
      group_by(Term_Header, Identity) %>%
      summarise(Count = sum(Count), .groups = "drop")
    if (nrow(plot_data) == 0) return(empty_plot())
    
    max_val <- max(plot_data$Count, na.rm = TRUE)
    
    if (input$view_type == "percent") {
      plot_data <- plot_data %>%
        group_by(Term_Header) %>%
        mutate(Value = Count / sum(Count)) %>%
        ungroup()
      y_format <- ".0%"
      y_label <- "Percentage"
      text_vals <- percent(plot_data$Value, accuracy = 0.1)
      y_max <- max(plot_data$Value, na.rm = TRUE) * 1.3
    } else {
      plot_data$Value <- plot_data$Count
      y_format <- ",d"
      y_label <- "Number of Students"
      text_vals <- comma(plot_data$Value)
      y_max <- ifelse(max_val == 0, 10, max_val * 1.3)
    }
    
    # Vertical divider lines between semester-year categories.
    num_cats <- length(unique(plot_data$Term_Header))
    vlines <- list()
    if (num_cats > 1) {
      vlines <- lapply(1:(num_cats - 1), function(i) {
        list(
          type = "line",
          x0 = i - 0.5,
          x1 = i - 0.5,
          y0 = 0,
          y1 = 1,
          yref = "paper",
          line = list(color = mhc_light_gray, width = 1.5)
        )
      })
    }
    
    plot_ly(
      data = plot_data,
      x = ~Term_Header,
      y = ~Value,
      color = ~Identity,
      colors = multi_colors,
      type = "bar",
      text = text_vals,
      textposition = "outside",
      textangle = -90,
      textfont = list(family = mhc_font, size = 13, color = "black"),
      constraintext = "none",
      hoverinfo = "text",
      hovertext = ~paste0(Identity, ": ", text_vals)
    ) %>%
      layout(
        barmode = "group",
        shapes = vlines,
        xaxis = list(title = "", categoryorder = "category ascending", side = "top"),
        yaxis = list(title = y_label, tickformat = y_format, range = c(0, y_max)),
        showlegend = FALSE,
        plot_bgcolor = "rgba(0,0,0,0)",
        paper_bgcolor = "rgba(0,0,0,0)",
        font = list(family = mhc_font),
        uniformtext = list(minsize = 13, mode = "show"),
        margin = list(t = 50, b = 20)
      )
  })
  
  # Multiracial identity table.
  output$multi_table <- renderDT({
    table_data <- multi_filtered_data() %>%
      group_by(Term_Header, Identity) %>%
      summarise(Count = sum(Count), .groups = "drop") %>%
      pivot_wider(names_from = Term_Header, values_from = Count, values_fill = list(Count = 0)) %>%
      arrange(Identity)
    
    if (input$view_type == "percent") {
      table_data <- convert_wide_to_percent(table_data, "Identity")
    }
    
    build_styled_table(
      table_data,
      "Identity",
      is_percent = input$view_type == "percent",
      add_grand_total = FALSE
    )
  })
  
  # TAB 3: FIRST GENERATION
  
  # First generation stacked bar chart.
  # Unspecified first generation records are excluded from this chart.
  output$firstgen_chart <- renderPlotly({
    req(input$view_type)
    plot_data <- filtered_data() %>%
      filter(First_Gen_Status != "Unspecified") %>%
      count(Term_Header, First_Gen_Status, name = "Count")
    
    plot_data$First_Gen_Status <- factor(
      plot_data$First_Gen_Status,
      levels = firstgen_levels
    )
    
    build_labeled_stacked_chart(
      plot_data,
      x_var = "Term_Header",
      group_var = "First_Gen_Status",
      color_palette = mhc_colors,
      group_levels = firstgen_levels
    )
  })
  
  # First generation table.
  # Unspecified first generation records are excluded from this table.
  output$firstgen_table <- renderDT({
    table_data <- filtered_data() %>%
      filter(First_Gen_Status != "Unspecified") %>%
      count(Term_Header, First_Gen_Status) %>%
      pivot_wider(names_from = Term_Header, values_from = n, values_fill = list(n = 0)) %>%
      rename(` ` = First_Gen_Status)
    
    if (input$view_type == "percent") {
      table_data <- convert_wide_to_percent(table_data, " ")
    }
    
    build_styled_table(table_data, " ", is_percent = input$view_type == "percent")
  })
  
  # First generation reporting-status table.
  # Shows how many records have reported vs. unspecified first generation status.
  output$firstgen_summary_table <- renderDT({
    table_data <- filtered_data() %>%
      mutate(Summary_Status = ifelse(First_Gen_Status == "Unspecified", "Unspecified", "Reported")) %>%
      count(Term_Header, Summary_Status) %>%
      pivot_wider(names_from = Term_Header, values_from = n, values_fill = list(n = 0)) %>%
      arrange(match(Summary_Status, c("Reported", "Unspecified"))) %>%
      rename(`  ` = Summary_Status)
    
    if (input$view_type == "percent") {
      table_data <- convert_wide_to_percent(table_data, "  ")
    }
    
    build_styled_table(table_data, "  ", is_percent = input$view_type == "percent")
  })
  
  # TAB 4: AID COHORT
  
  # Aid cohort stacked bar chart for all filtered students.
  output$aid_chart <- renderPlotly({
    req(input$view_type)
    plot_data <- filtered_data() %>%
      count(Term_Header, Aid_Category, name = "Count")
    
    plot_data$Aid_Category <- factor(
      plot_data$Aid_Category,
      levels = aid_levels
    )
    
    build_labeled_stacked_chart(
      plot_data,
      x_var = "Term_Header",
      group_var = "Aid_Category",
      color_palette = mhc_colors,
      group_levels = aid_levels
    )
  })
  
  # Aid cohort table for all filtered students.
  output$aid_table <- renderDT({
    table_data <- filtered_data() %>%
      mutate(
        Aid_Category = factor(
          Aid_Category,
          levels = aid_levels
        )
      ) %>%
      count(Term_Header, Aid_Category) %>%
      pivot_wider(names_from = Term_Header, values_from = n, values_fill = list(n = 0)) %>%
      arrange(Aid_Category) %>%
      rename(` ` = Aid_Category)
    
    if (input$view_type == "percent") {
      table_data <- convert_wide_to_percent(table_data, " ")
    }
    
    build_styled_table(table_data, " ", is_percent = input$view_type == "percent")
  })
  
  # Domestic aid cohort table.
  # Excludes international students and uses "No Federal Need Aid" instead of
  # "No Need or International" as the fallback aid category.
  output$aid_domestic_table <- renderDT({
    table_data <- filtered_data() %>%
      filter(is.na(RACE) | RACE != "International") %>%
      mutate(
        Domestic_Aid_Category = case_when(
          AID_COHORT == "Pell" ~ "Pell Grant-Low Income",
          AID_COHORT == "Sub Loans" ~ "Federal Loans-Middle Income",
          TRUE ~ "No Federal Need Aid"
        ),
        Domestic_Aid_Category = factor(
          Domestic_Aid_Category,
          levels = domestic_aid_levels
        )
      ) %>%
      count(Term_Header, Domestic_Aid_Category) %>%
      pivot_wider(names_from = Term_Header, values_from = n, values_fill = list(n = 0)) %>%
      arrange(Domestic_Aid_Category) %>%
      rename(` ` = Domestic_Aid_Category)
    
    if (input$view_type == "percent") {
      table_data <- convert_wide_to_percent(table_data, " ")
    }
    
    build_styled_table(table_data, " ", is_percent = input$view_type == "percent")
  })
}

# Launch the Shiny app.
shinyApp(ui = ui, server = server)
##### Loading Libraries #####
library(tidyverse) #contains read_csv
library(shiny)
library(shinydashboard)
library(readxl)
library(DT)
library(dplyr) #Contains filter
library(ggplot2)
library(scales)
library(stringr) #contains "str_<arg>"
library(zipcodeR)
library(tidyr) #has n_distinct
library(readr)
library(caTools)
library(broom) #contains tidy()
library(tibble)

##### Initial data loading/debugging #####
#file.exists("hpi_at_national.xlsx")
#full_path = normalizePath("hpi_at_national.xlsx",mustWork = FALSE) ##pulls full file path
#print(full_path)
#nation_FHFA_data = read_xlsx(full_path,skip = 5)
#### Load nation hpi data ###
nation_FHFA_data = read_xlsx("hpi_at_national.xlsx",skip = 5)
### Load state hpi data ###
state_FHFA_data  = read_xlsx("hpi_at_state.xlsx",skip = 5)

###### Load ZIP5 HPI data #####
zip5_hpi <- read_excel("hpi_at_zip5.xlsx",skip = 5) %>%
  mutate(
    zip5 = str_pad(as.character(`Five-Digit ZIP Code`), width = 5, side = "left", pad = "0"),
    across(
      c(`Annual Change (%)`, HPI, `HPI with 1990 base`, `HPI with 2000 base`),
      ~ suppressWarnings(as.numeric(na_if(as.character(.x), ".")))
    )
  ) %>%
  select(
    zip5, Year,
    `Annual Change (%)`,
    HPI,
    `HPI with 1990 base`,
    `HPI with 2000 base`
  )

# Unique 5-digit ZIP codes in hpi_at_zip5
zip5_unique <- zip5_hpi %>%
  distinct(zip5)

##### Load County HPI data #####
county_hpi <- read_excel("hpi_at_county.xlsx",skip = 5) %>%
  mutate(
    fips5 = str_pad(as.character(`FIPS code`), width = 5, side = "left", pad = "0"),
    state_county = paste(State, County, sep = " - "),
    across(
      c(`Annual Change (%)`, HPI, `HPI with 1990 base`, `HPI with 2000 base`),
      ~ suppressWarnings(as.numeric(na_if(as.character(.x), ".")))
    )
  ) %>%
  select(
    fips5, State, County, Year, state_county,
    `Annual Change (%)`,
      HPI,
    `HPI with 1990 base`,
    `HPI with 2000 base`
  )

##### ZIP-to-county crosswalk from zipcodeR #####
#head(zip_code_db)
zip_crosswalk <- zip_code_db %>%
  transmute(
    zip5 = str_pad(as.character(zipcode), width = 5, side = "left", pad = "0"),
    cw_county = str_remove(county, "\\s+County$|\\s+Parish$|\\s+Borough$|\\s+Census Area$|\\s+Municipio$|\\s+Municipality$"),
    cw_state_county = paste(state, cw_county, sep = " - ")
  )

###### Map ZIP5 -> County ##### #####
zip_to_county_df <- zip5_unique %>%
  left_join(zip_crosswalk, by = "zip5") %>%
  left_join(
    county_hpi,
    by = c("cw_state_county" = "state_county")
  ) %>%
  select(
    zip5, cw_county, cw_state_county, State, fips5
  )

###### Shiny App ui ######
ui <- dashboardPage(
  dashboardHeader(
    title = "FHFA Analysis Project"
  ),
  
  dashboardSidebar(
    sidebarMenu(
      id = "sidebar_menu",
      menuItem("National Overview", tabName = "national", icon = icon("earth-americas")),
      menuItem("Statewise Comparison", tabName = "state", icon = icon("flag-usa")),
      menuItem("Compare by Zip", tabName = "zip", icon = icon("usps")),
      sliderInput(
        "year_slider",
        "Select a Year Range:",
        min = min(nation_FHFA_data["Year"]),
        max = max(nation_FHFA_data["Year"]),
        value = c(min(nation_FHFA_data["Year"]),max(nation_FHFA_data["Year"])),
        animate = TRUE,
        sep = ""
      ),
      ### State selector ###
      selectInput(
        "states_select", #inputId
        "State(s) Selected:", #Shows up on sidebar
        choices = c(state_FHFA_data["State"]),
        multiple = TRUE
      )
    ),
    uiOutput("page_select_ui")
  ),
  dashboardBody(
    tabItems(
      tabItem(
        tabName = "national", #passes this text to switch when tab is chosen
        fluidRow(
          box(
            title = "FHFA House Price Index info",
            tagList(p("The FHFA House Price Index® (FHFA HPI®) is a comprehensive collection 
                    of publicly available house price indexes that measure changes in single-family 
                    home values based on data that extend back to the mid-1970s from all 50 states 
                    and over 400 American cities. The FHFA HPI® incorporates tens of millions of 
                    home sales and offers insights about house price fluctuations at the national, 
                    census division, state, metro area, county, ZIP code, and census tract levels. 
                    FHFA uses a fully transparent methodology based upon a weighted, 
                    repeat-sales statistical technique to analyze house price transaction data."),
                  p("This box, along with the plot and table boxes, can be collapsed using the [-] symbol in the
                    top right corner.")
                  ),
                    width = 12,collapsible = TRUE)),
        fluidRow(
          column(
            width = 12,
            box(
              title = "HPI Trend: National vs. Selected States",
              width = 12, collapsible = TRUE,
              plotOutput("national_scatter_plot",hover = "plot_hover"),
              verbatimTextOutput("hover_info")
            ),
            box(
              width = 12, collapsible = TRUE,
              tagList(p("The above graph depicts the National HPI (base 1975) and any selected states
                    over a given time range (chosen using the 'Year' Slider). The points are colored
                    by Series, which is split into two groups, 'National' and 'State(s)'."),
                    p("Hover over the graph to get specific point information.")
                    )
              )
            )
          ),
        fluidRow(
          column(
            width = 12,
            box(
              width = 12, collapsible = TRUE,
              dataTableOutput("national_table")
              ),
            box(
              width = 12, collapsible = TRUE,
              paste("The above data table shows National HPI information as well as the information of
                    any selected states.")
            )
            )
          )
      ),
      tabItem(
        tabName = "state",
        fluidRow(
          column(
            width = 12,
            box(
              width = 12, collapsible = TRUE,
              tagList(p("The below plots depict the Selected States HPI (with base 1975) information over a selected
                    'Year' range, and will generate a separate plot for each additional state. For each plot there
                    is a linear regression model that is run based on the year (x) to predict the HPI (y)."),
                    p("The 'Base buttons' (i.e. 'HPI with Base 1990','HPI with Base 2000'), generate separate 
                    plots and run linear regression models on those plots as well. All of the linear regression 
                    information can be found below the table in the data table.")
                    )
            ),
            box(
              width = 12, collapsible = TRUE,
              uiOutput("state_plots_ui")
            )
          )
        ),
        fluidRow(
          box(
            width = 12, collapsible = TRUE,
            dataTableOutput("states_lm_info")
          )
        )
      ),
      tabItem(
        tabName = "zip",
        fluidRow(
          column(
            width = 12,
            box(
              width = 12, collapsible = TRUE,
              tagList(p("The plot below depicts the selected County and/or Zip information on a single plot.
                    It is colored by County/Zip. The plot will not populate without a selected County/Zip,
                    which will not be able to be selected unless at least one State is selected."),
                    p("The 'Base buttons' (i.e. 'HPI with Base 1990','HPI with Base 2000') show the HPI 
                    information with the original base and the selected base. Different bases will have different
                    point shapes which appear in the legend."),
                    p("Hover over the plot to get specific point information.")
                    )
            ),
            box(
              width = 12, collapsible = TRUE,
              plotOutput("county_zip_plot",,hover = "zip_plot_hover"),
              verbatimTextOutput("zip_hover_info")
            )
          )
        ),
        fluidRow(
          column(
            width = 12,
            box(
              width = 12, collapsible = TRUE,
              tagList(p("The below table gives the information on the mlr model that predicts the HPI (y)  based on
                    the Year range (x) with the selected Counties/Zips as levels."),
                    p("The table will not populate if less than two Counties/Zips are selected and/or the
                    selected Counties/Zips have different year information for the given range.")
                    )
            ),
            box(
              width = 12, collapsible = TRUE,
              dataTableOutput("zip_mlr_info")
            )
          )
        )
      )
    )
  )
)

###### Define server logic #####
server <- function(input, output, session) {
  ##### init County/Zip Tab #####
  state4county_df <- reactive({
    req(!is.null(input$states_select),length(input$states_select) > 0)
    
    st_abbr <- state_FHFA_data %>%
      filter(
        State %in% input$states_select,
      ) %>%
      distinct(Abbreviation) %>%
      pull(Abbreviation) %>%
      unique()
    
    county_hpi %>%
      filter(
        State %in% st_abbr
      )
  })
  
  ##### Dynamic sidebar #####
  output$page_select_ui <- renderUI({
    switch(
      input$sidebar_menu,
      "state" = checkboxGroupInput(
          "state_base_buttons",
          "Choose Base:",
          choices = c("HPI with 1990 Base","HPI with 2000 Base")
        ),
      "zip" = {
        # Initial state-level ZIP choices
        county_choices <- state4county_df() %>%
          pull(state_county) %>%
          unique()
        
        init_zips <- zip_to_county_df %>%
          filter(cw_state_county %in% county_choices) %>%
          pull(zip5) %>%
          unique()
        
        zip_choices <- zip5_hpi %>%
          filter(zip5 %in% init_zips) %>%
          pull(zip5) %>%
          unique() %>%
          sort()
        
        tagList(
          selectizeInput(
            "county_select_list",
            "Choose County:",
            choices = county_choices,
            multiple = TRUE
          ),
          selectizeInput(
            "zip_select_list",
            "Choose Zip:",
            choices = zip_choices,
            multiple = TRUE
          ),
          checkboxGroupInput(
            "zip_base_buttons",
            "Choose Base:",
            choices = c("HPI with 1990 Base","HPI with 2000 Base")
          )
      )
    }
    )
  })
  
  ###### National Tab###################
  filtered_nation_df <- reactive({
    req(input$sidebar_menu == "national")
    req(input$year_slider)
    
    nation_FHFA_data %>%
      filter(Year >= input$year_slider[1] & Year <= input$year_slider[2]) %>%
      mutate(Series = "National") #mutates to series so can be combined with state df
  })
  
  national_plot_df <- reactive({
    req(input$sidebar_menu == "national")
    
    nat_df <- filtered_nation_df()
    
    if (!is.null(input$states_select) && length(input$states_select) > 0) {
      states_df <- state_FHFA_data %>%
        filter(State %in% input$states_select) %>%
        filter(Year >= input$year_slider[1] & Year <= input$year_slider[2]) %>%
        mutate(Series = as.character(State))
      
      plot_df <- bind_rows(nat_df, states_df)
    } else {
      plot_df <- nat_df
    }
    
    req(nrow(plot_df) > 0)
    plot_df
  })
  
  output$national_scatter_plot <- renderPlot({
    plot_df <- national_plot_df()
    
    series_vals <- unique(as.character(plot_df$Series))
    other_vals  <- setdiff(series_vals, "National")
    
    nation_plot_colors <- c("National" = "chartreuse4")
    
    if (length(other_vals) > 0) {
      # Only "National" gets a custom color
      nation_plot_colors <- c(
        nation_plot_colors,
        setNames(hue_pal()(length(other_vals)), other_vals)
      )
    }
    ggplot(plot_df, aes(x = Year, y = HPI, color = Series, group = Series)) +
      geom_point(size = 2) +
      scale_color_manual(values = nation_plot_colors) +
      labs(
        x = "Year",
        y = "HPI",
        color = "Series"
      ) +
      theme_light() +
      theme(
        axis.title.x = element_text(face = "bold",size = "30px"),
        axis.title.y = element_text(face = "bold",size = "30px"),
        axis.text.x = element_text(face = "bold",size = "20px"),
        axis.text.y = element_text(face = "bold",size = "20px"),
        legend.background = element_rect(linewidth = 0.2,color = "black"),
        legend.position = "inside",
        legend.position.inside = c(0.02,0.98),
        legend.justification = c("left","top")
      )
  })
  
  output$hover_info <- renderPrint({
    req(input$plot_hover)
    
    pt <- nearPoints(
      df = national_plot_df(),
      coordinfo = input$plot_hover,
      xvar = "Year",
      yvar = "HPI",
      threshold = 7,
      maxpoints = 1
    )
    
    if (nrow(pt) > 0) {
      cat(
        "Series:", pt$Series[1],
        "| Year:", pt$Year[1],
        "| HPI:", pt$HPI[1], "\n"
      )
    }
  })
  
  output$national_table <- renderDataTable({
    national_plot_df() %>%
      select(-any_of("State")) %>%
      relocate(Series, any_of("Abbreviation"), .before = 1) %>% #puts series and abbreviation first in data table
      arrange(Series, Year)
  },rownames = FALSE)
  
  ###### States Tab##########
  selected_states_df <- reactive({
    req(input$sidebar_menu == "state")
    req(!is.null(input$states_select), length(input$states_select) > 0)
    
    state_FHFA_data %>%
      filter(
        State %in% input$states_select,
        Year >= input$year_slider[1] & Year <= input$year_slider[2]
      )
  })
  
  # Dynamically create one plotOutput per selected state
  output$state_plots_ui <- renderUI({
    states <- input$states_select
    req(length(states) > 0)
    
    plot_cards <- lapply(seq_along(states), function(i) {
      st <- states[i]
      output_id <- paste0("state_plot_",i)
      output1990_id <- paste0("state_plot_1990_",i) #outputId for HPI base 1990
      output2000_id <- paste0("state_plot_2000_",i)
      
      column(
        width = 6,
        div(
          style = "border: 1px solid;padding:5px;margin-bottom:10px", 
          h4(st),
          plotOutput(outputId = output_id, height = "280px"),
          if ("HPI with 1990 Base" %in% input$state_base_buttons){
            plotOutput(outputId = output1990_id, height = "280px")
          },
          if ("HPI with 2000 Base" %in% input$state_base_buttons){
            plotOutput(outputId = output2000_id, height = "280px")
          }
        )
      )
    })
    
    fluidRow(plot_cards)
  })
  
  # Bind a renderPlot to each dynamically generated output ID
  observeEvent(list(input$states_select,input$state_base_buttons), {
    states <- input$states_select
    req(length(states) > 0)
    
    lapply(seq_along(states), function(i) {
      st <- states[i]
      output_id <- paste0("state_plot_", i)
      
      palette_colors <- hue_pal()(max(length(states), 1))
      pt_color <- palette_colors[i]
      
      output[[output_id]] <- renderPlot({
        df_st <- selected_states_df() %>%
          filter(State == st)
        
        req(nrow(df_st) > 0)
        
        ggplot(df_st, aes(x = Year, y = HPI)) +
          geom_point(color = pt_color, size = 2) +
          geom_smooth(
            method = "lm"
          ) +
          labs(
            title = paste("HPI Trend:", st),
            x = "Year",
            y = "HPI"
          ) +
          theme_light()
        })
    })
    
    lapply(seq_along(states), function(j) {
      req("HPI with 1990 Base" %in% input$state_base_buttons)
      st <- states[j]
      output1990_id <- paste0("state_plot_1990_", j)
      
      palette_colors <- hue_pal()(max(length(states), 1))
      pt_color <- palette_colors[j]
      
      output[[output1990_id]] <- renderPlot({
        
        df_st <- selected_states_df() %>%
          filter(State == st)
        
        req(nrow(df_st) > 0)
        
        ggplot(df_st, aes(x = Year, y = `HPI with 1990 base`)) +
          geom_point(color = pt_color, size = 2) +
          geom_smooth(
            method = "lm"
          ) +
          labs(
            title = paste("Base 1990 HPI Trend:", st),
            x = "Year",
            y = "HPI (base 1990)"
          ) +
          theme_light()
      })
    })
    
    lapply(seq_along(states), function(k) {
      req("HPI with 2000 Base" %in% input$state_base_buttons)
      st <- states[k]
      output2000_id <- paste0("state_plot_2000_", k)
      
      palette_colors <- hue_pal()(max(length(states), 1))
      pt_color <- palette_colors[k]
      
      output[[output2000_id]] <- renderPlot({
        
        df_st <- selected_states_df() %>%
          filter(State == st)
        
        req(nrow(df_st) > 0)
        
        ggplot(df_st, aes(x = Year, y = `HPI with 2000 base`)) +
          geom_point(color = pt_color, size = 2) +
          geom_smooth(
            method = "lm"
          ) +
          labs(
            title = paste("Base 2000 HPI Trend:", st),
            x = "Year",
            y = "HPI (base 2000)"
          ) +
          theme_light()
      })
    })
  })
  
  state_lm_summary <- reactive({
    req(input$sidebar_menu == "state")
    df <- selected_states_df()
    req(nrow(df) >= 2) #make sure at least 2 years selected
    
    states <- unique(df$State)
    
    rows <- lapply(states, function(st) {
      df_st <- df %>% filter(State == st)
      if (nrow(df_st) < 2 || n_distinct(df_st$Year) < 2) {
        return(NULL)
      }
      
      fit <- lm(HPI ~ Year, data = df_st)
      lm_summary <- summary(fit)
      lm_coefs <- coef(fit)
      slope_stats <- lm_summary$coefficients["Year", ]
      
      data.frame(
        State = st,
        y_intercept = unname(lm_coefs["(Intercept)"]),
        regression_coef = unname(lm_coefs["Year"]),
        Std_Error = unname(slope_stats["Std. Error"]),
        p_value = unname(slope_stats["Pr(>|t|)"]),
        r_squared = lm_summary$r.squared,
        stringsAsFactors = FALSE
      )
    })
    
    result <- bind_rows(rows)
    req(nrow(result) > 0)
    result
  })
  
  state_lm_summary_1990 <- reactive({
    req(input$sidebar_menu == "state")
    req("HPI with 1990 Base" %in% input$state_base_buttons)
    df <- selected_states_df()
    req(nrow(df) >= 2) #make sure at least 2 years selected
    
    states <- unique(df$State)
    
    rows <- lapply(states, function(st) {
      df_st <- df %>% filter(State == st)
      if (nrow(df_st) < 2 || n_distinct(df_st$Year) < 2) {
        return(NULL)
      }
      
      fit <- lm(`HPI with 1990 base` ~ Year, data = df_st)
      lm_summary <- summary(fit)
      lm_coefs <- coef(fit)
      slope_stats <- lm_summary$coefficients["Year", ]
      
      data.frame(
        State = st,
        y_intercept = unname(lm_coefs["(Intercept)"]),
        regression_coef = unname(lm_coefs["Year"]),
        Std_Error = unname(slope_stats["Std. Error"]),
        p_value = unname(slope_stats["Pr(>|t|)"]),
        r_squared = lm_summary$r.squared,
        stringsAsFactors = FALSE
      )
    })
    
    result <- bind_rows(rows)
    req(nrow(result) > 0)
    result
  })
  
  state_lm_summary_2000 <- reactive({
    req(input$sidebar_menu == "state")
    req("HPI with 2000 Base" %in% input$state_base_buttons)
    df <- selected_states_df()
    req(nrow(df) >= 2) #make sure at least 2 years selected
    
    states <- unique(df$State)
    
    rows <- lapply(states, function(st) {
      df_st <- df %>% filter(State == st)
      if (nrow(df_st) < 2 || n_distinct(df_st$Year) < 2) {
        return(NULL)
      }
      
      fit <- lm(`HPI with 2000 base` ~ Year, data = df_st)
      lm_summary <- summary(fit)
      lm_coefs <- coef(fit)
      slope_stats <- lm_summary$coefficients["Year", ]
      
      data.frame(
        State = st,
        y_intercept = unname(lm_coefs["(Intercept)"]),
        regression_coef = unname(lm_coefs["Year"]),
        Std_Error = unname(slope_stats["Std. Error"]),
        p_value = unname(slope_stats["Pr(>|t|)"]),
        r_squared = lm_summary$r.squared,
        stringsAsFactors = FALSE
      )
    })
    
    result <- bind_rows(rows)
    req(nrow(result) > 0)
    result
  })
  
  output$states_lm_info <- renderDataTable({
    result_lm_df <- state_lm_summary() %>%
      mutate(Base = "Base 1975")
    
    if ("HPI with 1990 Base" %in% input$state_base_buttons){
      states_1990_hpi <- state_lm_summary_1990() %>%
        mutate(Base = "Base 1990")
      result_lm_df <- bind_rows(result_lm_df, states_1990_hpi)
    }
    if ("HPI with 2000 Base" %in% input$state_base_buttons){
      states_2000_hpi <- state_lm_summary_2000() %>%
        mutate(Base = "Base 2000")
      result_lm_df <- bind_rows(result_lm_df, states_2000_hpi)
    }
    result_lm_df %>%
      relocate(State,Base,.before = 1)
  })
  
  ###### County/Zip Tab #####
  ### Matching Zips to Counties for zip select ###
  county4zip_df <- reactive({
    req(!is.null(input$states_select),length(input$states_select) > 0)
    
    county_df <- state4county_df()
    
    if (!is.null(county_df) && nrow(county_df) > 0){
      req(!is.null(input$county_select_list) && length(input$county_select_list) > 0)
        st_county <- county_df %>%
          filter(state_county %in% input$county_select_list) %>%
          pull(state_county) %>%
          unique()
        
        match_zip <- zip_to_county_df %>%
          filter(cw_state_county %in% st_county) %>%
          pull(zip5) %>%
          unique()
        
        zip5_hpi %>%
          filter(zip5 %in% match_zip)
    } else {
      st_abbr <- state_FHFA_data %>%
        filter(
          State %in% input$states_select,
        ) %>%
        distinct(Abbreviation) %>%
        pull(Abbreviation) %>%
        unique()
      
      match_zip <- zip_to_county_df %>%
        filter(
          State %in% st_abbr
        ) %>%
        pull(zip5) %>%
        unique()
      
      zip5_hpi %>%
        filter(
          zip5 %in% match_zip
        )
    }
  })
  
  ### Update County Select based on selected counties ###
  observeEvent(input$states_select, {
    req(input$sidebar_menu == "zip")
    
    county_choices <- state4county_df() %>%
      pull(state_county) %>%
      unique()
    
    current_counties <- isolate(input$county_select_list)
    kept_counties <- intersect(current_counties,county_choices)
    
    updateSelectizeInput(
      session = session,
      inputId = "county_select_list",
      choices = county_choices,
      selected = kept_counties
    )
  }, ignoreNULL = FALSE)
  
  ### Update Zip Select based on selected counties ###
  observeEvent(input$county_select_list, {
    req(input$sidebar_menu == "zip")
    
    zip_choices <- county4zip_df() %>%
      pull(zip5) %>%
      unique() %>%
      sort()
    
    kept_zips <- isolate(input$zip_select_list)

    updateSelectizeInput(
      session = session,
      inputId = "zip_select_list",
      choices = zip_choices,
      selected = kept_zips
    )
  }, ignoreNULL = FALSE)
  
  ### Reactive dfs for plots ###
  filtered_county_df <- reactive({
    req(input$sidebar_menu == "zip")
    req(length(input$county_select_list > 0))
    
    result_df <- county_hpi %>%
      filter(
        state_county %in% input$county_select_list,
        Year >= input$year_slider[1] & Year <= input$year_slider[2]
      ) %>%
      mutate(Series = as.character(state_county))
    
    result_df
  })
  
  filtered_zip_df <- reactive({
    req(input$sidebar_menu == "zip")
    req(length(input$zip_select_list) > 0)
    
    result_df <- zip5_hpi %>%
      filter(
        zip5 %in% input$zip_select_list,
        Year >= input$year_slider[1] & Year <= input$year_slider[2]
      ) %>%
      mutate(
        Series = str_pad(as.character(zip5), width = 5, side = "left", pad = "0")
        )
    
    result_df
  })
  
  ### Combining zip and county dfs ###
  zip_county_plot_df <- reactive({
    req(input$sidebar_menu == "zip")
    req(length(input$county_select_list) > 0 || length(input$zip_select_list) > 0)
    
    merge_list <- list()
    
    if (!is.null(input$county_select_list) && length(input$county_select_list) > 0){
      merge_list$county <- filtered_county_df()
    }
    
    if (!is.null(input$zip_select_list) && length(input$zip_select_list) > 0) {
      merge_list$zip <- filtered_zip_df()
    }
    
    plot_df <- bind_rows(merge_list)
    req(nrow(plot_df) > 0)
    plot_df
  })
  
  output$county_zip_plot <- renderPlot({
    plot_df <- zip_county_plot_df()
    
    base_layers <- list(
      geom_point(aes(y = HPI,color = Series,shape = "HPI"),size = 2))
    
    if ("HPI with 1990 Base" %in% input$zip_base_buttons) {
      base_layers <- c(base_layers,
                       list(geom_point(aes(y = `HPI with 1990 base`,
                                           color = Series,
                                           shape = "HPI with 1990 base"),size = 2)))
    }
    
    if ("HPI with 2000 Base" %in% input$zip_base_buttons) {
      base_layers <- c(base_layers,
                       list(geom_point(aes(y = `HPI with 2000 base`,
                                           color = Series,
                                           shape = "HPI with 2000 base"),size = 2)))
    }
    
    ggplot(plot_df, aes(x = Year)) +
      base_layers +
      labs(
        x = "Year",
        y = "HPI",
        color = "Series",
        shape = "Base"
      ) +
      theme_light() +
      theme(
        axis.title.x = element_text(face = "bold",size = "30px"),
        axis.title.y = element_text(face = "bold",size = "30px"),
        axis.text.x = element_text(face = "bold",size = "20px"),
        axis.text.y = element_text(face = "bold",size = "20px"),
        legend.background = element_rect(linewidth = 0.2,color = "black"),
        legend.position = "inside",
        legend.position.inside = c(0.02,0.98),
        legend.justification = c("left","top")
      )
  })
  
  output$zip_hover_info <- renderPrint({
    req(input$zip_plot_hover)
    
    df <- zip_county_plot_df()
    y_cols <- c("HPI")
    
    if ("HPI with 1990 base" %in% input$zip_base_buttons) {
      y_cols <- c(y_cols, "HPI with 1990 base")
    }
    if ("HPI with 2000 base" %in% input$zip_base_buttons) {
      y_cols <- c(y_cols, "HPI with 2000 base")
    }
    
    candidates <- lapply(y_cols, function(col_name) {
      pts <- nearPoints(
        df = df,
        coordinfo = input$zip_plot_hover,
        xvar = "Year",
        yvar = col_name,
        threshold = 7,
        maxpoints = 1
      )
      if (nrow(pts) > 0) {
        pts$Hovered_Metric <- col_name
        pts$Hovered_Value <- pts[[col_name]]
      }
      pts
    })
    
    all_pts <- bind_rows(candidates)
    
    if (nrow(all_pts) > 0) {
      # Pick the candidate closest in X/Y to the hover coordinates
      x_rng <- diff(range(df$Year, na.rm = TRUE))
      y_vals <- unlist(lapply(y_cols, function(c) df[[c]]), use.names = FALSE)
      y_rng <- diff(range(y_vals, na.rm = TRUE))
      
      x_rng <- ifelse(is.na(x_rng) || x_rng == 0, 1, x_rng)
      y_rng <- ifelse(is.na(y_rng) || y_rng == 0, 1, y_rng)
      
      dx <- (all_pts$Year - input$zip_plot_hover$x) / x_rng
      dy <- (all_pts$Hovered_Value - input$zip_plot_hover$y) / y_rng
      best_idx <- which.min(dx^2 + dy^2)
      
      cat(
        "Series:", all_pts$Series[best_idx],
        "| Metric:", all_pts$Hovered_Metric[best_idx],
        "| Year:", all_pts$Year[best_idx],
        "| Value:", all_pts$Hovered_Value[best_idx], "\n"
      )
    }
  })

  ### df for mlr table ###
  mlr_summary_df <- reactive({
    req(input$sidebar_menu == "zip")
    df <- zip_county_plot_df()
    req(nrow(df) > 2)
    
    # Map display row labels to exact column names in df
    targets <- list(
      "HPI"         = "HPI",
      "Base 1990"   = "HPI with 1990 base",
      "Base 2000"   = "HPI with 2000 base"
    )
    
    rows <- lapply(names(targets), function(label) {
      col_name <- targets[[label]]
      
      model_df <- df %>%
        select(HPI_Target = all_of(col_name), Year, Series)
      
      # Multiple linear regression: predicts target from Year + Series (counties/ZIPs)
      fit <- lm(HPI_Target ~ Year + Series, data = model_df)
      coefs <- tidy(fit, conf.int = TRUE)
      
      year_row <- filter(coefs, term == "Year")
      series_rows <- filter(coefs, str_starts(term, "Series"))
      
      rmse_val <- sqrt(mean(residuals(fit)^2))
      
      series_slopes_str <- if (nrow(series_rows) > 0) {
        paste0(
          str_remove(series_rows$term, "^Series"),
          "=",
          round(series_rows$estimate, 3),
          collapse = "; "
        )
      }
      
      tibble(
        Model = label,
        RMSE = round(rmse_val, 3),
        Intercept = round(coefs$estimate[coefs$term == "(Intercept)"][1], 3),
        year_slope = if (nrow(year_row) > 0) round(year_row$estimate[1], 4) else NA_real_,
        year_std.err = if (nrow(year_row) > 0) round(year_row$std.error[1], 4) else NA_real_,
        year_conf_low = if (nrow(year_row) > 0) round(year_row$conf.low[1], 4) else NA_real_,
        year_conf_high = if (nrow(year_row) > 0) round(year_row$conf.high[1], 4) else NA_real_,
        year_p_value = if (nrow(year_row) > 0) signif(year_row$p.value[1], 3) else NA_real_,
        `Series=slopes` = series_slopes_str,
        N_Obs = nrow(model_df)
      )
    })
    
    bind_rows(rows)
  })
  
  ###county/zip mlr data table ###
  output$zip_mlr_info <- renderDataTable({
    tryCatch({
      datatable(
      mlr_summary_df(),
      rownames = FALSE
      )
      },
      error = function(errMsg){
        if (inherits(errMsg, "shiny.silent.error")) {
          stop(errMsg)
        }
      }
    )
  })
}

##### Run the application #####
shinyApp(ui = ui, server = server)
# ================================================================
# STAT209 HW4 Question 1
# Shiny app for exploring the ER injuries data from Mastering Shiny
# ================================================================

# Load required packages.
# shiny builds the interactive web app.
# tidyverse is used for data manipulation and ggplot2 plots.
# vroom reads the tab-separated data files efficiently.
# DT creates interactive data tables for narratives.
library(shiny)
library(tidyverse)
library(vroom)
library(DT)

# ------------------------------------------------
# Step 1: Download the data if it is not available.
# ------------------------------------------------
# The ER injuries data come from the Mastering Shiny GitHub repository.
# I use a local neiss/ folder so the files do not need to be downloaded
# repeatedly after the first run.
if (!dir.exists("neiss")) {
  dir.create("neiss")
}

download_neiss <- function(name) {
  url <- "https://raw.githubusercontent.com/hadley/mastering-shiny/main/neiss/"
  dest <- file.path("neiss", name)

  # Download only if the local copy does not already exist.
  if (!file.exists(dest)) {
    download.file(paste0(url, name), dest, quiet = TRUE)
  }
}

download_neiss("injuries.tsv.gz")
download_neiss("population.tsv")
download_neiss("products.tsv")

# ------------------------------------------------
# Step 2: Read the data.
# ------------------------------------------------
# injuries: one row per ER injury record.
# population: US population by age and sex.
# products: product code lookup table.
injuries <- vroom("neiss/injuries.tsv.gz", show_col_types = FALSE)
population <- vroom("neiss/population.tsv", show_col_types = FALSE)
products <- vroom("neiss/products.tsv", show_col_types = FALSE)

# Create named choices for product selection.
# The user sees the product title, while the server receives the product code.
product_choices <- setNames(products$prod_code, products$title)

# ------------------------------------------------
# Step 3: Build the user interface.
# ------------------------------------------------
ui <- fluidPage(
  titlePanel("Exploring ER Injuries from NEISS 2017"),

  tabsetPanel(
    # --------------------------
    # Tab 1: Summary dashboard
    # --------------------------
    tabPanel(
      "Summary dashboard",
      sidebarLayout(
        sidebarPanel(
          selectInput(
            inputId = "prod_code",
            label = "Choose a product:",
            choices = product_choices,
            selected = 649
          ),
          sliderInput(
            inputId = "age_range",
            label = "Choose an age range:",
            min = 0,
            max = 100,
            value = c(0, 100)
          ),
          checkboxGroupInput(
            inputId = "sex_filter",
            label = "Choose sex:",
            choices = sort(unique(injuries$sex)),
            selected = sort(unique(injuries$sex))
          )
        ),

        mainPanel(
          h4("Weighted numerical summaries"),
          p("Counts are weighted using the NEISS weight variable, so they estimate national injury totals."),
          fluidRow(
            column(4, h5("Diagnosis"), tableOutput("diag_table")),
            column(4, h5("Body part"), tableOutput("body_part_table")),
            column(4, h5("Location"), tableOutput("location_table"))
          ),
          hr(),
          h4("Age and sex pattern"),
          plotOutput("age_sex_plot", height = "360px")
        )
      )
    ),

    # --------------------------
    # Tab 2: Narrative explorer
    # --------------------------
    tabPanel(
      "Narratives by body part",
      sidebarLayout(
        sidebarPanel(
          selectInput(
            inputId = "body_part_choice",
            label = "Choose injury body part:",
            choices = sort(unique(injuries$body_part)),
            selected = "Head"
          ),
          numericInput(
            inputId = "n_narratives",
            label = "Maximum number of narratives to display:",
            value = 25,
            min = 5,
            max = 200,
            step = 5
          ),
          helpText("The narratives are short text descriptions of the injury event.")
        ),

        mainPanel(
          h4("Patient narratives"),
          textOutput("narrative_count"),
          DTOutput("narrative_table")
        )
      )
    ),

    # --------------------------
    # Tab 3: Extra-credit tab
    # --------------------------
    tabPanel(
      "Extra: injury rates",
      sidebarLayout(
        sidebarPanel(
          selectInput(
            inputId = "rate_product",
            label = "Choose a product for rate plot:",
            choices = product_choices,
            selected = 649
          ),
          helpText("This tab joins the injuries data with the population table and reports injuries per 10,000 people.")
        ),

        mainPanel(
          h4("Estimated injury rate by age and sex"),
          plotOutput("rate_plot", height = "400px"),
          p("Rates are plotted only where population denominators are available.")
        )
      )
    )
  )
)

# ------------------------------------------------
# Step 4: Build the server logic.
# ------------------------------------------------
server <- function(input, output, session) {

  # Reactive data set used in the first tab.
  # It updates whenever the selected product, age range, or sex filter changes.
  selected_injuries <- reactive({
    injuries %>%
      filter(
        prod_code == as.numeric(input$prod_code),
        age >= input$age_range[1],
        age <= input$age_range[2],
        sex %in% input$sex_filter
      )
  })

  # Weighted diagnosis table.
  output$diag_table <- renderTable({
    selected_injuries() %>%
      count(diag, wt = weight, sort = TRUE, name = "estimated_n") %>%
      mutate(estimated_n = round(estimated_n, 0)) %>%
      head(10)
  })

  # Weighted body-part table.
  output$body_part_table <- renderTable({
    selected_injuries() %>%
      count(body_part, wt = weight, sort = TRUE, name = "estimated_n") %>%
      mutate(estimated_n = round(estimated_n, 0)) %>%
      head(10)
  })

  # Weighted location table.
  output$location_table <- renderTable({
    selected_injuries() %>%
      count(location, wt = weight, sort = TRUE, name = "estimated_n") %>%
      mutate(estimated_n = round(estimated_n, 0)) %>%
      head(10)
  })

  # Plot estimated injuries by age and sex.
  output$age_sex_plot <- renderPlot({
    selected_injuries() %>%
      count(age, sex, wt = weight, name = "estimated_n") %>%
      ggplot(aes(x = age, y = estimated_n, color = sex)) +
      geom_line(linewidth = 1, na.rm = TRUE) +
      labs(
        x = "Age",
        y = "Estimated number of injuries",
        color = "Sex",
        title = "Estimated number of injuries by age and sex"
      ) +
      theme_minimal()
  })

  # Reactive data set used in the narratives tab.
  selected_narratives <- reactive({
    injuries %>%
      filter(body_part == input$body_part_choice) %>%
      select(trmt_date, age, sex, race, body_part, diag, location, narrative) %>%
      arrange(desc(trmt_date))
  })

  # Show how many records match the selected body part.
  output$narrative_count <- renderText({
    paste0(
      "There are ", nrow(selected_narratives()),
      " records with body_part = '", input$body_part_choice, "'."
    )
  })

  # Display the selected narratives as an interactive table.
  output$narrative_table <- renderDT({
    selected_narratives() %>%
      head(input$n_narratives) %>%
      datatable(
        options = list(pageLength = 10, scrollX = TRUE),
        rownames = FALSE
      )
  })

  # Extra-credit plot: injury rate per 10,000 people.
  output$rate_plot <- renderPlot({
    injuries %>%
      filter(prod_code == as.numeric(input$rate_product)) %>%
      count(age, sex, wt = weight, name = "estimated_n") %>%
      left_join(population, by = c("age", "sex")) %>%
      mutate(rate = estimated_n / population * 10000) %>%
      ggplot(aes(x = age, y = rate, color = sex)) +
      geom_line(linewidth = 1, na.rm = TRUE) +
      labs(
        x = "Age",
        y = "Estimated injuries per 10,000 people",
        color = "Sex",
        title = "Estimated injury rate by age and sex"
      ) +
      theme_minimal()
  })
}

# Run the Shiny app.
shinyApp(ui = ui, server = server)

library(shiny)
library(bslib)

# Load lightweight research model

coefficients <- read.csv(
  "data/negative_binomial_coefficients.csv"
)

states <- read.csv("data/supported_states.csv")
years <- read.csv("data/supported_years.csv")

beta <- setNames(
  coefficients$estimate,
  coefficients$term
)

# Environmental association calculator

calculate_change <- function(noise, vehicles, temperature) {

  linear_change <-
    beta[["noisy_stops"]] * noise +
    beta[["vehicles"]] * vehicles +
    beta[["start_temp_f"]] * temperature

  100 * expm1(linear_change)
}

# Website interface

ui <- page_navbar(

  title = "AvianScope",

  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary = "#166534",
    bg = "#F4F7F5",
    fg = "#172B24"
  ),

  nav_panel(
    "Home",

    h1("AvianScope"),
    h4("Environmental Intelligence for Avian Conservation"),

    p(
      "Exploring relationships between traffic activity,
      noise disturbance, geography and observed bird
      abundance across the United States."
    ),

    layout_columns(

      value_box(
        title = "Research Visualizations",
        value = "24"
      ),

      value_box(
        title = "Held-out Test Surveys",
        value = "12,514"
      ),

      value_box(
        title = "Geographic Random Forest R-squared",
        value = "44.5%"
      )

    ),

    card(
      card_header("Bird Conservation Regions"),

      tags$img(
        src = "figures/us-bird-conservation-region-map-1.png",
        style = "width:100%;"
      )
    )
  ),

  nav_panel(
    "Environmental Simulator",

    layout_sidebar(

      sidebar = sidebar(

        h4("Scenario Parameters"),

        sliderInput(
          "noise",
          "Change in noisy stops",
          min = -50,
          max = 50,
          value = 10,
          step = 1
        ),

        sliderInput(
          "vehicles",
          "Change in vehicle observations",
          min = -200,
          max = 200,
          value = 0,
          step = 10
        ),

        sliderInput(
          "temperature",
          "Temperature change (F)",
          min = -20,
          max = 20,
          value = 0,
          step = 1
        ),

        actionButton("reset", "Reset Scenario")

      ),

      value_box(
        title = "Estimated Relative Change",
        value = textOutput("predicted_change")
      ),

      card(
        card_header("Relative Bird Abundance Index"),
        plotOutput("scenario_plot")
      ),

      card(
        card_header("Scientific Interpretation"),

        textOutput("interpretation"),

        p(
          "Estimates represent statistical associations,
          not causal effects. State and year are held
          constant. Scenario ranges are illustrative."
        )
      )
    )
  ),

  nav_panel(
    "Geographic Explorer",

    card(
      card_header("Bird Abundance by Conservation Region"),

      tags$img(
        src = "figures/bcr-bird-count-heat-map-1.png",
        style = "width:100%;"
      )
    ),

    card(
      card_header("Normalized Bird Abundance"),

      tags$img(
        src = "figures/bcr-normalized-bird-count-map-1.png",
        style = "width:100%;"
      )
    )
  ),

  nav_panel(
    "Research Analytics",

    layout_columns(

      card(
        card_header("Historical Noise Activity"),

        tags$img(
          src = "figures/annual-noise-activity-1.png",
          style = "width:100%;"
        )
      ),

      card(
        card_header("Historical Vehicle Activity"),

        tags$img(
          src = "figures/annual-vehicle-activity-1.png",
          style = "width:100%;"
        )
      )

    ),

    card(
      card_header("Model Performance Comparison"),

      tags$img(
        src = "figures/comparable-model-test-1.png",
        style = "width:100%;"
      )
    ),

    card(
      card_header("Environmental Associations"),

      tags$img(
        src = "figures/current-negative-binomial-effect-plots-1.png",
        style = "width:100%;"
      )
    )
  ),

  nav_panel(
    "Research Gallery",

    uiOutput("figure_gallery")
  ),

  nav_panel(
    "About",

    card(
      card_header("About AvianScope"),

      h3("Research Background"),

      p(
        "AvianScope builds upon a collaborative research
        project conducted through the Wharton Data
        Science Academy."
      ),

      h3("Methodology"),

      p(
        "The research applies linear regression,
        mixed-effects regression, negative binomial
        regression and random forest models to
        investigate observed bird abundance."
      ),

      h3("Model Evaluation"),

      p(
        "The geographic random forest achieved an
        R-squared of 0.445 on held-out survey routes,
        using log-transformed bird counts."
      ),

      h3("Limitations"),

      p(
        "Noise observations are not direct decibel
        measurements. Observed bird counts are affected
        by detection probability, survey conditions
        and other environmental variables. Statistical
        associations do not establish causation."
      ),

      tags$a(
        "View Research on GitHub",
        href = "https://github.com/InquisitiveMind27/AvianScope",
        target = "_blank"
      )
    )
  )
)

# Application server

server <- function(input, output, session) {

  scenario_change <- reactive({

    calculate_change(
      input$noise,
      input$vehicles,
      input$temperature
    )

  })

  output$predicted_change <- renderText({

    sprintf("%+.2f%%", scenario_change())

  })

  output$scenario_plot <- renderPlot({

    values <- c(
      100,
      100 + scenario_change()
    )

    barplot(
      values,
      names.arg = c("Reference", "Scenario"),
      col = c("#94A3B8", "#166534"),
      ylim = c(0, max(values) * 1.25),
      ylab = "Relative Bird Abundance Index",
      border = NA
    )

    abline(h = 100, lty = 2)

  })

  output$interpretation <- renderText({

    change <- scenario_change()

    if (abs(change) < 0.0001) {

      return("No estimated change from the reference scenario.")

    }

    paste0(
      "The fitted negative binomial model estimates a ",
      round(abs(change), 2),
      "% ",
      ifelse(change < 0, "decrease", "increase"),
      " in expected observed bird abundance relative ",
      "to the reference scenario."
    )

  })

  observeEvent(input$reset, {

    updateSliderInput(session, "noise", value = 0)
    updateSliderInput(session, "vehicles", value = 0)
    updateSliderInput(session, "temperature", value = 0)

  })

  output$figure_gallery <- renderUI({

    files <- list.files(
      "www/figures",
      pattern = "\\.png$"
    )

    cards <- lapply(files, function(file) {

      card(

        card_header(
          tools::toTitleCase(
            gsub(
              "-",
              " ",
              sub("-1\\.png$", "", file)
            )
          )
        ),

        tags$img(
          src = paste0("figures/", file),
          style = "width:100%;"
        )
      )
    })

    do.call(
      layout_columns,
      c(cards, list(col_widths = 6))
    )

  })
}

shinyApp(ui, server)

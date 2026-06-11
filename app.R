library(shiny)
library(shinydashboard)
library(ggiraph)
library(ggbeeswarm)
library(dplyr)
library(ggplot2)

source("R/plots.R")

model_dirs <- list.dirs("output", full.names = FALSE, recursive = FALSE)
model_dirs <- model_dirs[sapply(model_dirs, function(d) {
  file.exists(file.path("output", d, "prediction_main.csv"))
})]

# ── UI ──────────────────────────────────────────────────────────────────────

header <- dashboardHeader(
  title = div(tags$img(src = "logo_jarquin_uf.png", class = "logo-image"), "CHiDO tools")
)

sidebar <- dashboardSidebar(
  sidebarMenu(
    id = "tabs",
    menuItem("Visualization",  tabName = "viz",          icon = icon("chart-bar")),
    menuItem("Instructions",   tabName = "instructions",  icon = icon("circle-info"))
  )
)

body <- dashboardBody(
  tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "custom.css"),
    tags$link(rel = "icon",       type = "image/png", href = "logo_32x32.png")
  ),

  tabItems(

    tabItem(
      tabName = "viz",
      fluidRow(
        box(
          width = 4, class = "upload-box",
          selectInput("selected_model", "1. Choose Prediction Model:",
                      choices = sort(model_dirs), selected = sort(model_dirs)[1]),
          helpText("1. Select a model to visualize its predictions."),
          radioButtons("predict_plot_cv", "2. Select Visualization Type:",
                       choices = c("CV2/CV1", "CV0/CV00"), selected = "CV2/CV1", inline = TRUE),
          tags$ul(
            tags$li("CV2/CV1 → predictions in seen environments: ",
                    tags$span(style="color:#FA4616; font-weight:bold;", "orange"), " for genotypes seen before (CV2), ",
                    tags$span(style="color:#27AE60; font-weight:bold;", "green"), " for first-time genotypes (CV1)."),
            tags$li("CV0/CV00 → predictions in new environments: ",
                    tags$span(style="color:#FA4616; font-weight:bold;", "orange"), " for genotypes with training history (CV0), ",
                    tags$span(style="color:#27AE60; font-weight:bold;", "green"), " for fully new genotypes (CV00)."),
            tags$li("Training observations are always shown in ",
                    tags$span(style="color:#0021A5; font-weight:bold;", "blue"), ".")
          ),
          tags$hr(style = "margin-top:-20px;"),
          uiOutput("predict_cv_options")
        ),
        box(
          width = 8, height = "680px",
          girafeOutput("predict_plot", height = "620px")
        )
      )
    ),

    tabItem(
      tabName = "instructions",
      fluidRow(
        box(
          width = 12, class = "upload-box",

          h3("CHiDO"),
          p("This demo is powered by ", strong("CHiDO"),
            ", a no-code platform for the integration of multi-omic datasets and G", HTML("&times;"), "E interactions in genomic selection pipelines."),
          p("González, F., García‐Abadillo, J., & Jarquín, D. (2025). Introducing CHiDO—A No Code Genomic Prediction software implementation", tags$br(), "for the characterization and integration of driven omics. ",
            em("The Plant Genome"), ", 18(1), e20519. ",
            tags$a(href = "https://acsess.onlinelibrary.wiley.com/doi/full/10.1002/tpg2.20519",
                   "10.1002/tpg2.20519", target = "_blank")),
          p("You can access the full app at ", tags$a(href = "https://jarquinlab.shinyapps.io/chido/",
                                 "https://jarquinlab.shinyapps.io/chido/", target = "_blank"), "."),
          p("The code and data for this demo are openly available on ",
            tags$a(href = "https://github.com/gabadillo/NAPB-demo", "GitHub", target = "_blank"), "."),
          tags$hr(),

          h3("This Example"),
          p("Phenotypes from the ",
            tags$a(href = "https://www.genomes2fields.org/home/", "Genomes to Field (G2F)", target = "_blank"),
            " dataset were predicted using CHiDO with 5,000 iterations (500 burn-in)."),
          tags$ul(
            tags$li("Training set: ", strong("4 environments"), " and ", strong("538 genotypes"), " (1,878 observations)."),
            tags$li("Prediction set: ", strong("9 new environments"), " and ", strong("242 genotypes"), " (749 requested predictions).")
          ),
          tags$hr(),

          h3("Data"),
          tags$ul(
            tags$li(code("data/"), " — raw input files used for training and prediction:",
                    tags$ul(
                      tags$li(code("TRN/"), " — 4 environments, 538 genotypes, 1,878 phenotypic observations.",
                              tags$ul(
                                tags$li(code("1_pheno.csv"), " — phenotypic observations (EID × GID)."),
                                tags$li(code("2_coordinates.csv"), " — 2 variables at the EID level."),
                                tags$li(code("3_soil.csv"), " — 23 variables at the EID level."),
                                tags$li(code("4_weather.csv"), " — 108 variables at the EID level."),
                                tags$li(code("5_geno.csv"), " — 2,425 SNP markers at the GID level; includes all 603 genotypes (TRN and PRD)."),
                                tags$li(code("6_ecs.csv"), " — 654 variables at the EID level.")
                              )),
                      tags$li(code("PRD/"), " — 9 environments, 242 genotypes, 749 predictions requested. Omic files (2–6) share the same variables as TRN.",
                              tags$ul(
                                tags$li(code("1_prompt.csv"), " — environment–genotype combinations to predict (PRD equivalent of the phenotype file).")
                              ))
                    )),
            tags$li(code("output/"), " — one folder per model (M0–M6), each containing:",
                    tags$ul(
                      tags$li(code("prediction_main.csv"), " — full TRN + PRD results used for visualization."),
                      tags$li(code("prediction_prompt.csv"), " — predicted values for the PRD prompt.")
                    ))
          ),
          tags$hr(),

          h3("Prediction classes"),
          helpText("Although we are not performing cross-validation here, we can label each prediction by the relationship with the training set (new/seen genotype or new/seen environment)."),
          uiOutput("cv_scheme_ui"),
          tags$hr(),

          fluidRow(
            column(5,
              h3("Model Terms"),
              tags$table(
                style = "width:100%;",
                tags$tbody(
                  tags$tr(tags$td(style="padding:3px 6px;", code("E")),  tags$td(style="padding:3px 6px;", "Environment effect")),
                  tags$tr(tags$td(style="padding:3px 6px;", code("L")),  tags$td(style="padding:3px 6px;", "Line effect (no marker info)")),
                  tags$tr(tags$td(style="padding:3px 6px;", code("G")),  tags$td(style="padding:3px 6px;", "Genomic marker effects")),
                  tags$tr(tags$td(style="padding:3px 6px;", code("C")),  tags$td(style="padding:3px 6px;", "Geographic coordinates")),
                  tags$tr(tags$td(style="padding:3px 6px;", code("S")),  tags$td(style="padding:3px 6px;", "Soil variables")),
                  tags$tr(tags$td(style="padding:3px 6px;", code("W")),  tags$td(style="padding:3px 6px;", "Weather variables")),
                  tags$tr(tags$td(style="padding:3px 6px;", code("P")),  tags$td(style="padding:3px 6px;", "Physiological / EC parameters")),
                  tags$tr(tags$td(style="padding:3px 6px;", code("XY")), tags$td(style="padding:3px 6px;", "Interaction term (e.g. EG = G×E)"))
                )
              )
            ),
            column(7,
              h3("Models"),
              tags$table(
                style = "width:100%; border-collapse:collapse;",
                tags$thead(tags$tr(
                  tags$th(style="text-align:left; padding:5px; border-bottom:2px solid #ddd;", "Model"),
                  tags$th(style="text-align:left; padding:5px; border-bottom:2px solid #ddd;", "Formula")
                )),
                tags$tbody(
                  tags$tr(style="background:#f9f9f9;",
                    tags$td(style="padding:5px; border-bottom:1px solid #eee;", strong("M0")),
                    tags$td(style="padding:5px; border-bottom:1px solid #eee;", code("E + L + EL"))),
                  tags$tr(
                    tags$td(style="padding:5px; border-bottom:1px solid #eee;", strong("M1")),
                    tags$td(style="padding:5px; border-bottom:1px solid #eee;", code("E + G + EG"))),
                  tags$tr(style="background:#f9f9f9;",
                    tags$td(style="padding:5px; border-bottom:1px solid #eee;", strong("M2")),
                    tags$td(style="padding:5px; border-bottom:1px solid #eee;", code("E + G + EG + C + CG"))),
                  tags$tr(
                    tags$td(style="padding:5px; border-bottom:1px solid #eee;", strong("M3")),
                    tags$td(style="padding:5px; border-bottom:1px solid #eee;", code("E + G + EG + S + SG"))),
                  tags$tr(style="background:#f9f9f9;",
                    tags$td(style="padding:5px; border-bottom:1px solid #eee;", strong("M4")),
                    tags$td(style="padding:5px; border-bottom:1px solid #eee;", code("E + G + EG + W + WG"))),
                  tags$tr(
                    tags$td(style="padding:5px; border-bottom:1px solid #eee;", strong("M5")),
                    tags$td(style="padding:5px; border-bottom:1px solid #eee;", code("E + G + EG + P + PG"))),
                  tags$tr(style="background:#f9f9f9;",
                    tags$td(style="padding:5px;", strong("M6")),
                    tags$td(style="padding:5px;", code("E + G + EG + C + CG + S + SG + W + WG + P + PG")))
                )
              ),
              p(style="margin-top:8px; font-size:12px; color:#666;",
                "Each interaction term captures a genotype-by-environment effect for that omic layer.")
            )
          ),
        )
      )
    )
  )
)

ui <- dashboardPage(
  title = "CHiDO tools", skin = "black",
  header,
  sidebar,
  body
)

# ── Server ───────────────────────────────────────────────────────────────────

server <- function(input, output, session) {

  # ── Welcome modal (once per session) ─────────────────────────────────────
  observe({
    showModal(modalDialog(
      title = "Hi!",
      p("You're here because you scanned my poster at the ",
        strong("NAPB 2026 Annual Meeting"), " — welcome!"),
      p("You are exploring a live demo of a new prediction feature in ",
        strong("CHiDO"), ", a no-code platform for multi-omics integration and G", HTML("&times;"), "E modeling for ", strong("genomic selection"), " pipelines."),
      tags$ul(
        tags$li("Tap ", strong("Explore"), " to play with the visualizations."),
        tags$li("Tap ", strong("Instructions"), " to learn about the data, models, and CV schemes.")
      ),
      p("Feel free to reach out at ",
        tags$a(href = "mailto:garciaabadillo.j@ufl.edu", "garciaabadillo.j@ufl.edu"),
        " if you have any questions."),
      footer = tagList(
        actionButton("modal_instructions", "Instructions", class = "btn-default"),
        modalButton("Explore")
      ),
      easyClose = TRUE
    ))
  }) |> bindEvent(session$clientData$url_hostname, once = TRUE)

  observeEvent(input$modal_instructions, {
    removeModal()
    updateTabItems(session, "tabs", "instructions")
  })

  aux_out <- reactive({
    req(input$selected_model)
    df <- read.csv(file.path("output", input$selected_model, "prediction_main.csv"),
                   stringsAsFactors = FALSE)
    trn_gids   <- unique(df$GID[df$Set == "TRN"])
    trn_eids   <- unique(df$EID[df$Set == "TRN"])
    df$new_gen <- !(df$GID %in% trn_gids)
    df$new_env <- !(df$EID %in% trn_eids)
    df
  })

  # ── CV scheme renderUI (instructions tab) ────────────────────────────────
  output$cv_scheme_ui <- renderUI({
    df  <- aux_out()
    prd <- df %>% filter(Set == "PRD")
    cv_counts <- if ("PRD_type" %in% colnames(prd) && nrow(prd) > 0)
      prd %>% count(PRD_type) %>% arrange(PRD_type)
    else NULL

    get_count <- function(type) {
      if (is.null(cv_counts)) return("")
      n <- cv_counts$n[cv_counts$PRD_type == type]
      if (length(n) > 0) sprintf(" (%d predictions)", n) else ""
    }

    link_cv <- function(cv_type) {
      tags$a(href = "#",
             style = "color:inherit; text-decoration:underline; cursor:pointer;",
             onclick = sprintf("Shiny.setInputValue('switch_to_viz', '%s', {priority:'event'}); return false;", cv_type),
             paste(cv_type, "visualization"))
    }

    tags$ul(
      tags$li(strong("CV2"), " — Genotype seen in training, environment seen in training", get_count("CV2"),
              tags$br(), tags$span(style="font-size:13px;", "Appears ", tags$span(style="color:#FA4616; font-weight:bold;", "orange"), " in the ", link_cv("CV2/CV1"), ".")),
      tags$li(strong("CV1"), " — New genotype, environment seen in training", get_count("CV1"),
              tags$br(), tags$span(style="font-size:13px;", "Appears ", tags$span(style="color:#27AE60; font-weight:bold;", "green"), " in the ", link_cv("CV2/CV1"), ".")),
      tags$li(strong("CV0"), " — Genotype seen in training, new environment", get_count("CV0"),
              tags$br(), tags$span(style="font-size:13px;", "Appears ", tags$span(style="color:#FA4616; font-weight:bold;", "orange"), " in the ", link_cv("CV0/CV00"), ".")),
      tags$li(strong("CV00"), " — New genotype and new environment", get_count("CV00"),
              tags$br(), tags$span(style="font-size:13px;", "Appears ", tags$span(style="color:#27AE60; font-weight:bold;", "green"), " in the ", link_cv("CV0/CV00"), "."))
    )
  })

  # ── CV scheme hyperlinks → jump to viz tab ────────────────────────────────
  observeEvent(input$switch_to_viz, {
    updateTabItems(session, "tabs", "viz")
    updateRadioButtons(session, "predict_plot_cv", selected = input$switch_to_viz)
  })

  # ── Viz controls ───────────────────────────────────────────────────────────
  output$predict_cv_options <- renderUI({
    req(input$predict_plot_cv)
    new_envs <- sort(setdiff(aux_out()$EID, aux_out()$EID[aux_out()$Set == "TRN"]))

    if (input$predict_plot_cv == "CV2/CV1") {
      wellPanel(
        h4("CV2/CV1 Visualization Settings"),
        sliderInput("p_sel_cv1", "% of genotypes to discard:",
                    min = 0, max = 100, value = 80, post = "%"),
        helpText("Slide right to discard more genotypes and focus on the top candidates. At 80%, only the top 20% are highlighted."),
        radioButtons("top_cv1", "Optimize Trait For:",
                     choices = c("Higher is Better" = TRUE, "Lower is Better" = FALSE),
                     selected = TRUE, inline = TRUE),
        helpText("Select whether a higher or lower predicted trait value is desirable for your analysis (e.g., higher yield vs. lower disease score).")
      )
    } else {
      wellPanel(
        h4("CV0/CV00 Visualization Settings"),
        selectInput("new_env_cv0", "Select Environment for Analysis:",
                    choices = new_envs, selected = NULL),
        helpText("Choose a specific predicted environment to identify the top/bottom genotypes for comparison across other environments."),
        sliderInput("k_cv0", "Number of Top Genotypes (k):", min = 1, max = 10, value = 5, step = 1),
        helpText("Specify how many of the best or worst performing genotypes from the selected environment to highlight for comparison."),
        radioButtons("top_cv0", "Optimize Trait For:",
                     choices = c("Higher is Better" = TRUE, "Lower is Better" = FALSE),
                     selected = TRUE, inline = TRUE),
        helpText("Select whether a higher or lower predicted trait value is desirable when determining the 'top' genotypes (e.g., higher yield vs. lower disease score)."),
        checkboxInput("cv0_only", "Show only verifiable candidates (CV0)", value = TRUE),
        helpText("When checked, top-k selection is restricted to genotypes already observed in training environments (CV0). Uncheck to also include fully new genotypes (CV00, shown in green).")
      )
    }
  })

  output$predict_plot <- renderGirafe({
    if (input$predict_plot_cv == "CV2/CV1") {
      req(input$p_sel_cv1)
      cv1_pred_plot(aux_out(), (100 - input$p_sel_cv1) / 100, as.logical(input$top_cv1))
    } else {
      req(input$new_env_cv0)
      cv0_radial_plot(aux_out(), input$k_cv0, input$new_env_cv0,
                      as.logical(input$top_cv0), isTRUE(input$cv0_only))
    }
  })
}

shinyApp(ui, server)

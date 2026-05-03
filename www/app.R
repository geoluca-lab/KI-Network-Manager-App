# ===================================================
# KI KI DataBase MANAGER - SHINY APP
# ===================================================
# Purpose:
# This Shiny app provides a user interface for the KI pipeline.
#
# It allows the user to:
# - choose the workflow (template or unharmonised)
# - upload the required input files
# - enter the data collection cycle
# - optionally provide a history directory
# - run the full pipeline
# - preview key outputs
# - export outputs to disk
#
# Design principle:
# The app is only a front-end controller.
# The actual business logic stays in the sourced pipeline scripts.
# ===================================================
#03_outputs/03_KI_history
#03_outputs/03_KI_history

# ===================================================
# 1. Load required libraries
# ===================================================
# shiny  : app framework
# readr  : read CSV files
# readxl : read Excel files
# DT     : interactive data tables in the UI
# dplyr  : some data manipulation used in previews

library(shiny)
library(readr)
library(readxl)
library(DT)
library(dplyr)
library(ggplot2)


# ===================================================
# 2. Load pipeline functions
# ===================================================
# These files contain the backend logic of the application.
# They are sourced in dependency order:
#
# - utils first, because later scripts rely on shared helpers
# - validation before pipeline execution
# - harmonisation and update functions before orchestration
# - export functions at the end
#
# Important:
# The app assumes it is run from the project root so that
# these relative paths work correctly.

source("01_src/utils.R")
source("01_src/validate_inputs.R")
source("01_src/harmonise_functions.R")
source("01_src/update_masterlist_functions.R")
source("01_src/history_sector_recall_functions.R")
source("01_src/run_pipeline.R")
source("01_src/export_functions.R")


# ===================================================
# 3. Helper function to read uploaded files
# ===================================================
# Purpose:
# Read a file uploaded through Shiny, based on its extension.
#
# Supported formats:
# - CSV
# - XLSX / XLS
#
# Why this helper is useful:
# It allows the rest of the server logic to stay simple.
# Instead of repeating "if csv / if excel" each time, the
# app uses this one function whenever a file is uploaded.

read_uploaded_file <- function(path) {

  ext <- tools::file_ext(path)

  if (tolower(ext) %in% c("csv")) {
    return(
      readr::read_csv(
        path,
        col_types = readr::cols(.default = "c")  # <- force all as character
      )
    )
  }

  if (tolower(ext) %in% c("xlsx", "xls")) {
    return(
      readxl::read_excel(path) %>%
        mutate(across(everything(), as.character))
    )
  }

  stop("Unsupported file type. Please upload a CSV or Excel file.")
}

build_sector_outputs_from_ml <- function(
    ML,
    sectors = app_sectors,
    variables_to_keep = c(
      "ki_id",
      "ki_occupation",
      "ki_place_of_work",
      "ki_admin1",
      "ki_admin2",
      "ki_admin3",
      "ki_history",
      "ki_assessment_enu"
    )
) {

  if (!"ki_sector_info" %in% names(ML)) {
    return(list())
  }

  sector_list <- list()

  for (sector in sectors) {
    sector_list[[sector]] <- ML %>%
      dplyr::filter(
        stringr::str_detect(
          dplyr::coalesce(ki_sector_info, ""),
          stringr::regex(paste0("\\b", sector, "\\b"), ignore_case = TRUE)
        )
      ) %>%
      dplyr::select(
        dplyr::any_of(variables_to_keep),
        dplyr::contains(sector)
      )
  }

  sector_list
}

# ===================================================
# 4. User interface
# ===================================================
# The UI has:
# - a page title
# - a short instruction paragraph
# - a sidebar with inputs and action buttons
# - a main panel with previews and messages

ui <- navbarPage(

  title = div(
    style = "display:flex; align-items:center;",
    img(src = "network_icon.png", height = "30px", style = "margin-right:15px;"),
    span(
      "Key Informant Network Manager",
      style = "color:#EE5859; font-size:24px; font-weight:bold; letter-spacing:0.5px;"
    )
  ),
  header = tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "styles.css")
  ),
  id = "main_navbar",

  # -------------------------------------------------
  # PAGE 1 — HOME
  # -------------------------------------------------
  tabPanel(
    "Home",

    div(
      class = "home-hero",
      div(
        class = "home-overlay",

        fluidRow(
          column(width = 2),

          column(
            width = 8,

            div(
              class = "home-box",

              h2("KI Network Manager", class = "home-title"),
              p(
                class = "home-subtitle",
                "Upload, update, and explore your KI Database through a single workflow."
              ),

              hr(),

              h4("Select Action and Upload Files"),

              radioButtons(
                "app_mode",
                "What is your desired action?",
                choices = c(
                  "Explore KI DataBase" = "navigation",
                  "Update KI DataBase" = "update"
                )
              ),

              fileInput(
                inputId = "ml_file",
                label = "Upload KI DataBase",
                accept = c(".csv", ".xlsx", ".xls")
              ),

              conditionalPanel(
                condition = "input.app_mode == 'update'",

                fileInput(
                  inputId = "input_data_file",
                  label = "Upload a dataset to update or integrate into the KIDB",
                  accept = c(".csv", ".xlsx", ".xls")
                )
              ),

              conditionalPanel(
                condition = "input.input_data_file !== null",

                radioButtons(
                  inputId = "data_collection_cycle_choice",
                  label = "Data collection cycle",
                  choices = c(
                    "KI outreach" = "ki_inclusion",
                    "Referral" = "referred",
                    "Other" = "other"
                  ),
                  selected = character(0),
                  inline = TRUE
                )
              ),

              conditionalPanel(
                condition = "input.data_collection_cycle_choice == 'other'",

                textInput(
                  inputId = "data_collection_cycle_other",
                  label = "Specify other data collection cycle",
                  placeholder = "e.g. NRC_list, WASH_03_25, MIS"
                )
              ),



              conditionalPanel(
                condition = "input.data_collection_cycle_choice ||input.data_collection_cycle_othere",

                radioButtons(
                  inputId = "workflow",
                  label = "Are your dataset column names already standardised according to the KIDB format?",
                  choices = c(
                    "No – my dataset columns need to be harmonised to match the KIDB standard" = "unharmonised",
                    "Yes – my dataset comes from the KI Kobo questionnaire template (already standardised)" = "template"
                  ),
                  selected = character(0)
                )
              ),

              conditionalPanel(
                condition = "input.app_mode == 'update' && input.workflow == 'unharmonised'",

                fileInput(
                  inputId = "dictionary_file",
                  label = "Upload the dictionary needed for column harmonisation",
                  accept = c(".csv", ".xlsx", ".xls")
                )
              ),

              conditionalPanel(
                condition = "input.ml_file && (input.app_mode == 'navigation' || input.workflow == 'template' || input.workflow == 'unharmonised')",

                radioButtons(
                  inputId = "history_available",
                  label = "Do you have an existing KI history file?",
                  choices = c("No" = "no", "Yes" = "yes"),
                  selected = character(0)
                )
              ),

              conditionalPanel(
                condition = "input.history_available == 'yes'",

                fileInput(
                  inputId = "history_file",
                  label = "Upload KI history file",
                  accept = c(".csv", ".xlsx", ".xls")
                )
              ),

              conditionalPanel(
                condition = "input.app_mode == 'update' && input.input_data_file && (input.workflow == 'template' || (input.workflow == 'unharmonised' && input.dictionary_file))",

                actionButton(
                  inputId = "run_btn",
                  label = "Run update/integration",
                  class = "btn-primary"
                )
              ),

              br(),
              h4("Outputs"),
              p("Messages"),
              verbatimTextOutput("messages_out"),

              p("Warnings"),
              verbatimTextOutput("warnings_out"),

              p("Summary"),
              tableOutput("summary_table")
            )
          ),

          column(width = 2)
        )
      )
    )
  ),
  # -------------------------------------------------
# PAGE 2 — KI DataBase PREVIEW
# -------------------------------------------------
tabPanel(
  "KI DataBase Navigation",

  fluidPage(
    h4("Explore KI DataBase using filters, visualise results and download if needed."),


      div(
        class = "filter-panel-secondary",

        div(class = "filter-title"),
      fluidRow(
      column(
        width = 3,
        selectInput(
          inputId = "ml_filter_category_1",
          label = "Filter by category",
          choices = c(
            "None" = "",
            "Admin 1" = "ki_admin1",
            "Admin 2" = "ki_admin2",
            "Admin 3" = "ki_admin3",
            "Sector" = "__sector__"
          ),
          selected = ""
        )
      ),
      column(    width = 3,
                         uiOutput("ml_filter_category_ui_2")),
      column(
        width = 3,
        br(),
        downloadButton("download_ml_ki_only", "Download full - field")
      ),
      column(
        width = 3,
        br(),
      ),
    ),

    fluidRow(
      column(
        width = 3,
        uiOutput("ml_filter_value_ui_1")
      ),
      column(
        width = 3,
        uiOutput("ml_filter_value_ui_2")
      ),
      column(
        width = 3,
        br(),
        downloadButton("download_filtered_ml", "Download filtered - field")
      ),
      column(
        width = 3,
        br(),
        actionButton("clear_filter", "Clear filters"),         textOutput("ml_row_count")

      )
      # ,
      # column(
      #   width = 2,
      #   br(),
      #   textOutput("ml_row_count")
      # )
    )),

    tabsetPanel(

      tabPanel(
        "Table",
        DTOutput("ml_preview")
      ),

      tabPanel(
        "Graph",
        br(),
        h4(textOutput("dynamic_plot_title")),
        plotOutput("dynamic_filter_plot")
      ),

      tabPanel(
        "Summary",
        br(),
        h4(textOutput("dynamic_summary_title")),
        tableOutput("dynamic_summary_table")
      )
    )     )
),
tabPanel(
  "Operational Outputs",

  fluidPage(
    fluidRow(
      column(
        width = 8,
    # -------------------------------------------------
    # Page title and explanation
    # -------------------------------------------------
    h1("Operational Outputs"),

    p(
      "This page presents the main operational outputs generated by the KI Network Manager process:"
    ),
    tags$ul(
      tags$li(
        strong("KI by Sector: "),
        "Organises Key Informants by sector and displays all sector-specific variables."
      ),
      tags$li(
        strong("KI History: "),
        "Stores the full history of contacts with each Key Informant. This is useful for tracking responses over time and supporting a more in-depth evaluation of each KI."
      ),
      tags$li(
        strong("Recontact List: "),
        "Lists Key Informants who require follow-up contact for the data collection cycle you selected. This function works only if the Kobo Questionnaire Template for KI Network Management was used during data collection. It identifies KIs who were unavailable or did not respond and should be recontacted."
      )
    ,


    )),
    column(
      width = 4,
      div(
        class = "filter-panel",

        div(class = "filter-title", "KI Network Manager – Downloads"),


        h4("Important: Please download and save the updated resources below."),

        p("Updated KI Network Database (to be used for the next update cycle):"),
        downloadButton(
          "download_full_ml",
          "Download KI Network Database",
          class = "btn-ki"
        ),

        br(),
        br(),

        p("Updated KI History file (used to track and consolidate KI information over time):"),
        downloadButton(
          outputId = "download_full_ki_history",
          label = "Download KI History",
          class = "btn-ki"
        )

    ))),

    tabsetPanel(

    # -------------------------------------------------
    # Internal tabs for operational outputs
    # -------------------------------------------------

    tabPanel(
      "KI History",

      br(),

      h4("KI History"),

      p(
        "This section stores the full historical record of each KI. "
      ),
      textOutput("ki_history_row_count"),

      p(
        " Standard KIDB variables are kept in their respective columns, making it easy to track changes in key information over time. "
      ),
      p(
        "  The blue columns contain the information which was collected for each specific data collection cycle: "
      ),
      p(
        "-  -header- represents the column name"
      ),
      p(
        "- -value- corresponds to the dataset entry. "
      ),
      p(
        " This separation is necessary because the data comes from different, non-compatible datasets, and it allows for consistent storage and easier interpretation."
      ),
      p(" Columns from select-multiple questions (with . or /) are excluded from the history to improve readability and performance."
      ),


      # -------------------------------------------------
      # Section 2: Filtered KI history
      # -------------------------------------------------
      div(
        class = "filter-panel-secondary",

        div(class = "filter-title", "Filtered KI History"),

        p(
          "Select one KI ID to review and download that KI's history records only."
        ),

        uiOutput("ki_history_id_ui"),




        br(),

        DTOutput("ki_history_selected_table"),
        br(),

        downloadButton(
          outputId = "download_selected_ki_history",
          label = "Download selected KI history"
        )
      )
    ),
    tabPanel(
      "KI by Sector",

      br(),

      h4("KI by Sector"),

      p(
        "This section highlights the sector-specific information stored in the updated KI DataBase."
      ),

      p(
        "This page helps document and summarise the additional sector-related information available in the dataset."
      ),

      h4("Sector-specific variables available"),
      tableOutput("sector_variable_table"),

      br(),

      downloadButton(
        outputId = "download_sector_workbook",
        label = "Download full sector workbook"
      )
    ),
    tabPanel(
      "Recontact List",

      br(),

      h4("Recontact List"),

      p(
        "This table shows all KIs flagged for follow-up in the dataset you inputted."
      ),

      textOutput("recall_row_count"),

      br(),

      downloadButton(
        outputId = "download_recall_list",
        label = "Download recall list"
      ),

      br(), br(),

      DTOutput("recall_full_table")
    )

    )
  )
),
tabPanel(
  "Documentation",

  # ---------------------------
  # Kobo template download
  # ---------------------------

  fluidRow(

    # -------------------------------------------------
    # Left column: explanation
    # -------------------------------------------------
    column(
      width = 10,

      h1("Kobo Questionnaire Template for KI Network management"),

      h4("This template can be used in the following ways:"),

      tags$ul(
        tags$li("Integrated at the beginning of an existing KI assessment to review and update KI information during interviews."),

        tags$li(
          "Used as a standalone tool to:",
          tags$ul(
            tags$li("Update information for existing Key Informants (KIs)."),
            tags$li("Expand the KI network by collecting referrals from existing KIs included in the KI DataBase.")          )
        )
      ),
      br(),
      h4("Why should I use this template?"),
      div(
        "Easy to ",

        class = "info-box",
        strong("copy-paste at the beginning  ")," of your data collection questionnaire",
      ),

      div(
        class = "info-box",
        "Adaptable for both",
        strong("In-person and phone ")," data collection",
      ),
      div(
        class = "info-box",
        strong("Easy integration with KI database"),"through KOBO Media File, which allows for live retrieval of information within your round of data collection",
      ),

      div(
        class = "info-box",
        "Framework for",
        strong("KI performance tracking ")," through evaluation by enumerators at the time of data collection",
      ),

      div(
        class = "info-box",
        strong("Referral section"),", where KI are asked to provide contacts of further knowledgable people to integrate in the KI Network",
      )
    ),


    # -------------------------------------------------
    # Right column: download box
    # -------------------------------------------------
    column(
      width = 2,

      div(
        class = "download-card",

        div(class = "download-card-title", "Download Kobo Template"),

        p("Find here the template for download. Be sure to modify as needed before using (e.g. admin choices)"
        ),

        div(
          class = "download-card-footer",
          downloadButton(
            outputId = "download_kobo_template",
            label = "Download"
          )
        )
      ),
      div(
        class = "download-card",

        div(class = "download-card-title", "Dictionary for Referrals"),

        p(
          "If the Kobo Questionnaire Template for KI Network management has been used, used this pre-filled dictionary to map referrals into the KI DataBase."
        ),

        div(
          class = "download-card-footer",
          downloadButton(
            outputId = "download_dictionary_referral",
            label = "Download"
          )
        )
      )
    )
  ),

  br(), br(),

  # ---------------------------
  # FAQ / Documentation viewer
  # ---------------------------
  fluidRow(

    # -------------------------------------------------
    # Left column: explanation
    # -------------------------------------------------
    column(
      width = 8,
  h1("Frequently-Asked Questions"),


  tags$iframe(
    src = "Documentation.pdf",
    width = "100%",
    height = "600px",
    style = "border: none;"
  )),
  column(
    width = 4,
    h1("Documentation"),

    p("The following documents are available to support the implementation of KI data collection:"),

    HTML("
  <ul>
    <li><a href='https://alnap.org/documents/7391/conducting-key-informant-interviews-kumar.pdf' target='_blank'>CONDUCTING KEY INFORMANT INTERVIEWS IN DEVELOPING CONTRIES, A.I.D.</a></li>
    <li><a href='https://yourlink_here' target='_blank'>KI DataBase Template</a></li>
  </ul>
  "),
    br(), br(),

    h1("Source Code and Contact"),

    HTML("
  <p>
  This application is open-source and the source code is available on GitHub:<br>
  <a href='https://github.com/yourusername/your-repository' target='_blank'>
  https://github.com/yourusername/your-repository
  </a>
  </p>

  <p>
  For questions, suggestions, or collaboration inquiries, please contact the developer:<br>
  <a href='mailto:gianluca.blaco@gmail.com'>gianluca.blaco@gmail.com</a>
  </p>
  ")

    )
  )
)
)
# ===================================================
# 5. Server logic
# ===================================================
# The server is the reactive engine of the application.
#
# Its main responsibilities are:
# - read user inputs
# - run the backend pipeline when requested
# - store the resulting objects
# - export them when requested
# - render messages, previews, and summary outputs
#
# Key design principle:
# The server should orchestrate user interaction, but it
# should not reproduce the business logic already handled
# by the backend scripts.

server <- function(input, output, session) {

  # -------------------------------------------------
  # 5.1 Reactive storage objects
  # -------------------------------------------------
  # reactiveVal() stores values that can change during
  # the session.
  #
  # pipeline_result:
  #   stores the result returned by run_pipeline()
  #
  # export_result:
  #   stores the result returned by export_pipeline_outputs()
  #
  # Why use reactiveVal instead of global variables?
  # Because Shiny sessions are reactive and user-specific.
  # Each user/session should manage its own state safely.

  pipeline_result <- reactiveVal(NULL)
  export_result <- reactiveVal(NULL)
  ml_navigation_data <- reactiveVal(NULL)

  history_data <- reactiveVal(NULL)
  recall_data <- reactiveVal(NULL)

  ml_filter_categories <- c(
    "None" = "",
    "Admin 1" = "ki_admin1",
    "Admin 2" = "ki_admin2",
    "Admin 3" = "ki_admin3",
    "Sector" = "__sector__"
  )

  # -------------------------------------------------
  # 5.2 Run pipeline when user clicks "Run pipeline"
  # -------------------------------------------------
  # observeEvent() listens for a button click.
  #
  # When the user clicks run_btn:
  # 1. check that required inputs exist
  # 2. read uploaded files
  # 3. optionally read dictionary
  # 4. clean optional text inputs
  # 5. call run_pipeline()
  # 6. store the result reactively
  # 7. reset previous export result
  # 8. notify the user of success or failure


  observeEvent(input$ml_file, {

    req(input$ml_file)

    if (input$app_mode == "navigation") {

      tryCatch({

        ML <- read_uploaded_file(input$ml_file$datapath)
        ML <- standardise_dataset(ML)

        ml_navigation_data(ML)

        pipeline_result(NULL)
        recall_data(NULL)

        showNotification(
          "KI DataBase loaded for navigation.",
          type = "message"
        )

      }, error = function(e) {
        showNotification(
          paste("Error loading KI DataBase:", e$message),
          type = "error",
          duration = NULL
        )
      })
    }
  })

  observeEvent(input$history_file, {

    req(input$history_file)

    tryCatch({

      history_df <- read_uploaded_file(input$history_file$datapath)
      history_df <- standardise_dataset(history_df)

      history_data(history_df)

      showNotification(
        "KI history file loaded.",
        type = "message"
      )

    }, error = function(e) {
      showNotification(
        paste("Error loading history file:", e$message),
        type = "error",
        duration = NULL
      )
    })
  })
    observeEvent(input$run_btn, {

    # -----------------------------------------------
    # Required UI inputs before running
    # -----------------------------------------------
    # req() stops execution quietly if an input is missing.
    #
    # These three inputs are always needed:
    # - KI DataBase file
    # - main input dataset
    # - data collection cycle
    req(input$app_mode == "update")
    req(input$ml_file)
    req(input$input_data_file)
    req(input$data_collection_cycle_choice)

     if (input$workflow == "unharmonised") {
      req(input$dictionary_file)
    }

    if (input$data_collection_cycle_choice == "other") {
      req(input$data_collection_cycle_other)
    }



    # -----------------------------------------------
    # Try to execute the full pipeline safely
    # -----------------------------------------------
    # tryCatch() prevents the app from crashing if the
    # pipeline throws an error.
    #
    # Instead of breaking the app, we catch the error and
    # show it to the user as a Shiny notification.

    tryCatch({

      # ---------------------------------------------
      # Read uploaded files
      # ---------------------------------------------
      # Shiny stores uploaded files temporarily and gives
      # access to the temporary file path through:
      # input$<fileInputId>$datapath

      ML <- read_uploaded_file(input$ml_file$datapath)
      input_data <- read_uploaded_file(input$input_data_file$datapath)


      # ---------------------------------------------
      # Read dictionary only if needed
      # ---------------------------------------------
      # For template workflow, dictionary stays NULL.
      # For unharmonised workflow, it is read from upload.

      dictionary <- NULL
      if (input$workflow == "unharmonised") {
        req(input$dictionary_file)
        dictionary <- read_uploaded_file(input$dictionary_file$datapath)
      }

      history_file_df <- NULL

      if (!is.null(input$history_file)) {
        history_file_df <- read_uploaded_file(input$history_file$datapath)
      }


      # ---------------------------------------------
      # Run pipeline
      # ---------------------------------------------
      # The backend pipeline handles:
      # - validation
      # - harmonisation if needed
      # - ML updating
      # - building operational outputs

      data_collection_cycle <- if (input$data_collection_cycle_choice == "other") {
        req(input$data_collection_cycle_other)
        trimws(input$data_collection_cycle_other)
      } else {
        input$data_collection_cycle_choice
      }

       result <- run_pipeline(
        ML = ML,
        input_data = input_data,
        workflow = input$workflow,
        dictionary = dictionary,
        data_collection_cycle = data_collection_cycle,
        history_data = history_file_df
        )


      # ---------------------------------------------
      # Store results reactively
      # ---------------------------------------------
      # Once the pipeline completes successfully, save the
      # result object so other reactive outputs can use it.

      pipeline_result(result)

       history_data(result$ki_history)
       recall_data(result$recall_list)


      # ---------------------------------------------
      # Notify user
      # ---------------------------------------------

      showNotification(
        "Pipeline completed successfully.",
        type = "message"
      )

    }, error = function(e) {

      # ---------------------------------------------
      # Error handling
      # ---------------------------------------------
      # Any error raised during reading or pipeline
      # execution is shown as a persistent notification.
      #
      # duration = NULL means the notification stays
      # visible until dismissed.

      showNotification(
        paste("Error:", e$message),
        type = "error",
        duration = NULL
      )
    })
  })


    current_ml <- reactive({

      if (input$app_mode == "navigation") {
        req(ml_navigation_data())
        return(ml_navigation_data())
      }

      req(pipeline_result())
      pipeline_result()$ML
    })


  # -------------------------------------------------
  # 5.4 Render pipeline and export messages
  # -------------------------------------------------
  # This output shows:
  # - all pipeline messages
  # - and, if available, export messages as well
  #
  # The messages are concatenated into one text block
  # for easy reading in the Messages tab.

    output$messages_out <- renderText({

      if (input$app_mode == "navigation") {
        req(ml_navigation_data())
        return("KI DataBase loaded in navigation mode. No update pipeline was run.")
      }

      req(pipeline_result())

      msgs <- pipeline_result()$messages

      if (!is.null(export_result())) {
        msgs <- c(msgs, export_result()$messages)
      }

      paste(msgs, collapse = "\n")
    })

    output$warnings_out <- renderText({

      if (input$app_mode == "navigation") {
        return("No warnings.")
      }

      req(pipeline_result())

      warns <- pipeline_result()$warnings

      if (length(warns) == 0) {
        return("No warnings.")
      }

      paste(warns, collapse = "\n")
    })


  # -------------------------------------------------
  # 5.6 Render KI DataBase preview
  # -------------------------------------------------
  # This displays the updated KI DataBase returned by the
  # pipeline as an interactive DT table.
  #
  # scrollX = TRUE is useful because the KI DataBase may have
  # many columns and otherwise overflow horizontally.

  output$ml_preview <- renderDT({

    datatable(
      filtered_ml(),
      extensions = c("FixedColumns"),
      options = list(
        pageLength = 20,
        scrollX = TRUE,
        scrollCollapse = TRUE,
        autoWidth = TRUE,
        fixedColumns = list(leftColumns = 2)
      ),
      class = "display nowrap",
      callback = JS(
        "
      table.on('draw.dt', function() {
        var container = $(table.table().container());
        var scrollBody = container.find('.dataTables_scrollBody');

        // Remove existing top scrollbar if already present
        container.find('.dt-top-scroll').remove();

        // Create top scrollbar container
        var topScroll = $('<div class=\"dt-top-scroll\"><div></div></div>');
        topScroll.insertBefore(container.find('.dataTables_scroll'));

        // Match inner width to the full scrollable table width
        topScroll.find('div').width(scrollBody.get(0).scrollWidth);

        // Sync top scrollbar -> table body
        topScroll.on('scroll', function() {
          scrollBody.scrollLeft($(this).scrollLeft());
        });

        // Sync table body -> top scrollbar
        scrollBody.on('scroll', function() {
          topScroll.scrollLeft($(this).scrollLeft());
        });
      });
      "
      )
    )

  })


  # -------------------------------------------------
  # 5.7 Render recall list preview
  # -------------------------------------------------
  # This displays the recall list as an interactive table.
  #
  # If the recall list is empty, DT will still render an empty
  # table structure, which is acceptable for version 1.

  output$recall_preview <- renderDT({

    req(pipeline_result())

    recall_df <- pipeline_result()$recall_list

    datatable(
      recall_df,
      options = list(
        pageLength = 10,
        scrollX = TRUE
      )
    )
  })


  # -------------------------------------------------
  # 5.8 Render summary table
  # -------------------------------------------------
  # This table provides a quick overview of the main pipeline
  # outcomes:
  # - size of updated ML
  # - number of KI records added
  # - number of KI records updated
  # - recall list size
  # - number of sector tables created
  #
  # This is useful as a compact operational dashboard.

  output$summary_table <- renderTable({

    if (input$app_mode == "navigation") {
      req(ml_navigation_data())

      return(
        data.frame(
          Metric = c("Rows in imported KI DataBase"),
          Value = c(nrow(ml_navigation_data()))
        )
      )
    }

    req(pipeline_result())

    result <- pipeline_result()

    data.frame(
      Metric = c(
        "Rows in updated KI DataBase",
        "KIs added",
        "KIs updated",
        "Rows in recall list",
        "Sector tables created"
      ),
      Value = c(
        nrow(result$ML),
        nrow(result$ki_added),
        nrow(result$ki_updated),
        nrow(result$recall_list),
        length(result$sector_list)
      )
    )
  })


  filtered_ml <- reactive({

    req(current_ml())

    df <- current_ml()

    # Apply filter 1
    df <- apply_ml_filter(
      df = df,
      filter_col = input$ml_filter_category_1,
      filter_value = input$ml_filter_value_1
    )

    # Apply filter 2
    df <- apply_ml_filter(
      df = df,
      filter_col = input$ml_filter_category_2,
      filter_value = input$ml_filter_value_2
    )

    df%>%
      dplyr::select(dplyr::starts_with("ki_"))
  })

  output$download_filtered_ml <- downloadHandler(

    filename = function() {
      paste0("ML_filt_field", Sys.Date(), ".csv")

    },

    content = function(file) {
      readr::write_excel_csv(
        filtered_ml(),
        file,
        na = ""
      )
    }
  )

  observeEvent(input$clear_filter, {

    updateSelectInput(
      session = session,
      inputId = "ml_filter_category_1",
      selected = ""
    )

    updateSelectInput(
      session = session,
      inputId = "ml_filter_category_2",
      selected = ""
    )
  })

  build_filter_value_ui <- function(filter_col, df, input_id) {

    # If no category selected, return NULL (no UI shown)
    if (is.null(filter_col) || filter_col == "") {
      return(NULL)
    }

    # Smart sector filter
    if (filter_col == "__sector__") {

      if (!"ki_sector_info" %in% names(df)) {
        return(NULL)
      }

      sector_choices <- app_sectors[
        sapply(app_sectors, function(sector) {
          any(
            stringr::str_detect(
              string = dplyr::coalesce(df$ki_sector_info, ""),
              pattern = stringr::regex(
                paste0("\\b", sector, "\\b"),
                ignore_case = TRUE
              )
            )
          )
        })
      ]

      return(
        selectInput(
          inputId = input_id,
          label = "Sector(s)",
          choices = sector_choices,
          selected = character(0),
          multiple = TRUE
        )
      )
    }

    # Standard exact-match filter
    if (!filter_col %in% names(df)) {
      return(NULL)
    }

    choices <- sort(unique(df[[filter_col]]))
    choices <- choices[!is.na(choices) & choices != ""]

    selectInput(
      inputId = input_id,
      label = "Value(s)",
      choices = choices,
      selected = character(0),
      multiple = TRUE
    )
  }

  output$ml_filter_value_ui_1 <- renderUI({

    req(current_ml())

    df <- current_ml()

    build_filter_value_ui(
      filter_col = input$ml_filter_category_1,
      df = df,
      input_id = "ml_filter_value_1"
    )
  })

  output$ml_filter_value_ui_2 <- renderUI({

    req(current_ml())

    df <- current_ml()

    build_filter_value_ui(
      filter_col = input$ml_filter_category_2,
      df = df,
      input_id = "ml_filter_value_2"
    )
  })

  apply_ml_filter <- function(df, filter_col, filter_value) {

    # If no category or no value selected, return data unchanged
    if (
      is.null(filter_col) || filter_col == "" ||
      is.null(filter_value) || length(filter_value) == 0
    ) {
      return(df)
    }

    # Smart sector filter
    if (filter_col == "__sector__") {

      if (!"ki_sector_info" %in% names(df)) {
        return(df)
      }

      return(
        df %>%
          filter(
            Reduce(
              `|`,
              lapply(filter_value, function(sector) {
                stringr::str_detect(
                  string = dplyr::coalesce(ki_sector_info, ""),
                  pattern = stringr::regex(
                    paste0("\\b", sector, "\\b"),
                    ignore_case = TRUE
                  )
                )
              })
            )
          )
      )
    }

    # Standard exact-match filter
    if (!filter_col %in% names(df)) {
      return(df)
    }

    df %>%
      filter(.data[[filter_col]] %in% filter_value)
  }
  output$ml_filter_category_ui_2 <- renderUI({

    selected_in_1 <- input$ml_filter_category_1

    choices_2 <- ml_filter_categories

    # Remove the category already selected in filter 1,
    # unless it is empty ("None")
    if (!is.null(selected_in_1) && selected_in_1 != "") {
      choices_2 <- choices_2[choices_2 != selected_in_1]
    }

    selectInput(
      inputId = "ml_filter_category_2",
      label = "Filter by additional category",
      choices = choices_2,
      selected = if (!is.null(input$ml_filter_category_2) &&
                     input$ml_filter_category_2 %in% choices_2) {
        input$ml_filter_category_2
      } else {
        ""
      }
    )
  })
  output$ml_row_count <- renderText({

    req(current_ml())

    n <- nrow(filtered_ml())

    paste0(n, " Kis")
  })

  output$download_full_ml <- downloadHandler(

    filename = function() {
      paste0(today(),"_KI_db_full.csv")
    },

    content = function(file) {

      req(current_ml())

      readr::write_excel_csv(
        current_ml(),
        file,
        na = ""
      )

    }
  )

  chart_filter_category <- reactive({

    # If filter 2 category is selected, use it for the chart
    if (!is.null(input$ml_filter_category_2) && input$ml_filter_category_2 != "") {
      return(input$ml_filter_category_2)
    }

    # Otherwise use filter 1 category
    if (!is.null(input$ml_filter_category_1) && input$ml_filter_category_1 != "") {
      return(input$ml_filter_category_1)
    }

    # If no category selected at all, return NULL
    return(NULL)
  })

  count_chart_values <- function(df, category) {

    # ---------------------------------------------
    # Sector counting
    # ---------------------------------------------
    # Sector is stored as text inside ki_sector_info and may contain
    # multiple sectors per row, so it needs special handling.

    if (category == "__sector__") {

      if (!"ki_sector_info" %in% names(df)) {
        return(data.frame(label = character(), n = numeric()))
      }

      sector_counts <- data.frame(
        label = app_sectors,
        n = sapply(app_sectors, function(sector) {
          sum(
            stringr::str_detect(
              string = dplyr::coalesce(df$ki_sector_info, ""),
              pattern = stringr::regex(
                paste0("\\b", sector, "\\b"),
                ignore_case = TRUE
              )
            ),
            na.rm = TRUE
          )
        }),
        stringsAsFactors = FALSE
      )

      return(
        sector_counts %>%
          filter(n > 0)
      )
    }


    # ---------------------------------------------
    # Standard exact counting
    # ---------------------------------------------
    # For Admin 1, Admin 2, Admin 3, etc.

    if (!category %in% names(df)) {
      return(data.frame(label = character(), n = numeric()))
    }

    df %>%
      filter(!is.na(.data[[category]]), .data[[category]] != "") %>%
      count(.data[[category]], sort = TRUE, name = "n") %>%
      rename(label = .data[[category]])
  }

  output$dynamic_filter_plot <- renderPlot({

    req(filtered_ml())

    current_category <- chart_filter_category()

    validate(
      need(!is.null(current_category), "Select at least one filter category to display the chart.")
    )

    chart_df <- count_chart_values(filtered_ml(), current_category)

    validate(
      need(nrow(chart_df) > 0, "No chart data available for the current filter selection.")
    )

    # Human-readable label for the title
    category_label <- dplyr::case_when(
      current_category == "ki_admin1" ~ "Admin 1",
      current_category == "ki_admin2" ~ "Admin 2",
      current_category == "ki_admin3" ~ "Admin 3",
      current_category == "__sector__" ~ "Sector",
      TRUE ~ current_category
    )

    ggplot(chart_df, aes(x = reorder(label, n), y = n)) +
      geom_col() +
      coord_flip() +
      labs(
        x = category_label,
        y = "Number of KIs"
      ) +
      theme_minimal()
  })


  get_filter_label <- function(var) {

    dplyr::case_when(
      var == "ki_admin1" ~ "Admin 1",
      var == "ki_admin2" ~ "Admin 2",
      var == "ki_admin3" ~ "Admin 3",
      var == "__sector__" ~ "Sector",
      TRUE ~ var
    )
  }
  dynamic_title_text <- reactive({
    req(filtered_ml())

    chart_cat <- chart_filter_category()

    validate(
      need(!is.null(chart_cat), "")
    )

    chart_label <- get_filter_label(chart_cat)

    f1_val <- input$ml_filter_value_1
    f2_val <- input$ml_filter_value_2

    if (!is.null(input$ml_filter_category_1) &&
        input$ml_filter_category_1 != "" &&
        (is.null(input$ml_filter_category_2) || input$ml_filter_category_2 == "")) {

      if (is.null(f1_val) || length(f1_val) == 0) {
        return(paste("Number of KIs by", chart_label))
      } else {
        return(
          paste(
            "Number of KIs in",
            paste(f1_val, collapse = ", "),
            "by",
            chart_label
          )
        )
      }
    }

    if (!is.null(input$ml_filter_category_2) &&
        input$ml_filter_category_2 != "") {

      if (is.null(f2_val) || length(f2_val) == 0) {
        if (is.null(f1_val) || length(f1_val) == 0) {
          return(paste("Number of KIs by", chart_label))
        } else {
          return(
            paste(
              "Number of KIs in",
              paste(f1_val, collapse = ", "),
              "by",
              chart_label
            )
          )
        }
      } else {
        return(
          paste(
            "Number of KIs in",
            paste(f1_val, collapse = ", "),
            "for",
            paste(f2_val, collapse = ", ")
          )
        )
      }
    }
  })

  output$dynamic_plot_title <- renderText({
    dynamic_title_text()
  })

  output$dynamic_summary_title <- renderText({
    dynamic_title_text()
  })

  output$dynamic_summary_table <- renderTable({

    req(filtered_ml())

    current_category <- chart_filter_category()

    validate(
      need(!is.null(current_category), "Select at least one filter category to display the summary.")
    )

    summary_df <- count_chart_values(filtered_ml(), current_category)

    validate(
      need(nrow(summary_df) > 0, "No summary data available for the current filter selection.")
    )

    category_label <- get_filter_label(current_category)

    summary_df %>%
      rename(
        Category = label,
        Count = n
      ) %>%
      arrange(desc(Count))
  })
  output$recall_row_count <- renderText({

    req(pipeline_result())

    recall_df <- pipeline_result()$recall_list

    if (is.null(recall_df)) {
      return("Recall list not generated.")
    }

    n <- nrow(recall_df)

    paste0("Rows in recall list: ", format(n, big.mark = ","))
  })

  output$recall_full_table <- renderDT({

    validate(
      need(!is.null(recall_data()), "Recontact list is only available if Data Collection Cycle dataset was inputted"),
      need(nrow(recall_data()) > 0, "No KI records require recall, or KI Kobo Template was not used")
    )

    datatable(
      recall_data(),
      options = list(pageLength = 10, scrollX = TRUE),
      class = "display nowrap"
    )
  })

  output$download_recall_list <- downloadHandler(

    filename = function() {

      paste0(
        "recall_list_",
        input$data_collection_cycle,
        "_",
        format(Sys.Date(), "%Y%m%d"),
        ".csv"
      )

    },

    content = function(file) {

      req(pipeline_result())

      recall_df <- pipeline_result()$recall_list

      if (is.null(recall_df) || nrow(recall_df) == 0) {
        stop("No recall list is available for download.")
      }

      readr::write_excel_csv(
        recall_df,
        file,
        na = ""
      )
    }
  )
  output$ki_history_row_count <- renderText({

    req(history_data())

    history_df <- history_data()

    if (is.null(history_df)) {
      return("KI history not generated.")
    }

    paste0("Rows in KI history: ", format(nrow(history_df), big.mark = ","))
  })

  output$ki_history_id_ui <- renderUI({

    req(history_data())

    history_df <- history_data()

    validate(
      need(!is.null(history_df), "KI history has not been generated yet."),
      need("ki_id" %in% names(history_df), "KI history does not contain a ki_id column."),
      need(nrow(history_df) > 0, "KI history is empty.")
    )

     ki_choices <- sort(unique(history_df$ki_id))
    ki_choices <- ki_choices[!is.na(ki_choices) & ki_choices != ""]

    selectInput(
      inputId = "selected_ki_history_id",
      label = "Select KI ID",
      choices = ki_choices,
      selected = if (length(ki_choices) > 0) ki_choices[1] else NULL
    )
  })

  selected_ki_history <- reactive({

    req(input$selected_ki_history_id)

    req(history_data())

    history_df <- history_data()

    validate(
      need(!is.null(history_df), "KI history has not been loaded yet."),
      need("ki_id" %in% names(history_df), "KI history does not contain a ki_id column.")
    )

    history_df %>%
      filter(ki_id == input$selected_ki_history_id)
  })
  output$ki_history_selected_table <- renderDT({

    req(selected_ki_history())

    history_subset <- selected_ki_history()

    validate(
      need(nrow(history_subset) > 0, "No history records found for the selected KI.")
    )

    cols_blue <- c(
      "header_or_value",
      grep("^column_", names(history_subset), value = TRUE)
    )
    datatable(
      history_subset,
      rownames = FALSE,
      extensions = "FixedColumns",
      options = list(
        pageLength = 10,
        scrollX = TRUE,
        fixedColumns = list(leftColumns = 1)
      )
    ) %>%
      formatStyle(
        cols_blue,
        backgroundColor = "#90D5FF"
      )
  })

  output$download_selected_ki_history <- downloadHandler(

    filename = function() {

      req(input$selected_ki_history_id)

      paste0(
        "ki_history_",
        input$selected_ki_history_id,
        "_",
        format(Sys.Date(), "%Y%m%d"),
        ".csv"
      )
    },

    content = function(file) {

      req(selected_ki_history())
      req(input$selected_ki_history_id)

      history_subset <- selected_ki_history()

      if (is.null(history_subset) || nrow(history_subset) == 0) {
        stop("No KI history is available for the selected KI.")
      }

      readr::write_excel_csv(
        history_subset,
        file,
        na = ""
      )
    }
  )


  output$download_full_ki_history <- downloadHandler(

    filename = function() {
      paste0(
        "ki_history_full_",
        format(Sys.Date(), "%Y%m%d"),
        ".csv"
      )
    },

    content = function(file) {

      req(history_data())

      history_df <- history_data()

      if (is.null(history_df) || nrow(history_df) == 0) {
        stop("No KI history is available for download.")
      }

      readr::write_excel_csv(
        history_df,
        file,
        na = ""
      )
    }
  )

  sector_variables_df <- reactive({

    req(current_ml())

    df <- current_ml()

    # Identify variables starting with one of the known sector prefixes
    sector_vars <- names(df)[
      grepl(
        paste0("^(", paste(app_sectors, collapse = "|"), ")"),
        names(df)
      )
    ]

    validate(
      need(length(sector_vars) > 0, "No sector-specific variables found in the KI DataBase.")
    )

    data.frame(
      Variable = sector_vars,
      stringsAsFactors = FALSE
    ) %>%
      mutate(
        Sector = sub("_.*", "", Variable)
      ) %>%
      arrange(Sector, Variable) %>%
      group_by(Sector) %>%
      summarise(
        Variables = paste(Variable, collapse = ", "),
        .groups = "drop"
      )
  })

  output$sector_variable_table <- renderTable({

    vars_df <- sector_variables_df()

    validate(
      need(nrow(vars_df) > 0, "No sector-specific variables are available.")
    )

    vars_df
  })



  output$download_sector_workbook <- downloadHandler(

    filename = function() {
      paste0(
        "KI_by_sector_",
        format(Sys.Date(), "%Y%m%d"),
        ".xlsx"
      )
    },

    content = function(file) {

      req(current_ml())

      df <- current_ml()
      sector_list<-  build_sector_outputs_from_ml(df)


      if (is.null(sector_list) || length(sector_list) == 0) {
        stop("No sector workbook is available for download.")
      }

      writexl::write_xlsx(
        x = sector_list,
        path = file
      )
    }
  )

  output$download_ml_ki_only <- downloadHandler(

    filename = function() {
      paste0("ML_full_field", Sys.Date(), ".csv")
    },

    content = function(file) {

      req(current_ml())
      readr::write_excel_csv(
        current_ml()%>%
          dplyr::select(dplyr::starts_with("ki_")),
        file,
        na = ""
      )

    }
  )
  # ---------------------------------------------------
  # Download Kobo template
  # ---------------------------------------------------

  output$download_kobo_template <- downloadHandler(

    filename = function() {
      "KI_outreach_template_tool.xlsx"
    },

    content = function(file) {
      file.copy(
        from = "www/KI_outreach_template_tool.xlsx",
        to = file
      )
    }
  )

  output$download_empty_ml <- downloadHandler(
    filename = function() {
      "empty_KI_db.csv"
    },
    content = function(file) {
      file.copy("www/empty_KI_db.csv", file)
    }
  )

  output$download_dictionary_blank <- downloadHandler(
    filename = function() {
      "column_dictionary.xlsx"
    },
    content = function(file) {
      file.copy("www/column_dictionary.xlsx", file)
    }
  )

  output$download_dictionary_referral <- downloadHandler(
    filename = function() {
      "column_dictionary_referral.xlsx"
    },
    content = function(file) {
      file.copy("www/column_dictionary_referral.xlsx", file)
    }
  )

  # ---------------------------------------------------
  # Test datasets download
  # ---------------------------------------------------

  output$download_test_template <- downloadHandler(
    filename = function() {
      "test_dataset_1.csv"
    },
    content = function(file) {
      file.copy("www/test_dataset_1.csv", file)
    }
  )

  output$download_test_unharmonised <- downloadHandler(
    filename = function() {
      "test_dataset_2.csv"
    },
    content = function(file) {
      file.copy("www/test_dataset_2.csv", file)
    }


  )
  }



# ===================================================
# 6. Run the application
# ===================================================
# This launches the Shiny app using the UI and server
# objects defined above.

shinyApp(ui = ui, server = server)

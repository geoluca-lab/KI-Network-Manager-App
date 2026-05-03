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
library(leaflet)
library(leaflet.extras)
library(leaflet.extras2)
library(zip)
library(R.utils)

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
source("01_src/prepare_map_data.R")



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

# ===================================================
# 3. Helper functions to read uploaded files
# ===================================================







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
      "Key Informant Network Manager App",
      style = "color:#EE5859; font-size:24px; font-weight:bold; letter-spacing:0.5px;"
    )
  ),

  header = tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "styles.css"),
    tags$link(rel = "icon", href = "network_icon.png")
  ),

  # RIGHT LOGO
  tags$div(
    class = "navbar-right-logo",
    img(src = "network_icon.png", height = "30px")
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
          column(width = 1),

          column(
            width = 8,
            div(
              id = "home_input_box",
              class = "home-box",

              h2("KI Network Manager App", class = "home-title"),
              p(
                class = "home-subtitle",
                "Create, consolidate and explore your KI Database through a single workflow."
              ),

              h4(
                "New to all of this? ",
                actionLink("go_to_about", "No worries, click here")
              ),

              hr(),

              h4("Select Action and Upload Files"),

              radioButtons(
                inputId = "user_type",
                label = "Select user type",
                choices = c(
                  "Explorer" = "explorer",
                  "Manager (sensitive data)" = "manager"
                ),
                selected = "explorer",
                inline = TRUE
              ),

              conditionalPanel(
                condition = "input.user_type == 'manager'",
                textInput(
                  inputId = "decrypt_key",
                  label = "Enter decryption key",
                  placeholder = "Leave empty if no decryption is needed"
                )
              ),

              div(
                class = "filter-panel-secondary",



                fileInput(
                  inputId = "ml_file_select",
                  label = tagList(
                    "Select the standardised KI DataBase ",
                    tags$span(
                      icon("circle-info"),
                      style = "color:#005A9C; cursor:pointer;",
                      `data-toggle` = "tooltip",
                      title = "This refers to the KI Database that has already been standardised and consolidated. If you do not have it yet, you can use the empty version available in the 'Starting Package'"
                    )
                  ),
                  accept = c(".csv", ".xlsx", ".xls"),
                  buttonLabel = "Select file",
                  placeholder = "No file selected"
                ),
                p("and Import it to the app"),

                actionButton(
                  inputId = "import_ml_file",
                  label = "Import KI DataBase to app",
                  class = "btn-primary"
                )
              ),
              br(),
              radioButtons(
                inputId = "history_available",
                label =
                  "Do you have an existing KI engagement history file? "
                ,

                choices = c("No" = "no", "Yes" = "yes"),
                selected = "no"
              ),

              conditionalPanel(
                condition = "input.history_available == 'yes'",
                div(
                  class = "filter-panel-secondary",

                  fileInput(
                    inputId = "history_file_select",
                    label = "Select your last KI engagement history file",
                    accept = c(".csv", ".xlsx", ".xls"),
                    buttonLabel = "Select file",
                    placeholder = "No file selected"
                  ),

                  p("and Import it to the app"),
                  actionButton(
                    inputId = "import_history_file",
                    label = "Import KI Engagement History to app",
                    class = "btn-primary"
                  )
                )
              ),
              br(),
              radioButtons(
                inputId = "app_mode",

                label = tagList(
                  "What is your desired action?",
                  tags$span(
                    icon("circle-info"),
                    style = "color:#005A9C; cursor:pointer;",
                    `data-toggle` = "tooltip",
                    title = "Choose 'Update KI Database' to update information for existing Key Informants (KIs) or to add new KIs to the database"
                  )
                ),
                choices = c(
                  "Explore KI DataBase" = "navigation",
                  "Update KI DataBase" = "update"
                )
              ),

              hr(),

              conditionalPanel(
                condition = "input.app_mode == 'update'",

                fileInput(
                  inputId = "input_data_file",
                  label = tagList(
                    "Upload a dataset to update or integrate into the KI DataBase ",
                    tags$span(
                      icon("circle-info"),
                      style = "color:#005A9C; cursor:pointer;",
                      `data-toggle` = "tooltip",
                      title = "Upload a dataset containing Key Informant (KI) information. This can be a new data collection dataset or an existing KI list that needs to be standardised and added to the KI Database."
                    )
                  ),
                  accept = c(".csv", ".xlsx", ".xls")
                ),

                radioButtons(
                  inputId = "workflow",
                  label = "Are your dataset column names already standardised according to the KIDB format?",
                  choices = c(
                    "Yes – my dataset comes from the KI Kobo questionnaire template (already standardised)" = "template",
                    "No – my dataset columns need to be harmonised to match the KIDB standard" = "unharmonised"
                  ),
                  selected = "template"
                ),

                conditionalPanel(
                  condition = "input.workflow == 'unharmonised'",
                  fileInput(
                    inputId = "dictionary_file",
                    label = tagList(
                      "Upload the dictionary needed for column harmonisation ",
                      tags$span(
                        icon("circle-info"),
                        style = "color:#005A9C; cursor:pointer;",
                        `data-toggle` = "tooltip",
                        title = "Be sure to use the dictionary template you can download in the About page"
                      )
                    ),
                    accept = c(".csv", ".xlsx", ".xls")
                  )
                ),

                radioButtons(
                  inputId = "data_collection_cycle_choice",
                  label = tagList(
                    "Enter a name for the dataset you have uploaded ",
                    tags$span(
                      icon("circle-info"),
                      style = "color:#005A9C; cursor:pointer;",
                      `data-toggle` = "tooltip",
                      title = "Select 'KI through referral' when the information was provided by someone other than the key informant themselves."
                    )
                  ),
                  choices = c(
                    "KI outreach" = "ki_inclusion",
                    "Referral" = "referred",
                    "Other" = "other"
                  ),
                  inline = TRUE
                ),

                conditionalPanel(
                  condition = "input.data_collection_cycle_choice == 'other'",
                  textInput(
                    inputId = "data_collection_cycle_other",
                    label = tagList(
                      "Specify other data collection cycle ",
                      tags$span(
                        icon("circle-info"),
                        style = "color:#005A9C; cursor:pointer;",
                        `data-toggle` = "tooltip",
                        title = "This name will be used to label the KI Engagement History, so please choose a clear and consistent name."
                      )
                    ),


                    placeholder = "e.g. NRC_list, WASH_03_25, MIS"
                  )
                ),

                actionButton(
                  inputId = "run_btn",
                  label = "Run update/integration",
                  class = "btn-primary"
                )
              ),

              hr(),


              actionButton(
                inputId = "toggle_messages",
                label = "View process messages",
                class = "btn-info"
              )
            )
          ),

          column(width = 1)
        )
      )
    )
  ),
  tabPanel(
    "About",

    fluidPage(
      fluidRow(
        div(
          class = "doc-section",

          div(
            class = "doc-section-header",

            h3("Starting Package")
          ),


          fluidRow(
            column(
              width = 9,            br(),

              h3(
                "If this is your first time using the KI Network Manager app, download the starting package and follow the instructions:"
              ), br(),

              h4("- Use the empty_KI_db.xlsx file as your starting KI Database to begin populating your network."),

              h4("- Use the dictionary to map variables from external datasets to the standard KI Database structure. A template is included in the download folder. Additional guidance is available within the template and in the FAQ section."),

              h4("- Use the test datasets and sample dictionaries provided in the starting package to test the workflow and ensure you are comfortable with the process.")
            ),

            column(
              width = 3,
              div(
                class = "download-card",
                div(class = "download-card-title", "Starting Package"),
                p("Download this package to set up and organise your workflow. It includes templates, test data, and supporting resources. Store it in a secure location."),
                div(
                  downloadButton(
                    outputId = "download_starting_package",
                    label = "Download starting package",
                    class = "btn-primary"
                  )
                )
              )
            )
          )          ),

        column(
          width = 12,
          h1("About this application"),

          h4(HTML(
            "This app is designed to support the <b>management of Key Informant (KI) Networks</b> through the following main operations:"
          )),

          fluidRow(
            column(
              width = 4,
              div(
                class = "about-box",
                div(
                  class = "about-box-header",
                  icon("database", class = "about-icon"),
                  h4("Data consolidation")
                ),
                p("Provide an intuitive process to consolidate KI information that is currently fragmented across multiple data sources into a single, centralised database.")
              )
            ),
            column(
              width = 4,
              div(
                class = "about-box",
                div(
                  class = "about-box-header",
                  icon("sync", class = "about-icon"),
                  h4("Database maintenance")
                ),
                p("Establish a sustainable workflow to maintain, update, and continuously improve the database over time.")
              )
            ),
            column(
              width = 4,
              div(
                class = "about-box",
                div(
                  class = "about-box-header",
                  icon("shield-halved", class = "about-icon"),
                  h4("Data protection")
                ),
                p("Protect sensitive information through password-protected files, data obfuscation, and controlled access based on user roles.")
              )
            )
          ),
          fluidRow(
            column(
              width = 4,
              div(
                class = "about-box",
                div(
                  class = "about-box-header",
                  icon("chart-bar", class = "about-icon"),
                  h4("Data exploration and visualisation")
                ),
                p("Enable interactive exploration and visualisation of the KI database to support operational decision-making.")
              )
            ),
            column(
              width = 4,
              div(
                class = "about-box",
                div(
                  class = "about-box-header",
                  icon("map", class = "about-icon"),
                  h4("Mapping")
                ),
                p("Facilitate the understanding of the spatial distribution of KI networks and its integration with other geospatial indicators.")
              )
            ),
            column(
              width = 4,
              div(
                class = "about-box",
                div(
                  class = "about-box-header",
                  icon("list-check", class = "about-icon"),
                  h4("Standardised processes")
                ),
                p("Promote the use of standardised templates and best practices for consistent and efficient KI data collection.")
              )
            )
          )

        ),
        column(
          width = 12,
          h1("Frequently-Asked Questions"),


          tags$iframe(
            src = "Documentation.pdf",
            width = "100%",
            height = "600px",
            style = "border: none;"
          ))

      )
    )
  ),


  # -------------------------------------------------
  # PAGE 2 — KI DataBase PREVIEW
  # -------------------------------------------------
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
              strong("KI Engagement History: "),
              "Stores the full Engagement History of contacts with each Key Informant. This is useful for tracking responses over time and supporting a more in-depth evaluation of each KI."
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


            h4("Important: Please protect and download and save the updated resources below."),

            numericInput(
              inputId = "full_ml_obfuscation_key",
              label = "Crypto-key (1–999)",
              value = NA,
              min = 1,
              max = 999,
              step = 1
            ),
            helpText(
              "If a crypto-key is provided, sensitive fields (names, phone numbers, notes, qualitative fields) will be encrypted."
            ),

            passwordInput(
              inputId = "full_ml_zip_password",
              label = "Password for protected download"
            ),

            p("Download the Updated KI Network Database and Updated KI Engagement History:"),


            downloadButton(
              "download_full_ml",
              "Download Updated KI Network Database",
              class = "btn-ki"
            ),
            br(),
            br(),


            downloadButton(
              outputId = "download_full_ki_history",
              label = "Download KI Engagement History",
              class = "btn-ki"
            ),
            hr()

          ))),

      tabsetPanel(

        # -------------------------------------------------
        # Internal tabs for operational outputs
        # -------------------------------------------------

        tabPanel(
          "KI Engagement History",

          br(),

          h4("KI Engagement History"),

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
          p(" Columns from select-multiple questions (with . or /) are excluded from the Engagement History to improve readability and performance."
          ),


          # -------------------------------------------------
          # Section 2: Filtered KI history
          # -------------------------------------------------
          div(
            class = "filter-panel-secondary",

            div(class = "filter-title", "Filtered KI Engagement History"),

            p(
              "Select one KI ID to review and download that KI's Engagement History records only."
            ),

            uiOutput("ki_history_id_ui"),




            br(),

            DTOutput("ki_history_selected_table"),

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
          ),
          passwordInput(
            "sector_workbook_psw",
            "Password for protected download"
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
          ),          passwordInput(
            "recall_list_psw",
            "Password for protected download"
          ),


          br(), br(),

          DTOutput("recall_full_table")
        )

      )
    )
  ),tabPanel(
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
            actionButton("clear_filter", "Clear filters"),         textOutput("ml_row_count")

          )
          ,          column(
            width = 3,
            br(),
            downloadButton("download_filtered_ml", "Download filtered - field")
          )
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
            checkboxInput(
              inputId = "exclude_no_consent",
              label = "Exclude KIs with consent = no",
              value = TRUE
            )

          ),
         column(
            passwordInput(
              "ML_filt_field_psw",
              "Password for protected download"
            ),
            width = 3,
             p("OR"),
                     conditionalPanel(
           condition = "input.user_type == 'manager'",

           actionButton(
             inputId = "open_kobo_modal",
             label = "Upload to Kobo as Media file",
             class = "btn-primary"
           )
         )
)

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
    "Map",
    div(
      style = "position: relative; width: 100%; height: 85vh;",

      leafletOutput("ki_map", width = "100%", height = "100%"),

      absolutePanel(
        id = "map_controls",
        class = "floating-map-panel",
        top = 15, left = 60, width = 340,
        draggable = TRUE,
        fixed = FALSE,

        h4("Map settings", style = "margin-top: 0;"),
        br(),
        uiOutput("gps_column_ui"),
        p("Please enter the Country/Territory of interest. This step is optional, but it helps validate the coordinates in the KI Database."),

        selectInput(
          inputId = "country_name",
          label = "Select Country / territory",
          choices = c(" --- " = "", country_list),
          selected = NULL
        ),

        checkboxGroupInput(
          inputId = "admin_layers_selected",
          label = "Load Admin layers",
          choices = c(
            "Admin 1" = "Admin1",
            "Admin 2" = "Admin2",
            "Admin 3" = "Admin3",
            "Admin 4" = "Admin4"
          ),
          selected = character(0)
        ),

        checkboxInput(
          inputId = "use_filtered_ml",
          label = "Tick here to use the filtered KI Database based on the filters selected in the 'KI DB Navigation' tab.",
          value = FALSE
        ),

        actionButton("run_map", "Produce map", class = "btn-primary"),
        br(), br(),
        actionButton(
          inputId = "toggle_messages_map",
          label = "Show process messages",
          class = "btn-info"
        ),
        br(),br(),
        h4("Download here the layers as Shapefiles"),

        passwordInput(
          inputId = "map_zip_password",
          label = "Password for protected shapefile download"
        ),
        downloadButton(
          outputId = "download_ki_points_shp",
          label = "KI points"
        )


      )
    )
  ),
  tabPanel(
    "Additional Resources",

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
        width = 6,
        h1("Documentation"),

        p("The following documents are available to support the implementation of KI data collection:"),

        HTML("
  <ul>
    <li><a href='https://alnap.org/documents/7391/conducting-key-informant-interviews-kumar.pdf' target='_blank'>CONDUCTING KEY INFORMANT INTERVIEWS IN DEVELOPING CONTRIES, A.I.D.</a></li>
    <li><a href='//https://reliefweb.int/report/south-sudan/area-knowledge-aok-method-humanitarian-situation-monitoring-multi-country-validation-study-key-informant-based-aok-method-summary-report-september-2023' target='_blank'>
The Area of Knowledge (AoK) method for Humanitarian Situation Monitoring</a></li>
    <li><a href='//https://dtm.iom.int/sites/g/files/tmzbdl1461/files/tools/Key%20Informants_Observation_ACAPS_Overview.docx' target='_blank'> Key Informants Observation: ACAPS Overview</a></li>
  </ul>
  ")),
      column(
        width = 6,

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
  ml_imported_data <- reactiveVal(NULL)
  history_imported_data <- reactiveVal(NULL)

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

  observeEvent(input$import_ml_file, {

    req(input$ml_file_select)

    tryCatch({

      ml_df <- read_uploaded_file(input$ml_file_select$datapath)

      # -----------------------------
      # Validate KI structure early
      # -----------------------------
      ki_cols <- names(ml_df)[grepl("^ki_", names(ml_df), ignore.case = TRUE)]

      if (length(ki_cols) == 0) {
        stop(
          paste(
            "The selected file is not a valid KI DataBase.",
            "No columns starting with 'ki_' were found.",
            "If this is your first time, please use the 'empty_KI_db.xlsx' file available in the Starting Package.",
            sep = "\n"
          )
        )
      }

      ml_df <- process_import_by_user_type(
        df = ml_df,
        user_type = input$user_type,
        decrypt_key = input$decrypt_key
      )

      ml_df <- standardise_dataset(ml_df)
      ml_imported_data(ml_df)

      if (input$app_mode == "navigation") {
        ml_navigation_data(ml_df)
        pipeline_result(NULL)
        recall_data(NULL)
      }

      showNotification(
        "KI DataBase imported successfully.",
        type = "message"
      )

    }, error = function(e) {

      ml_imported_data(NULL)

      showNotification(
        paste("Error importing KI DataBase:", conditionMessage(e)),
        type = "error",
        duration = NULL
      )
    })
  })
  observeEvent(input$import_history_file, {

    req(input$history_file_select)

    tryCatch({

      history_df <- read_uploaded_file(input$history_file_select$datapath)

      history_df <- process_import_by_user_type(
        df = history_df,
        user_type = input$user_type,
        decrypt_key = input$decrypt_key
      )

      history_df <- standardise_dataset(history_df)

      history_imported_data(history_df)
      history_data(history_df)

      showNotification(
        "KI Engagement History file imported successfully.",
        type = "message"
      )

    }, error = function(e) {

      history_imported_data(NULL)

      showNotification(
        paste("Error importing KI Engagement History file:", conditionMessage(e)),
        type = "error",
        duration = NULL
      )
    })
  })

  observeEvent(input$run_btn, {

    # -----------------------------------------------
    # Required UI inputs before running
    # -----------------------------------------------
    req(input$app_mode == "update")
    req(ml_imported_data())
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
    tryCatch({

      withProgress(message = "Updating KI Database...", value = 0, {

        # ---------------------------------------------
        # Read uploaded files
        # ---------------------------------------------
        incProgress(0.15, detail = "Reading uploaded files...")

        ML <- ml_imported_data()
        input_data <- read_uploaded_file(input$input_data_file$datapath)

        # ---------------------------------------------
        # Read dictionary only if needed
        # ---------------------------------------------
        incProgress(0.30, detail = "Loading harmonisation resources...")

        dictionary <- NULL
        if (input$workflow == "unharmonised") {
          req(input$dictionary_file)
          dictionary <- read_uploaded_file(input$dictionary_file$datapath)
        }

        history_file_df <- NULL
        if (input$history_available == "yes") {
          req(history_imported_data())
          history_file_df <- history_imported_data()
        }
        # ---------------------------------------------
        # Define data collection cycle
        # ---------------------------------------------
        incProgress(0.45, detail = "Preparing workflow settings...")

        data_collection_cycle <- if (input$data_collection_cycle_choice == "other") {
          req(input$data_collection_cycle_other)
          trimws(input$data_collection_cycle_other)
        } else {
          input$data_collection_cycle_choice
        }

        # ---------------------------------------------
        # Run pipeline
        # ---------------------------------------------
        incProgress(0.70, detail = "Running update and integration pipeline...")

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
        incProgress(0.90, detail = "Saving outputs...")

        pipeline_result(result)
        history_data(result$ki_history)
        recall_data(result$recall_list)

        # ---------------------------------------------
        # Done
        # ---------------------------------------------
        incProgress(1, detail = "Completed")

        showNotification(
          "Pipeline completed successfully.",
          type = "message"
        )
      })

    }, error = function(e) {

      showNotification(
        paste("Error:", e$message),
        type = "error",
        duration = NULL
      )
    })
  })

  observeEvent(input$toggle_messages, {
    showModal(
      modalDialog(
        title = "Process messages",

        p("Messages"),
        verbatimTextOutput("messages_out"),

        p("Warnings"),
        verbatimTextOutput("warnings_out"),

        p("Summary"),
        tableOutput("summary_table"),

        easyClose = TRUE,
        footer = modalButton("Close"),
        size = "l"
      )
    )
  })

  observeEvent(input$toggle_messages_map, {
    showModal(
      modalDialog(
        title = "Map process messages",

        p("Messages"),
        verbatimTextOutput("map_messages"),


        easyClose = TRUE,
        footer = modalButton("Close"),
        size = "l"
      )
    )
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


  output$download_full_ml <- downloadHandler(

    filename = function() {
      get_download_filename(
        input$full_ml_zip_password,
        paste0(Sys.Date(), "_KI_db_full")
      )
    },

    content = function(file) {

      req(current_ml())

      tryCatch({

        export_df <- obfuscate_full_ml_export(
          df = current_ml(),
          key = input$full_ml_obfuscation_key
        )

        save_csv_with_optional_zip(
          data = export_df,
          file = file,
          password = input$full_ml_zip_password,
          base_filename = paste0(Sys.Date(), "_KI_db_full")
        )

      }, error = function(e) {

        showNotification(
          paste(
            "It was not possible to complete the protected export.",
            "If you used a ZIP password, please try again without password.",
            "If you used an obfuscation key, make sure it is a whole number."
          ),
          type = "error",
          duration = 8
        )

        stop(e)
      })
    }
  )

  output$download_full_ki_history <- downloadHandler(

    filename = function() {
      get_download_filename(
        input$full_ml_zip_password,
        paste0("ki_history_full_", format(Sys.Date(), "%Y%m%d"))
      )
    },

    content = function(file) {

      req(history_data())

      history_df <- history_data()

      if (is.null(history_df) || nrow(history_df) == 0) {
        stop("No KI Engagement History is available for download.")
      }

      tryCatch({

        export_df <- obfuscate_full_ml_export(
          df = history_df,
          key = input$full_ml_obfuscation_key
        )

        save_csv_with_optional_zip(
          data = export_df,
          file = file,
          password = input$full_ml_zip_password,
          base_filename = paste0("ki_history_full_", format(Sys.Date(), "%Y%m%d"))
        )

      }, error = function(e) {

        showNotification(
          paste(
            "It was not possible to complete the protected export.",
            "If you used a ZIP password, please try again without password.",
            "If you used an obfuscation key, make sure it is a whole number."
          ),
          type = "error",
          duration = 8
        )

        stop(e)
      })
    }
  )

  observeEvent(input$download_full_ki_history, {
    show_download_security_warning()
  })

  observeEvent(input$download_full_ml, {
    show_download_security_warning()
  })

  observe({
    if (!is.null(input$full_ml_obfuscation_key) && !is.na(input$full_ml_obfuscation_key)) {

      showNotification(
        "Important: Keep the obfuscation key stored securely. It will be required to decrypt sensitive fields later.",
        type = "message",
        duration = 6
      )
    }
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

    # Exclude KIs with consent = no
    if (isTRUE(input$exclude_no_consent) && "ki_consent" %in% names(df)) {
      df <- df %>%
        dplyr::filter(is.na(ki_consent) | tolower(trimws(ki_consent)) != "no")
    }

    df %>%
      select(starts_with("ki_")) %>%
      select(where(~ !all(is.na(.))) | all_of(c(
        "ki_id",
        "ki_consent",
        "ki_last_contact",
        "ki_history",
        "ki_assessment_enu",
        "ki_admin1",
        "ki_admin2",
        "ki_admin3",
        # "ki_gps",
        "ki_sector_info",
        "ki_referred_by"
      )))
  })
  output$download_filtered_ml <- downloadHandler(

    filename = function() {
      get_download_filename(
        input$ML_filt_field_psw,
        paste0(Sys.Date(), "_ML_filt_field")
      )
    },

    content = function(file) {

      req(filtered_ml())

      tryCatch({

        save_csv_with_optional_zip(
          data = filtered_ml(),
          file = file,
          password = input$ML_filt_field_psw,
          base_filename = paste0(Sys.Date(), "_ML_filt_field")
        )

      }, error = function(e) {

        showNotification(
          paste(
            "It was not possible to create a password-protected ZIP file.",
            "Please try again without a password."
          ),
          type = "error",
          duration = 8
        )

        # Stop download so user retries
        stop(e)
      })
    }
  )

  observeEvent(input$download_filtered_ml, {

    showNotification(
      "Data protection reminder: after downloading your KI Database for field use, move the file from your Downloads folder to a safer location, such as a SharePoint folder with controlled access.",
      type = "warning",
      duration = 8
    )
  })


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

    shiny::validate(
      shiny::need(!is.null(current_category), "Select at least one filter category to display the chart.")
    )

    chart_df <- count_chart_values(filtered_ml(), current_category)

    shiny::validate(
      shiny::need(nrow(chart_df) > 0, "No chart data available for the current filter selection.")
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

    shiny::validate(
      shiny::need(!is.null(chart_cat), "")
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

    shiny::validate(
      shiny::need(!is.null(current_category), "Select at least one filter category to display the summary.")
    )

    summary_df <- count_chart_values(filtered_ml(), current_category)

    shiny::validate(
      shiny::need(nrow(summary_df) > 0, "No summary data available for the current filter selection.")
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

    shiny::validate(
      shiny::need(!is.null(recall_data()), "Recontact list is only available if Data Collection Cycle dataset was inputted"),
      shiny::need(nrow(recall_data()) > 0, "No KI records require recall, or KI Kobo Template was not used")
    )

    datatable(
      recall_data(),
      options = list(pageLength = 10, scrollX = TRUE),
      class = "display nowrap"
    )
  })

  output$download_recall_list <- downloadHandler(

    filename = function() {

      get_download_filename(
        input$recall_list_psw,
        paste0(
          "recall_list_",
          input$data_collection_cycle,
          "_",
          format(Sys.Date(), "%Y%m%d")
        )
      )
    },

    content = function(file) {

      req(pipeline_result())

      recall_df <- pipeline_result()$recall_list

      if (is.null(recall_df) || nrow(recall_df) == 0) {
        stop("No recall list is available for download.")
      }

      tryCatch({

        save_csv_with_optional_zip(
          data = recall_df,
          file = file,
          password = input$recall_list_psw,
          base_filename = paste0(
            "recall_list_",
            input$data_collection_cycle,
            "_",
            format(Sys.Date(), "%Y%m%d")
          )
        )

      }, error = function(e) {

        showNotification(
          "It was not possible to create a password-protected ZIP file. Please try again without a password.",
          type = "error",
          duration = 8
        )

        stop(e)
      })
    }
  )

    output$ki_history_row_count <- renderText({

    req(history_data())

    history_df <- history_data()

    if (is.null(history_df)) {
      return("KI Engagement History not generated.")
    }

    paste0("Rows in KI Engagement History: ", format(nrow(history_df), big.mark = ","))
  })

  output$ki_history_id_ui <- renderUI({

    req(history_data())

    history_df <- history_data()

    shiny::validate(
      shiny::need(!is.null(history_df), "KI Engagement History has not been generated yet."),
      shiny::need("ki_id" %in% names(history_df), "KI Engagement History does not contain a ki_id column."),
      shiny::need(nrow(history_df) > 0, "KI Engagement History is empty.")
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

    shiny::validate(
      shiny::need(!is.null(history_df), "KI Engagement History has not been loaded yet."),
      shiny::need("ki_id" %in% names(history_df), "KI Engagement History does not contain a ki_id column.")
    )

    history_df %>%
      filter(ki_id == input$selected_ki_history_id)
  })
  output$ki_history_selected_table <- renderDT({

    req(selected_ki_history())

    history_subset <- selected_ki_history()

    shiny::validate(
      shiny::need(nrow(history_subset) > 0, "No Engagement History records found for the selected KI.")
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
        stop("No KI Engagement History is available for the selected KI.")
      }

      readr::write_excel_csv(
        history_subset,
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

    shiny::validate(
      shiny::need(length(sector_vars) > 0, "No sector-specific variables found in the KI DataBase.")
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

    shiny::validate(
      shiny::need(nrow(vars_df) > 0, "No sector-specific variables are available.")
    )

    vars_df
  })



  output$download_sector_workbook <- downloadHandler(

    filename = function() {
      get_download_filename(
        input$sector_workbook_psw,
        paste0("KI_by_sector_", format(Sys.Date(), "%Y%m%d")),
        ext_no_password = ".xlsx"
      )
    },

    content = function(file) {

      req(current_ml())

      df <- current_ml()
      sector_list <- build_sector_outputs_from_ml(df)

      sector_list <- sector_list[!sapply(sector_list, is.null)]
      sector_list <- sector_list[sapply(sector_list, nrow) > 0]

      if (length(sector_list) == 0) {
        stop("No sector workbook is available for download.")
      }

      tryCatch({

        save_xlsx_with_optional_zip(
          x = sector_list,
          file = file,
          password = input$sector_workbook_psw,
          base_filename = paste0("KI_by_sector_", format(Sys.Date(), "%Y%m%d"))
        )

      }, error = function(e) {

        showNotification(
          "It was not possible to create a password-protected ZIP file. Please try again without a password.",
          type = "error",
          duration = 8
        )

        stop(e)
      })
    }
  )
  observeEvent(input$download_sector_workbook, {

    showNotification(
      "Data protection reminder: after downloading, move the file from your Downloads folder to a safer location, such as a SharePoint folder with controlled access.",
      type = "warning",
      duration = 8
    )
  })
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
      "column_dictionary_template.xlsx"
    },
    content = function(file) {
      file.copy("www/column_template.xlsx", file)
    }
  )

  output$download_dictionary_referral <- downloadHandler(
    filename = function() {
      "column_dictionary_referral_template.xlsx"
    },
    content = function(file) {
      file.copy("www/column_dictionary_referral_template.xlsx", file)
    }
  )





  observeEvent(input$go_to_about, {
    updateNavbarPage(session, "main_navbar", selected = "About")
  })

  observeEvent(input$go_to_about, {
    updateNavbarPage(session, "main_navbar", selected = "About")
  })

  observe({
    session$sendCustomMessage("initTooltips", list())
  })


  ml_for_map <- reactive({
    if (input$use_filtered_ml) {
      req(filtered_ml())
      filtered_ml()
    } else {
      req(current_ml())
      current_ml()
    }
  })

  get_admin_layer_safe <- function(country, level, seconds = 15) {

    tryCatch({
      layer <- R.utils::withTimeout(
        {
          rgeoboundaries::geoboundaries(
            country,
            adm_lvl = level,
            type = "simplified"
          )
        },
        timeout = seconds,
        onTimeout = "error"
      )

      if (is.null(layer) || nrow(layer) == 0) {
        return(list(
          layer = NULL,
          message = paste("No", level, "boundary available for", country)
        ))
      }

      list(
        layer = layer,
        message = paste(level, "boundary loaded successfully for", country)
      )

    }, error = function(e) {
      list(
        layer = NULL,
        message = paste("Skipping", level, "for", country, "- download failed or timed out.")
      )
    })
  }

  get_selected_admin_layers <- reactive({
    req(input$run_map)

    country <- if (input$country_name == "") NULL else input$country_name

    if (is.null(country) || is.null(input$admin_layers_selected) || length(input$admin_layers_selected) == 0) {
      return(list(Admin1 = NULL, Admin2 = NULL, Admin3 = NULL, Admin4 = NULL, messages = character()))
    }

    selected <- input$admin_layers_selected
    out <- list(Admin1 = NULL, Admin2 = NULL, Admin3 = NULL, Admin4 = NULL)
    msgs <- character()

    if ("Admin1" %in% selected) {
      res <- get_admin_layer_safe(country, "adm1", seconds = 10)
      out$Admin1 <- res$layer
      msgs <- c(msgs, res$message)
    }

    if ("Admin2" %in% selected) {
      res <- get_admin_layer_safe(country, "adm2", seconds = 12)
      out$Admin2 <- res$layer
      msgs <- c(msgs, res$message)
    }

    if ("Admin3" %in% selected) {
      res <- get_admin_layer_safe(country, "adm3", seconds = 15)
      out$Admin3 <- res$layer
      msgs <- c(msgs, res$message)
    }

    if ("Admin4" %in% selected) {
      res <- get_admin_layer_safe(country, "adm4", seconds = 20)
      out$Admin4 <- res$layer
      msgs <- c(msgs, res$message)
    }

    out$messages <- msgs
    out
  })

  output$map_messages <- renderPrint({
    req(map_data())

    admin_msgs <- NULL
    if (!is.null(get_selected_admin_layers()$messages)) {
      admin_msgs <- get_selected_admin_layers()$messages
    }

    c(map_data()$messages, admin_msgs)
  })

  map_data <- eventReactive(input$run_map, {

    df <- ml_for_map()

    gps_cols <- names(df)[
      grepl("gps|location|coord|latitude|longitude", names(df), ignore.case = TRUE) &
        sapply(df, function(col) {
          any(!is.na(col) & trimws(as.character(col)) != "")
        })
    ]


    # -----------------------------
    # No valid GPS → stop early
    # -----------------------------
    if (length(gps_cols) == 0) {

      showNotification(
        "No non-empty GPS columns detected in dataset. Map will not be displayed.",
        type = "error",
        duration = NULL
      )

      return(NULL)
    }

    # Continue normally
    prepare_map_data(
      df = df,
      country_name = if (input$country_name == "") NULL else input$country_name,
      map_yes_no = TRUE,
      gps_col = input$gps_col_selected,
      id_col = "ki_id",
      buffer_km = 10
    )
  })

  output$ki_map <- renderLeaflet({
    req(map_data())
    req(map_data()$points_sf)

    points_sf <- map_data()$points_sf
    referral_lines <- map_data()$referral_lines_sf
    admin_layers <- get_selected_admin_layers()

    available_layers <- c()

    ki_cols <- names(points_sf)[grepl("^ki_", names(points_sf), ignore.case = TRUE)]

    popup_content <- apply(points_sf[, ki_cols, drop = FALSE], 1, function(row) {
      paste0(
        "<b>", ki_cols, ":</b> ", row,
        collapse = "<br>"
      )
    })

    map <- leaflet(points_sf) %>%
      addProviderTiles(providers$OpenStreetMap.HOT, group = "Humanitarian") %>%
      addProviderTiles(providers$Esri.WorldImagery, group = "Satellite") %>%
      addCircleMarkers(
        lng = ~lon,
        lat = ~lat,
        radius = 5,
        weight = 1,
        color = "#222222",
        fillColor = "#EE5859",
        fillOpacity = 0.9,
        popup = popup_content,
        group = "KI locations"
      )
    # Fit map only if valid coordinates exist
    if (nrow(points_sf) > 0 &&
        any(!is.na(points_sf$lon)) &&
        any(!is.na(points_sf$lat))) {

      map <- map %>%
        fitBounds(
          lng1 = min(points_sf$lon, na.rm = TRUE),
          lat1 = min(points_sf$lat, na.rm = TRUE),
          lng2 = max(points_sf$lon, na.rm = TRUE),
          lat2 = max(points_sf$lat, na.rm = TRUE)
        )

    } else {
      showNotification("No valid GPS coordinates to display on map.", type = "warning")
    }

    # -------------------------
    # Heatmap
    # -------------------------
    if (!is.null(points_sf) && nrow(points_sf) > 0) {

      map <- map %>%
        leaflet.extras::addHeatmap(
          data = points_sf,
          lng = ~lon,
          lat = ~lat,
          radius = 18,
          blur = 25,
          max = 0.05,
          group = "Heatmap"
        )

      available_layers <- c(available_layers, "Heatmap")
    }

    # -------------------------
    # Referral lines
    # -------------------------
    if (!is.null(referral_lines)) {
      map <- map %>%
        leaflet.extras2::addArrowhead(
          data = referral_lines,
          color = "#5A5A5A",
          weight = 2,
          opacity = 0.8,
          dashArray = "6,6",
          label = ~info,
          group = "Referral lines",
          options = leaflet.extras2::arrowheadOptions(
            frequency = "60px",
            size = "10px"
          )
        )

      available_layers <- c(available_layers, "Referral lines")
    }

    # -------------------------
    # Admin 1
    # -------------------------
    if (!is.null(admin_layers$Admin1)) {
      map <- map %>%
        addPolygons(
          data = admin_layers$Admin1,
          color = "red",
          weight = 2,
          fillOpacity = 0.05,
          label = ~shapeName,
          group = "Admin1"
        )

      available_layers <- c(available_layers, "Admin1")
    }

    # -------------------------
    # Admin 2
    # -------------------------
    if (!is.null(admin_layers$Admin2)) {
      map <- map %>%
        addPolygons(
          data = admin_layers$Admin2,
          color = "blue",
          weight = 2,
          fillOpacity = 0.05,
          label = ~shapeName,
          group = "Admin2"
        )

      available_layers <- c(available_layers, "Admin2")
    }

    # -------------------------
    # Admin 3
    # -------------------------
    if (!is.null(admin_layers$Admin3)) {
      map <- map %>%
        addPolygons(
          data = admin_layers$Admin3,
          color = "darkgreen",
          weight = 2,
          fillOpacity = 0.05,
          label = ~shapeName,
          group = "Admin3"
        )

      available_layers <- c(available_layers, "Admin3")
    }

    # -------------------------
    # Admin 4
    # -------------------------
    if (!is.null(admin_layers$Admin4)) {
      map <- map %>%
        addPolygons(
          data = admin_layers$Admin4,
          color = "purple",
          weight = 2,
          fillOpacity = 0.05,
          label = ~shapeName,
          group = "Admin4"
        )

      available_layers <- c(available_layers, "Admin4")
    }

    # -------------------------
    # Layer control
    # -------------------------
    overlay_groups <- c("KI locations", "Heatmap", available_layers)

    map <- map %>%
      addLayersControl(
        baseGroups = c("Humanitarian", "Satellite"),
        overlayGroups = overlay_groups,
        options = layersControlOptions(collapsed = FALSE)
      )

    # -------------------------
    # Default visibility
    # Keep KI locations and Referral lines visible
    # Hide admin layers by default
    # -------------------------
    admin_to_hide <- intersect(
      c("Referral lines","Heatmap","Admin1", "Admin2", "Admin3", "Admin4"),
      available_layers
    )

    if (length(admin_to_hide) > 0) {
      map <- map %>% hideGroup(admin_to_hide)
    }

    map
  })

    output$map_messages <- renderPrint({
    req(map_data())
    map_data()$messages
  })

    output$download_starting_package <- downloadHandler(

      filename = function() {
        paste0("KI Network Manager Folder.zip")
      },

      content = function(file) {

        # -----------------------------
        # Build temporary folder tree
        # -----------------------------
        tmp_root <- file.path(
          tempdir(),
          paste0("ki_starting_package_", as.integer(Sys.time()))
        )

        dir.create(tmp_root, recursive = TRUE, showWarnings = FALSE)

        # Top-level folders
        dir_1 <- file.path(tmp_root, "1. KI DATABASE")
        dir_2 <- file.path(tmp_root, "2. KI Engagement History")
        dir_3 <- file.path(tmp_root, "3. Data Collection Datasets")
        dir_4 <- file.path(tmp_root, "4. Dictionaries")
        dir_5 <- file.path(tmp_root, "5. Other")

        dir.create(dir_1, recursive = TRUE, showWarnings = FALSE)
        dir.create(dir_2, recursive = TRUE, showWarnings = FALSE)
        dir.create(dir_3, recursive = TRUE, showWarnings = FALSE)
        dir.create(dir_4, recursive = TRUE, showWarnings = FALSE)
        dir.create(dir_5, recursive = TRUE, showWarnings = FALSE)

        shortcut_path <- file.path(tmp_root, "KI Network Manager App.url")

        writeLines(
          c(
            "[InternetShortcut]",
            "URL=https://geoluca-lab.shinyapps.io/KI-network-manager-app/"
          ),
          con = shortcut_path
        )

        # -----------------------------
        # 1. KI DATABASE
        # -----------------------------
        dir_archive_kidb <- file.path(dir_1, "Archive")
        dir.create(dir_archive_kidb, recursive = TRUE, showWarnings = FALSE)
        file.create(file.path(dir_archive_kidb, "Archive folder - move here outdated KI Databases.txt"))

        file.copy(
          from = "www/empty_KI_db.xlsx",
          to   = file.path(dir_1, "empty_KI_db.xlsx"),
          overwrite = TRUE
        )

        # -----------------------------
        # 2. KI Engagement History
        # -----------------------------

        dir_archive_kihi <- file.path(dir_2, "Archive")
        dir.create(dir_archive_kihi, recursive = TRUE, showWarnings = FALSE)
        file.create(file.path(dir_archive_kihi, "Archive folder - move here outdated KI Databases.txt"))
        # -----------------------------
        # 3. Data Collection Datasets
        # -----------------------------
        dir_test_data <- file.path(dir_3, "Test datasets")
        dir.create(dir_test_data, recursive = TRUE, showWarnings = FALSE)


        file.copy(
          from = "www/test_data_1.xlsx",
          to   = file.path(dir_test_data, "test_data_1.xlsx"),
          overwrite = TRUE
        )

        file.copy(
          from = "www/test_data_2.csv",
          to   = file.path(dir_test_data, "test_data_2.csv"),
          overwrite = TRUE
        )

        # -----------------------------
        # 4. Dictionaries
        # -----------------------------
        dir_test_dict <- file.path(dir_4, "Test dictionaries")
        dir_archive_dict <- file.path(dir_4, "Archive")

        dir.create(dir_test_dict, recursive = TRUE, showWarnings = FALSE)
        dir.create(dir_archive_dict, recursive = TRUE, showWarnings = FALSE)
        file.create(file.path(dir_archive_dict, "Archive folder - move here dictionaries you have used before.txt"))

        # Test dictionaries
        file.copy(
          from = "www/column_dictionary_test1_main.xlsx",
          to   = file.path(dir_test_dict, "column_dictionary_test1_main.xlsx"),
          overwrite = TRUE
        )

        file.copy(
          from = "www/column_dictionary_test1_referral.xlsx",
          to   = file.path(dir_test_dict, "column_dictionary_test1_referral.xlsx"),
          overwrite = TRUE
        )

        file.copy(
          from = "www/column_dictionary_test2_main.xlsx",
          to   = file.path(dir_test_dict, "column_dictionary_test2_main.xlsx"),
          overwrite = TRUE
        )

        # Templates
        file.copy(
          from = "www/column_dictionary_template.xlsx",
          to   = file.path(dir_4, "column_dictionary_template.xlsx"),
          overwrite = TRUE
        )

        file.copy(
          from = "www/column_dictionary_referral_template.xlsx",
          to   = file.path(dir_4, "column_dictionary_referral_template.xlsx"),
          overwrite = TRUE
        )

        # -----------------------------
        # 5. Other
        # -----------------------------
        dir_data_protection <- file.path(dir_5, "Data Protection")
        dir_documentation   <- file.path(dir_5, "Documentation")

        dir.create(dir_data_protection, recursive = TRUE, showWarnings = FALSE)
        dir.create(dir_documentation, recursive = TRUE, showWarnings = FALSE)

        # Text files
        writeLines(
          text = "",
          con = file.path(dir_data_protection, "mypassword.txt")
        )

        writeLines(
          text = "",
          con = file.path(dir_data_protection, "mycryptokey.txt")
        )

        writeLines(
          text = "Add here further documentation",
          con = file.path(dir_documentation, "add here further documentation.txt")
        )

        # -----------------------------
        # Zip everything
        # -----------------------------
        old_wd <- getwd()
        on.exit(setwd(old_wd), add = TRUE)

        setwd(tmp_root)

        zip::zipr(
          zipfile = file,
          files = list.files(tmp_root, all.files = FALSE, no.. = TRUE),
          recurse = TRUE
        )
      }
    )

    output$download_ki_points_shp <- downloadHandler(

      filename = function() {
        paste0("ki_points_", format(Sys.Date(), "%Y%m%d"), ".zip")
      },

      content = function(file) {
        req(map_data())
        req(map_data()$points_sf)

        points_sf <- map_data()$points_sf

        shiny::validate(
          shiny::need(!is.null(points_sf) && nrow(points_sf) > 0,
                      "No KI points available for download.")
        )

        save_shapefile_with_optional_zip(
          sf_object = points_sf,
          file = file,
          password = input$map_zip_password,
          base_filename = "ki_points"
        )
      }
    )

    observeEvent(input$open_kobo_modal, {

      showModal(
        modalDialog(
          title = "Upload filtered KI Database to Kobo",

          p("Insert Kobo credentials to upload the filtered KI Database as a media file."),

          passwordInput(
            inputId = "modal_kobo_token",
            label = "Kobo API token"
          ),

          textInput(
            inputId = "modal_kobo_base",
            label = "Kobo base URL",
            value = "https://kobo.impact-initiatives.org"
          ),

          textInput(
            inputId = "modal_kobo_asset_uid",
            label = "Kobo asset UID"
          ),

          textInput(
            inputId = "modal_kobo_filename",
            label = "Filename in Kobo",
            value = "Masterlist.csv"
          ),

          footer = tagList(
            modalButton("Cancel"),
            actionButton("confirm_kobo_upload", "Upload", class = "btn-primary")
          ),

          easyClose = TRUE
        )
      )
    })

    observeEvent(input$confirm_kobo_upload, {

      removeModal()

      tryCatch({

        # -----------------------------
        # Validation
        # -----------------------------
        if (!nzchar(trimws(input$modal_kobo_token))) {
          stop("Please provide a Kobo API token.")
        }

        if (!nzchar(trimws(input$modal_kobo_base))) {
          stop("Please provide a Kobo base URL.")
        }

        if (!nzchar(trimws(input$modal_kobo_asset_uid))) {
          stop("Please provide a Kobo asset UID.")
        }

        if (!nzchar(trimws(input$modal_kobo_filename))) {
          stop("Please provide a filename.")
        }

        # Clean base URL
        kobo_base_clean <- sub("/+$", "", trimws(input$modal_kobo_base))

        withProgress(message = "Uploading to Kobo...", value = 0, {

          incProgress(0.2, detail = "Preparing data...")

          df_to_upload <- filtered_ml()

          if (is.null(df_to_upload) || nrow(df_to_upload) == 0) {
            stop("Filtered KI Database is empty.")
          }

          media_path <- file.path(tempdir(), trimws(input$modal_kobo_filename))

          readr::write_excel_csv(df_to_upload, media_path, na = "")

          incProgress(0.7, detail = "Uploading...")

          res <- upload_replace_kobo_media(
            token = trimws(input$modal_kobo_token),
            asset_uid = trimws(input$modal_kobo_asset_uid),
            media_path = media_path,
            kobo_base = kobo_base_clean
          )

          incProgress(1, detail = "Done")

          showNotification(
            paste("Upload successful:", res$target_name),
            type = "message",
            duration = 8
          )
        })

      }, error = function(e) {

        showNotification(
          paste("Kobo upload failed:", conditionMessage(e)),
          type = "error",
          duration = NULL
        )
      })
    })

    output$gps_column_ui <- renderUI({

      req(ml_for_map())

      df <- ml_for_map()

      gps_cols <- names(df)[
        grepl("gps|location|coord|latitude|longitude", names(df), ignore.case = TRUE) &
          sapply(df, function(col) {
            any(!is.na(col) & trimws(as.character(col)) != "")
          })
      ]

      shiny::validate(
        need(length(gps_cols) > 0, "No non-empty GPS columns detected in dataset.")
      )


      selectInput(
        inputId = "gps_col_selected",
        label = "Select GPS column",
        choices = gps_cols,
        selected = gps_cols[1]
      )
    })
    }



# ===================================================
# 6. Run the application
# ===================================================
# This launches the Shiny app using the UI and server
# objects defined above.

shinyApp(ui = ui, server = server)

page_navbar(
  title = "XRF Analyser",
  theme = bs_theme(version = 5),
  header = tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "./style.css")
  ),
  nav_panel(
    "Analysis",
    accordion(
      # raw data ----------------------------------------------------------------
      
      accordion_panel(title = "Upload Sample Data", page_sidebar(
        reactableOutput("raw_data"),
        sidebar = sidebar(
          tooltip(
            fileInput(
              "raw_csv",
              "Choose File",
              multiple = TRUE,
              accept = c(".csv", ".xlsx", ".xls")
            ),
            "Upload Geo Chem CSV or Excel file (Sheet 1)"
          ),
          tooltip(
            selectInput(
              "samples",
              "Select Samples:",
              choices = NULL,
              multiple = TRUE
            ),
            "Filter by sample name"
          ),
          tooltip(
            selectInput(
              "methods",
              "Select Methods:",
              choices = NULL,
              multiple = TRUE
            ),
            "Filter by analysis method"
          )
        )
      )),
      
      # subset data -------------------------------------------------------------
      
      accordion_panel(title = "Subset Data", page_sidebar(
        reactableOutput("subset_data"),
        sidebar = sidebar(
          tooltip(
            input_switch("drop_0val", "Drop Colums with Null Value", value = TRUE),
            "Remove undetected element columns (sum = 0)"
          ),
          tooltip(
            input_switch("normalize", "Normalize Data", value = TRUE),
            "Normalize element readings for comparison"
          ),
          tooltip(
            selectInput(
              "elements",
              "Select elements:",
              choices = NULL,
              multiple = TRUE
            ),
            "Deselect elements to remove them"
          )
        )
      )),
      
      # analytics ---------------------------------------------------------------
      
      accordion_panel(title = "Analytics", page_sidebar(
        reactableOutput("sample_wise_list_analysied"),
        sidebar = sidebar(
          tooltip(
            uiOutput("samples2"),
            "Select LAB_ID items to inspect"
          ),
          tooltip(
            uiOutput("dynamic_checkboxes"),
            "Select readings for final analysis"
          ),
          tooltip(
            uiOutput("elements2"),
            "Select elements for final analysis"
          )
        )
      )),
      
      # summary -----------------------------------------------------------------
      
      accordion_panel(
        title = "Summary",
        page_sidebar(
          reactableOutput("final_sample_wise_df"),
          reactableOutput("final_sample_wise_analytics"),
          sidebar = sidebar(tooltip(
            selectInput(
              "Analytics",
              "Filter Analytics",
              choices = c("Min", "Q1", "Median", "Mean", "Q3", "Max", "StDev", "Sterr"),
              selected = c("Mean"),
              multiple = TRUE
            ),
            "Choose summary statistics to include"
          ), tooltip(
            downloadButton("save_analysis", "Save Analysis"),
            "Export raw, subset, processed, and summary data, as excel file"
          ))
        )
      )
      
    )
  ),
  
  # docs --------------------------------------------------------------------
  
  nav_panel("Docs", navset_pill_list(
    nav_panel("About the app", includeMarkdown("../README.md")),
    setup,
    features,
    contri
  )),
  nav_spacer(),
  nav_item(
    tags$a(
      icon("house"),
      href = "https://metal-labs-haifa.duckdns.org",
      title = "Lab Toolbox",
      `aria-label` = "Lab Toolbox",
      class = "nav-link"
    )
  ),
  nav_item(input_dark_mode(id = "mode", mode = "dark"))
)
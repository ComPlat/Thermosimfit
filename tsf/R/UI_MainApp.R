tsf_theme <- function() {
  bslib::bs_theme(
    version = 5,
    preset = "shiny",
    primary = "#0F766E",
    "border-radius" = "0.5rem",
    "font-size-base" = "0.95rem",
    "nav-link-font-weight" = 600
  )
}

upload_help <- function(...) {
  div(class = "form-text mb-2", HTML(paste(..., sep = "<br>")))
}

dataSidebarUI <- function() {
  conditionalPanel(
    condition = "input.Sidebar == 'data'",
    conditionalPanel(
      condition = "input.data_tabs == 'single'",
      sidebar_section(
        "Upload a file (csv)",
        upload_help(
          "The file contains two columns:",
          "1. the component which is increased [M]",
          "2. the corresponding signal [unitless]"
        ),
        fileInput("upload", NULL, width = "100%")
      )
    ),
    conditionalPanel(
      condition = "input.data_tabs == 'batch'",
      sidebar_section(
        "Upload a file (csv)",
        upload_help(
          "The file contains two columns:",
          "1. the component which is increased [M]",
          "2. the corresponding signal [unitless]",
          "Header names are required (e.g. \"var\" and \"signal\"); they separate the individual datasets.",
          "Each dataset follows directly underneath the previous one (no blank lines)."
        ),
        fileInput("upload_batch", NULL, width = "100%")
      ),
      sidebar_section(
        "Active dataset",
        div(class = "mb-2", textOutput("active_dataset_label")),
        div(
          class = "d-flex gap-2 mb-2",
          actionButton("previous_dataset_import", "Previous", icon = icon("chevron-left"), class = "btn-outline-secondary btn-sm flex-fill"),
          actionButton("next_dataset_import", "Next", icon = icon("chevron-right"), class = "btn-outline-secondary btn-sm flex-fill")
        )
      )
    )
  )
}

dataMainUI <- function() {
  bslib::nav_panel(
    "Data import",
    value = "data",
    bslib::navset_underline(
      id = "data_tabs",
      bslib::nav_panel("Single dataset", value = "single", DT::DTOutput("df")),
      bslib::nav_panel("Batch datasets", value = "batch", DT::DTOutput("active_df"))
    )
  )
}

app_toolbar <- function() {
  div(
    class = "d-flex align-items-center flex-wrap gap-2 w-100 fs-6",
    span(class = "fs-5 fw-bold text-primary me-3", "Thermosimfit"),
    div(
      class = "d-flex align-items-center gap-3 ms-auto",
      tags$a(
        href = "https://suprabank.org/glossary", target = "_blank",
        icon("book"), "Suprabank Glossary"
      ),
      tags$a(
        href = "https://complat.github.io/Thermosimfit/", target = "_blank",
        icon("circle-question"), "Documentation"
      )
    )
  )
}

app_ui <- function() {
  models <- names(MODEL_SPECS)
  bslib::page_sidebar(
    theme = tsf_theme(),
    title = app_toolbar(),
    window_title = "Thermosimfit",
    fillable = FALSE,
    useShinyjs(),
    tags$head(tags$style(HTML(".scope-switch label:has(input:disabled) { opacity: 0.45; cursor: not-allowed; }"))),
    sidebar = bslib::sidebar(
      width = 400,
      open = "desktop",
      dataSidebarUI(),
      lapply(models, modelSidebarUI)
    ),
    do.call(bslib::navset_card_underline, c(
      list(dataMainUI()),
      # The menu itself does not show which model is selected
      list(do.call(bslib::nav_menu, c(
        list(title = textOutput("model_menu_title", inline = TRUE), value = "models"),
        lapply(models, modelMainUI)
      ))),
      list(id = "Sidebar")
    ))
  )
}

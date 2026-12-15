conc_label <- function(what) paste0(what, " conc. [M]")
ka_hd_label <- HTML("K<sub>a</sub>(HD) [1/M]")

MODEL_UI_SPECS <- list(
  HG = list(
    title = "DBA (const. host)",
    consts = list(H0 = conc_label("Host")),
    ka = "kHD"
  ),
  DBA = list(
    title = "DBA (const. dye)",
    consts = list(D0 = conc_label("Dye")),
    ka = "kHD"
  ),
  GDA = list(
    title = "GDA",
    consts = list(H0 = conc_label("Host"), G0 = conc_label("Guest"), kHD = ka_hd_label),
    ka = "kHG"
  ),
  IDA = list(
    title = "IDA",
    consts = list(H0 = conc_label("Host"), D0 = conc_label("Dye"), kHD = ka_hd_label),
    ka = "kHG"
  )
)

ERROR_FCTS <- c("rel. Error" = "rel. Error", "RMSE" = "RMSE", "SSE" = "SSE", "Huber" = "Huber")

OUTPUT_HANDLERS <- c(
  updateField = "output",
  updateFieldVapro = "output_vapro",
  updateFieldSense = "output_sense",
  updateFieldSenseVapro = "output_sense_vapro",
  updateFieldBatch = "output_Batch",
  updateFieldVaproBatch = "output_Vapro_Batch",
  updateFieldUncertainty = "output_uncertainty",
  updateFieldUncertaintyBatch = "output_uncertainty_batch",
  updateFieldVaproUncertainty = "output_vapro_uncertainty"
)

output_handler_scripts <- function(id) {
  scripts <- Map(function(handler, output_id) {
    tags$script(sprintf(
      "Shiny.addCustomMessageHandler('%s%s', function(message) {
        $('#%s-%s').html(message.message);
      });",
      id, handler, id, output_id
    ))
  }, names(OUTPUT_HANDLERS), OUTPUT_HANDLERS)
  do.call(tagList, unname(scripts))
}

sidebar_section <- function(title, ...) {
  div(
    class = "card card-body d-block mb-2",
    div(class = "fw-bold text-primary mb-2", title),
    ...
  )
}

help_button <- function(input_id) {
  actionButton(input_id, NULL,
    icon = icon("circle-question"),
    class = "btn-link btn-sm p-0 ms-1",
    title = "Help"
  )
}

const_inputs <- function(id, spec, suffix) {
  inputs <- Map(function(name, label) {
    textInput(NS(id, paste0(name, suffix)), label, value = "0", width = "100%")
  }, names(spec$consts), spec$consts)
  sidebar_section("Parameter", unname(inputs))
}

ka_label <- function(spec, bound) {
  HTML(sprintf(
    "K<sub>a</sub>(%s) value %s boundary [1/M]",
    substr(spec$ka, 2, 3), bound
  ))
}

ka_bound_inputs <- function(id, spec, suffix) {
  tagList(
    textInput(NS(id, paste0(spec$ka, "_lb", suffix)), ka_label(spec, "lower"), value = 10, width = "100%"),
    textInput(NS(id, paste0(spec$ka, "_ub", suffix)), ka_label(spec, "upper"), value = 1e08, width = "100%")
  )
}

pso_advanced_options <- function(id, suffix) {
  bslib::accordion(
    open = FALSE,
    class = "mb-2",
    bslib::accordion_panel(
      "Advanced options",
      numericInput(NS(id, paste0("npop", suffix)), "Number of particles", value = 40),
      numericInput(NS(id, paste0("ngen", suffix)), "Number of generations", value = 1000),
      selectInput(NS(id, paste0("topology", suffix)), "Topology of particle swarm",
        c("star" = "star", "random arbitrary neighberhood" = "random"),
        selected = "random", selectize = FALSE
      ),
      numericInput(NS(id, paste0("threshold", suffix)), "Threshold of the error", value = 0.00001),
      selectInput(NS(id, paste0("error_calc_fct", suffix)), "Function to calculate the error:", ERROR_FCTS),
      numericInput(NS(id, paste0("Seed", suffix)), "Seed which should be set", value = NULL)
    )
  )
}

vapro_advanced_options <- function(id, ngrid_id, suffix) {
  bslib::accordion(
    open = FALSE,
    class = "mb-2",
    bslib::accordion_panel(
      "Advanced options",
      numericInput(NS(id, ngrid_id), "Number of VAPRO grid points", value = 1000),
      selectInput(NS(id, paste0("error_calc_fct", suffix)), "Function to calculate the error:", ERROR_FCTS)
    )
  )
}

run_buttons <- function(id, start, start_label, stop = NULL, stop_label = "Stop") {
  div(
    class = "d-flex flex-wrap gap-2",
    actionButton(NS(id, start), start_label, icon = icon("play"), class = "btn-primary"),
    if (!is.null(stop)) actionButton(NS(id, stop), stop_label, icon = icon("stop"), class = "btn-outline-danger")
  )
}

save_section <- function(id, button, label, file_type = NULL) {
  sidebar_section(
    "Save",
    if (!is.null(file_type)) {
      selectInput(NS(id, file_type), "Choose file type:",
        choices = c("Excel" = "xlsx", "CSV" = "csv"), width = "100%"
      )
    },
    save_button(id, button, label)
  )
}

pso_sidebar <- function(id, spec, suffix, bounds_output, help_id) {
  tagList(
    const_inputs(id, spec, suffix),
    sidebar_section(
      tagList("Boundaries", help_button(NS(id, help_id))),
      ka_bound_inputs(id, spec, suffix),
      uiOutput(NS(id, bounds_output))
    ),
    pso_advanced_options(id, suffix)
  )
}

vapro_sidebar <- function(id, spec, suffix, ngrid_id) {
  tagList(
    const_inputs(id, spec, suffix),
    sidebar_section("Boundaries", ka_bound_inputs(id, spec, suffix)),
    vapro_advanced_options(id, ngrid_id, suffix)
  )
}

METHOD_TASKS <- list(
  pso = c(
    "Optimize" = "optimize", "Sensitivity" = "sensitivity",
    "Uncertainty" = "uncertainty", "Batch" = "batch",
    "Batch Uncertainty" = "batch_uncertainty"
  ),
  vapro = c(
    "Optimize" = "optimize", "Sensitivity" = "sensitivity",
    "Uncertainty" = "uncertainty", "Batch" = "batch"
  )
)

task_input <- function(method) paste0(method, "_task")

task_panel <- function(method, task, ...) {
  conditionalPanel(
    condition = sprintf(
      "input.Method == '%s' && input.%s == '%s'",
      method, task_input(method), task
    ),
    ...
  )
}

sensitivity_sidebar <- function(id, suffix) {
  tagList(
    sidebar_section(
      "Parameter",
      numericInput(NS(id, paste0("sens_bounds", suffix)), "+/- boundary in [%]", value = 15)
    ),
    sidebar_section("Run", run_buttons(id,
      paste0("Start_Sensi", suffix), "Start sensitivity analysis",
      paste0("cancel_sense", suffix), "Cancel"
    )),
    save_section(id, paste0("sensi_download", suffix), "Save result of sensitivity analysis")
  )
}

modelSidebarUI <- function(id) {
  spec <- MODEL_UI_SPECS[[id]]
  ns <- NS(id)
  conditionalPanel(
    condition = sprintf("input.Sidebar == '%s'", id),
    task_panel("pso", "optimize",
      ns = ns,
      pso_sidebar(id, spec, "", "BOUNDS_I", "helpButton"),
      sidebar_section("Run", run_buttons(id, "Start_Opti", "Start optimization", "cancel", "Stop optimization")),
      save_section(id, "download", "Save result of optimization", "file_type")
    ),
    task_panel("pso", "sensitivity",
      ns = ns,
      sensitivity_sidebar(id, "")
    ),
    task_panel("pso", "uncertainty",
      ns = ns,
      sidebar_section(
        "Direct bootstrap",
        div(class = "form-text mb-2", "Perturbs the residuals of the PSO fit (synthetic noise). Needs a completed optimization."),
        numericInput(NS(id, "unc_direct_nBoot"), "Number of bootstrap replicates", value = 500),
        numericInput(NS(id, "unc_direct_seed"), "Seed which should be set", value = NULL)
      ),
      sidebar_section("Run", run_buttons(id, "Start_Uncertainty", "Start uncertainty estimation", "cancel_Uncertainty", "Stop")),
      save_section(id, "uncertainty_download", "Save result of uncertainty estimation")
    ),
    task_panel("pso", "batch",
      ns = ns,
      pso_sidebar(id, spec, "_batch", "BOUNDS_I_BATCH", "helpButton_batch"),
      sidebar_section(
        "Run",
        numericInput(NS(id, "NumRepDataset"),
          min = 1, max = 200,
          "How often should each dataset be analysed (using different seeds)",
          value = 1
        ),
        run_buttons(id, "Start_Batch", "Start batch analysis", "cancel_Batch", "Stop optimization")
      ),
      save_section(id, "batch_download", "Save result of batch analysis")
    ),
    task_panel("pso", "batch_uncertainty",
      ns = ns,
      sidebar_section(
        "Pooled batch runs",
        div(class = "form-text mb-2", "Pools the repeated PSO runs across datasets (real measurement noise). Needs a completed batch analysis."),
        numericInput(NS(id, "unc_best_pct"),
          "Keep best % (by error) of each dataset's runs before pooling",
          min = 1, max = 100, value = 50
        ),
        numericInput(NS(id, "unc_n_boot"), "Number of KDE bootstrap resamples", value = 1000)
      ),
      sidebar_section("Run", run_buttons(id, "Start_Uncertainty_batch", "Start uncertainty estimation", "cancel_Uncertainty_batch", "Stop")),
      save_section(id, "uncertainty_batch_download", "Save result of uncertainty estimation")
    ),
    task_panel("vapro", "optimize",
      ns = ns,
      vapro_sidebar(id, spec, "_vapro", "nGrid"),
      sidebar_section("Run", run_buttons(id, "Start_Vapro_Opti", "Start VAPRO optimization", "cancel_vapro", "Stop optimization")),
      save_section(id, "download_vapro", "Save result of optimization", "file_type_vapro")
    ),
    task_panel("vapro", "sensitivity",
      ns = ns,
      sensitivity_sidebar(id, "_vapro")
    ),
    task_panel("vapro", "uncertainty",
      ns = ns,
      sidebar_section(
        "Parameter",
        numericInput(NS(id, "vapro_unc_nBoot"), "Number of bootstrap replicates", value = 500)
      ),
      sidebar_section("Run", run_buttons(id, "Start_Vapro_Uncertainty", "Start uncertainty estimation", "cancel_Vapro_Uncertainty", "Stop")),
      save_section(id, "vapro_uncertainty_download", "Save result of uncertainty estimation")
    ),
    task_panel("vapro", "batch",
      ns = ns,
      vapro_sidebar(id, spec, "_vapro_batch", "nGrid_vapro_batch"),
      sidebar_section("Run", run_buttons(id, "Start_Vapro_Batch", "Start VAPRO batch analysis", "cancel_vapro_batch", "Stop analysis")),
      save_section(id, "vapro_batch_download", "Save result of VAPRO batch analysis")
    )
  )
}

status_output <- function(id, output_id) {
  verbatimTextOutput(NS(id, output_id))
}

prev_next_buttons <- function(id, prev_id, next_id, what) {
  div(
    class = "d-flex gap-2",
    actionButton(NS(id, prev_id), paste("Previous", what), icon = icon("chevron-left"), class = "btn-outline-secondary btn-sm"),
    actionButton(NS(id, next_id), paste("Next", what), icon = icon("chevron-right"), class = "btn-outline-secondary btn-sm")
  )
}

titled_card <- function(title, subtitle_id, ..., tools = NULL) {
  bslib::card(
    bslib::card_header(
      class = "d-flex justify-content-between align-items-center flex-wrap gap-2",
      div(
        span(title, class = "fw-semibold"),
        span(textOutput(subtitle_id, container = span), class = "text-muted ms-2")
      ),
      tools
    ),
    ...
  )
}

fit_result_panel <- function(id, suffix, output_id) {
  tagList(
    status_output(id, output_id),
    bslib::card(
      DT::DTOutput(NS(id, paste0("params", suffix))),
      DT::DTOutput(NS(id, paste0("metrices", suffix)))
    ),
    bslib::card(
      plotOutput(NS(id, paste0("host_dye_plot", suffix))),
      plotOutput(NS(id, paste0("signal_plot", suffix))),
      prev_next_buttons(id,
        paste0("previous_signal_plot", suffix),
        paste0("next_signal_plot", suffix),
        "signal"
      )
    )
  )
}

uncertainty_result_panel <- function(id, output_id, plot_id, table_id) {
  tagList(
    status_output(id, output_id),
    bslib::card(plotOutput(NS(id, plot_id), height = 400)),
    bslib::card(DT::DTOutput(NS(id, table_id)))
  )
}

sensitivity_result_panel <- function(id, suffix) {
  tagList(
    status_output(id, paste0("output_sense", suffix)),
    bslib::card(plotOutput(NS(id, paste0("sensi_plot", suffix))))
  )
}

pso_batch_panel <- function(id) {
  tagList(
    status_output(id, "output_Batch"),
    titled_card(
      "Batch overview — Ka (global)", NS(id, "title_batch"),
      plotOutput(NS(id, "Ka_main_plot"), height = 320),
      tools = prev_next_buttons(id, "previous_dataset", "next_dataset", "dataset")
    ),
    titled_card(
      "Dataset details — Ka & HD/D", NS(id, "dataset_label"),
      bslib::layout_columns(
        plotOutput(NS(id, "Ka_dataset_plot"), height = 380),
        plotOutput(NS(id, "hd_d_dataset_plot"), height = 380)
      )
    ),
    titled_card(
      "Signal details — Intensities", NS(id, "signal_label"),
      bslib::layout_columns(
        plotOutput(NS(id, "I_dataset_signal_plot"), height = 360),
        plotOutput(NS(id, "Signal_dataset_signal_plot"), height = 360)
      ),
      tools = prev_next_buttons(id, "previous_signal_batch", "next_signal_batch", "signal")
    )
  )
}

vapro_batch_panel <- function(id) {
  tagList(
    status_output(id, "output_Vapro_Batch"),
    titled_card(
      "Batch overview — Ka (global)", NS(id, "title_vapro_batch"),
      plotOutput(NS(id, "Ka_main_plot_vapro_batch"), height = 320),
      tools = prev_next_buttons(id, "previous_dataset_vapro_batch", "next_dataset_vapro_batch", "dataset")
    ),
    titled_card(
      "Dataset details — parameter estimates", NS(id, "dataset_label_vapro_batch"),
      DT::DTOutput(NS(id, "summary_table_vapro_batch"))
    )
  )
}

task_navset <- function(id, method, panels) {
  tasks <- METHOD_TASKS[[method]]
  navs <- Map(function(label, value) {
    bslib::nav_panel(label, value = value, panels[[value]])
  }, names(tasks), tasks)
  div(
    class = "mt-3",
    do.call(bslib::navset_pill, c(
      unname(navs),
      list(id = NS(id, task_input(method)), header = div(class = "mb-3"))
    ))
  )
}

modelMainUI <- function(id) {
  spec <- MODEL_UI_SPECS[[id]]
  bslib::nav_panel(
    spec$title,
    value = id,
    output_handler_scripts(id),
    bslib::navset_underline(
      id = NS(id, "Method"),
      bslib::nav_panel(
        "PSO",
        value = "pso",
        task_navset(id, "pso", list(
          optimize = fit_result_panel(id, "", "output"),
          sensitivity = sensitivity_result_panel(id, ""),
          uncertainty = uncertainty_result_panel(id, "output_uncertainty", "uncertainty_plot", "uncertainty_table"),
          batch = pso_batch_panel(id),
          batch_uncertainty = uncertainty_result_panel(id, "output_uncertainty_batch", "uncertainty_plot_batch", "uncertainty_table_batch")
        ))
      ),
      bslib::nav_panel(
        "VAPRO",
        value = "vapro",
        task_navset(id, "vapro", list(
          optimize = fit_result_panel(id, "_vapro", "output_vapro"),
          sensitivity = sensitivity_result_panel(id, "_vapro"),
          uncertainty = uncertainty_result_panel(id, "output_vapro_uncertainty", "vapro_uncertainty_plot", "vapro_uncertainty_table"),
          batch = vapro_batch_panel(id)
        ))
      )
    )
  )
}

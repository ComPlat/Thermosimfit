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

const_inputs <- function(id, spec) {
  inputs <- Map(function(name, label) {
    textInput(NS(id, name), label, value = "0", width = "100%")
  }, names(spec$consts), spec$consts)
  tagList(unname(inputs))
}

ka_label <- function(ka, bound) {
  HTML(sprintf("%s value %s boundary [1/M]", ka_html(ka), bound))
}

ka_bound_inputs <- function(id, spec) {
  tagList(lapply(spec$ka, function(ka) {
    tagList(
      textInput(NS(id, paste0(ka, "_lb")), ka_label(ka, "lower"), value = 10, width = "100%"),
      textInput(NS(id, paste0(ka, "_ub")), ka_label(ka, "upper"), value = 1e08, width = "100%")
    )
  }))
}

# Named like the inputs: I0_lb, I0_ub, ...
default_signal_bounds <- function(spec) {
  names <- paste0(rep(spec$signal, each = 2), c("_lb", "_ub"))
  setNames(rep(list(0, 10^8), length(spec$signal)), names)
}

signal_bound_inputs <- function(id, spec, bounds) {
  tagList(lapply(spec$signal, function(signal) {
    label <- signal_label(signal)
    lower_label <- paste0(label, " value lower boundary", signal_unit(signal))
    if (has_bound_advice(signal)) {
      lower_label <- tagList(
        lower_label,
        actionButton(NS(id, paste0("AdviceUB", signal)), NULL,
          icon = icon("circle-question"),
          class = "btn-link btn-sm p-0 ms-1"
        )
      )
    }
    tagList(
      textInput(NS(id, paste0(signal, "_lb")), lower_label, value = bounds[[paste0(signal, "_lb")]]) |>
        tagAppendAttributes(title = sprintf("Lower bound for %s. Use 0 if unknown.", label)),
      textInput(NS(id, paste0(signal, "_ub")),
        paste0(label, " value upper boundary", signal_unit(signal)),
        value = bounds[[paste0(signal, "_ub")]]
      ) |>
        tagAppendAttributes(title = sprintf("Upper bound for %s. Use 10^8 if unknown.", label))
    )
  }))
}

# The signal parameters of the complexes have a help button
has_bound_advice <- function(signal) startsWith(signal, "IH")

# The task input of the selected scope and method, see task_input()
IS_OPTIMIZE_TASK <- "input[input.Scope + '_' + input.Method + '_task'] == 'optimize'"

# Shared by PSO and VAPRO, single and batch runs
experiment_section <- function(id, spec) {
  conditionalPanel(
    condition = IS_OPTIMIZE_TASK,
    ns = NS(id),
    sidebar_section("Experiment", const_inputs(id, spec), ka_bound_inputs(id, spec))
  )
}

# Shown for the single and the batch run of one method, which share the inputs
method_run_panel <- function(id, method, ...) {
  conditionalPanel(
    condition = sprintf("input.Method == '%s' && %s", method, IS_OPTIMIZE_TASK),
    ns = NS(id),
    ...
  )
}

pso_advanced_options <- function(id) {
  bslib::accordion(
    open = FALSE,
    class = "mb-2",
    bslib::accordion_panel(
      "Advanced options",
      numericInput(NS(id, "npop"), "Number of particles", value = 40),
      numericInput(NS(id, "ngen"), "Number of generations", value = 1000),
      selectInput(NS(id, "topology"), "Topology of particle swarm",
        c("star" = "star", "random arbitrary neighberhood" = "random"),
        selected = "random", selectize = FALSE
      ),
      numericInput(NS(id, "threshold"), "Threshold of the error", value = 0.00001),
      selectInput(NS(id, "error_calc_fct"), "Function to calculate the error:", ERROR_FCTS),
      numericInput(NS(id, "Seed"), "Seed which should be set", value = NULL)
    )
  )
}

vapro_advanced_options <- function(id) {
  bslib::accordion(
    open = FALSE,
    class = "mb-2",
    bslib::accordion_panel(
      "Advanced options",
      numericInput(NS(id, "nGrid"), "Number of VAPRO grid points", value = 1000)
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

# PSO only, VAPRO profiles the I parameters out
signal_bounds_section <- function(id) {
  sidebar_section(
    tagList("Signal boundaries", help_button(NS(id, "helpButton"))),
    uiOutput(NS(id, "BOUNDS_I"))
  )
}

# scope -> method -> tasks
TASKS <- list(
  single = list(
    pso = c("Optimize" = "optimize", "Sensitivity" = "sensitivity", "Uncertainty" = "uncertainty"),
    vapro = c("Optimize" = "optimize", "Sensitivity" = "sensitivity", "Uncertainty" = "uncertainty")
  ),
  batch = list(
    pso = c("Optimize" = "optimize", "Uncertainty" = "uncertainty"),
    vapro = c("Optimize" = "optimize")
  )
)

task_input <- function(scope, method) paste(scope, method, "task", sep = "_")

task_panel <- function(scope, method, task, ...) {
  conditionalPanel(
    condition = sprintf(
      "input.Scope == '%s' && input.Method == '%s' && input.%s == '%s'",
      scope, method, task_input(scope, method), task
    ),
    ...
  )
}

# Batch is disabled by the server as long as no batch data is loaded
scope_switch <- function(id) {
  div(
    class = "d-flex align-items-center flex-wrap gap-3 border rounded bg-light px-3 pt-2 mb-3 scope-switch",
    radioButtons(NS(id, "Scope"), NULL,
      choices = c("Single dataset" = "single", "Batch (all datasets)" = "batch"),
      inline = TRUE
    ),
    span(textOutput(NS(id, "scope_label"), container = span), class = "fw-semibold text-primary mb-2")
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
  spec <- MODEL_SPECS[[id]]
  ns <- NS(id)
  conditionalPanel(
    condition = sprintf("input.Sidebar == '%s'", id),
    experiment_section(id, spec),
    method_run_panel(id, "pso", signal_bounds_section(id), pso_advanced_options(id)),
    method_run_panel(id, "vapro", vapro_advanced_options(id)),
    task_panel("single", "pso", "optimize",
      ns = ns,
      sidebar_section("Run", run_buttons(id, "Start_Opti", "Start optimization", "cancel", "Stop optimization")),
      save_section(id, "download", "Save result of optimization", "file_type")
    ),
    task_panel("single", "pso", "sensitivity",
      ns = ns,
      sensitivity_sidebar(id, "")
    ),
    task_panel("single", "pso", "uncertainty",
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
    task_panel("batch", "pso", "optimize",
      ns = ns,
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
    task_panel("batch", "pso", "uncertainty",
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
    task_panel("single", "vapro", "optimize",
      ns = ns,
      sidebar_section("Run", run_buttons(id, "Start_Vapro_Opti", "Start VAPRO optimization", "cancel_vapro", "Stop optimization")),
      save_section(id, "download_vapro", "Save result of optimization", "file_type_vapro")
    ),
    task_panel("single", "vapro", "sensitivity",
      ns = ns,
      sensitivity_sidebar(id, "_vapro")
    ),
    task_panel("single", "vapro", "uncertainty",
      ns = ns,
      sidebar_section(
        "Parameter",
        numericInput(NS(id, "vapro_unc_nBoot"), "Number of bootstrap replicates", value = 500)
      ),
      sidebar_section("Run", run_buttons(id, "Start_Vapro_Uncertainty", "Start uncertainty estimation", "cancel_Vapro_Uncertainty", "Stop")),
      save_section(id, "vapro_uncertainty_download", "Save result of uncertainty estimation")
    ),
    task_panel("batch", "vapro", "optimize",
      ns = ns,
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
      paste("Dataset details — Ka &", paste(toupper(MODEL_SPECS[[id]]$species), collapse = "/")),
      NS(id, "dataset_label"),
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

task_navset <- function(id, scope, method, panels) {
  tasks <- TASKS[[scope]][[method]]
  navs <- Map(function(label, value) {
    bslib::nav_panel(label, value = value, panels[[value]])
  }, names(tasks), tasks)
  conditionalPanel(
    condition = sprintf("input.Scope == '%s'", scope),
    ns = NS(id),
    # The panel itself has display: contents, which ignores margins
    div(
      class = "mt-3",
      do.call(bslib::navset_pill, c(
        unname(navs),
        list(id = NS(id, task_input(scope, method)), header = div(class = "mb-3"))
      ))
    )
  )
}

modelMainUI <- function(id) {
  spec <- MODEL_SPECS[[id]]
  bslib::nav_panel(
    spec$title,
    value = id,
    output_handler_scripts(id),
    scope_switch(id),
    bslib::navset_underline(
      id = NS(id, "Method"),
      bslib::nav_panel(
        "PSO",
        value = "pso",
        task_navset(id, "single", "pso", list(
          optimize = fit_result_panel(id, "", "output"),
          sensitivity = sensitivity_result_panel(id, ""),
          uncertainty = uncertainty_result_panel(id, "output_uncertainty", "uncertainty_plot", "uncertainty_table")
        )),
        task_navset(id, "batch", "pso", list(
          optimize = pso_batch_panel(id),
          uncertainty = uncertainty_result_panel(id, "output_uncertainty_batch", "uncertainty_plot_batch", "uncertainty_table_batch")
        ))
      ),
      bslib::nav_panel(
        "VAPRO",
        value = "vapro",
        task_navset(id, "single", "vapro", list(
          optimize = fit_result_panel(id, "_vapro", "output_vapro"),
          sensitivity = sensitivity_result_panel(id, "_vapro"),
          uncertainty = uncertainty_result_panel(id, "output_vapro_uncertainty", "vapro_uncertainty_plot", "vapro_uncertainty_table")
        )),
        task_navset(id, "batch", "vapro", list(
          optimize = vapro_batch_panel(id)
        ))
      )
    )
  )
}

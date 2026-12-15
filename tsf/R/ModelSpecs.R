conc_label <- function(what) paste0(what, " conc. [M]")
ka_hd_label <- HTML("K<sub>a</sub>(HD) [1/M]")

# Everything which differs between the models
#   title:       tab of the app
#   case:        name of the model in the backend
#   export_name: name of the model in the saved files and in the ELN
#   titrated:    what is varied, the first column of the data
#   consts:      known constants, in the order of the additional parameters
#   ka:          fitted binding constants
#   signal:      fitted signal parameters, they exist once per signal
#   species:     what the signal parameters after I0 are multiplied with, in
#                the same order: signal = I0 + IHD * hd + ID * d
# The fitted parameters are ordered: ka, signal (signal 1), signal (signal 2), ...
#
# A new model also needs its equations in solve_species() and its compiled
# functions in pso_a2a_spec() and vapro_a2a_spec().
MODEL_SPECS <- list(
  HG = list(
    title = "DBA (const. host)",
    case = "dba_host_const",
    export_name = "DBA (Host constant)",
    titrated = "Dye",
    consts = list(H0 = conc_label("Host")),
    ka = "kHD",
    signal = c("I0", "IHD", "ID"),
    species = c("hd", "d")
  ),
  DBA = list(
    title = "DBA (const. dye)",
    case = "dba_dye_const",
    export_name = "DBA (Dye constant)",
    titrated = "Host",
    consts = list(D0 = conc_label("Dye")),
    ka = "kHD",
    signal = c("I0", "IHD", "ID"),
    species = c("hd", "d")
  ),
  GDA = list(
    title = "GDA",
    case = "gda",
    export_name = "GDA",
    titrated = "Dye",
    consts = list(H0 = conc_label("Host"), G0 = conc_label("Guest"), kHD = ka_hd_label),
    ka = "kHG",
    signal = c("I0", "IHD", "ID"),
    species = c("hd", "d")
  ),
  IDA = list(
    title = "IDA",
    case = "ida",
    export_name = "IDA",
    titrated = "Guest",
    consts = list(H0 = conc_label("Host"), D0 = conc_label("Dye"), kHD = ka_hd_label),
    ka = "kHG",
    signal = c("I0", "IHD", "ID"),
    species = c("hd", "d")
  )
)

# The simulated species have this order in tables and plots
SPECIES <- list(
  d = list(column = "free Dye simulated [M]", axis = "Dye [M]"),
  hd = list(column = "Host-Dye simulated [M]", axis = "Host-Dye [M]")
)

# env: name in the environment of the loss functions
CONSTS <- list(
  H0 = list(column = "Host [M]", env = "h0"),
  D0 = list(column = "Dye [M]", env = "d0"),
  G0 = list(column = "Guest [M]", env = "ga0"),
  kHD = list(column = "Ka(HD) [1/M]", env = "kd")
)

TITRATED_ENV_NAMES <- c(Dye = "dye", Host = "host", Guest = "ga")

model_cases <- function() vapply(MODEL_SPECS, function(spec) spec$case, character(1), USE.NAMES = FALSE)

model_spec <- function(case) MODEL_SPECS[[match(case, model_cases())]]

check_case <- function(case) {
  if (!is.character(case)) {
    stop("case has to be of type character")
  }
  if (length(case) != 1 || !(case %in% model_cases())) {
    stop(paste("case has to be one of:", paste(model_cases(), collapse = ", ")))
  }
}

check_n_additional_parameters <- function(case, additionalParameters) {
  n <- length(model_spec(case)$consts)
  if (length(additionalParameters) != n) {
    stop(sprintf("additionalParameters have to be of length %d", n))
  }
}

# Number of parameters fitted by PSO, VAPRO only searches ka
n_fit_params <- function(spec, n_sigs = 1L) length(spec$ka) + n_sigs * length(spec$signal)

# "kHD" -> "Ka(HD)", other names such as "K1" stay as they are
ka_html <- function(ka) sub("^k(.+)$", "K<sub>a</sub>(\\1)", ka)

ka_names <- function(spec) paste(sub("^k(.+)$", "Ka(\\1)", spec$ka), "[1/M]")

# Headers of the Ka columns in the result tables of the app
ka_column_names <- function(spec) paste(ka_html(spec$ka), "[1/M]")

# "IHD" -> "I(HD)"
signal_label <- function(signal) sub("^I(.+)$", "I(\\1)", signal)

# I0 is the only signal parameter which is not multiplied with a concentration
signal_unit <- function(signal) ifelse(signal == "I0", "", " [1/M]")

signal_names <- function(spec) paste0(signal_label(spec$signal), signal_unit(spec$signal))

titrated_column <- function(spec) sprintf("total %s measured [M]", spec$titrated)

species_order <- function(spec) intersect(names(SPECIES), spec$species)

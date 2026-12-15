conc_label <- function(what) paste0(what, " conc. [M]")
ka_hd_label <- HTML("K<sub>a</sub>(HD) [1/M]")

# Everything which differs between the models
#   title:       tab of the app
#   case:        name of the model in the backend
#   export_name: name of the model in the saved files and in the ELN
#   consts:      known constants, in the order of the additional parameters
#   ka:          fitted binding constants
#   signal:      fitted signal parameters, they exist once per signal
# The fitted parameters are ordered: ka, signal (signal 1), signal (signal 2), ...
MODEL_SPECS <- list(
  HG = list(
    title = "DBA (const. host)",
    case = "dba_host_const",
    export_name = "DBA (Host constant)",
    consts = list(H0 = conc_label("Host")),
    ka = "kHD",
    signal = c("I0", "IHD", "ID")
  ),
  DBA = list(
    title = "DBA (const. dye)",
    case = "dba_dye_const",
    export_name = "DBA (Dye constant)",
    consts = list(D0 = conc_label("Dye")),
    ka = "kHD",
    signal = c("I0", "IHD", "ID")
  ),
  GDA = list(
    title = "GDA",
    case = "gda",
    export_name = "GDA",
    consts = list(H0 = conc_label("Host"), G0 = conc_label("Guest"), kHD = ka_hd_label),
    ka = "kHG",
    signal = c("I0", "IHD", "ID")
  ),
  IDA = list(
    title = "IDA",
    case = "ida",
    export_name = "IDA",
    consts = list(H0 = conc_label("Host"), D0 = conc_label("Dye"), kHD = ka_hd_label),
    ka = "kHG",
    signal = c("I0", "IHD", "ID")
  )
)

# "kHD" -> "Ka(HD)", other names such as "K1" stay as they are
ka_html <- function(ka) sub("^k(.+)$", "K<sub>a</sub>(\\1)", ka)

# Headers of the Ka columns in the result tables of the app
ka_column_names <- function(spec) paste(ka_html(spec$ka), "[1/M]")

# "IHD" -> "I(HD)"
signal_label <- function(signal) sub("^I(.+)$", "I(\\1)", signal)

# I0 is the only signal parameter which is not multiplied with a concentration
signal_unit <- function(signal) ifelse(signal == "I0", "", " [1/M]")

SAVE_BUTTON_IDS <- c(
  "download", "download_vapro", "sensi_download", "sensi_download_vapro",
  "batch_download", "vapro_batch_download", "uncertainty_download",
  "uncertainty_batch_download", "vapro_uncertainty_download"
)

# Download button; replaced by "send all results" when the data came from the ELN
save_button <- function(id, button, label) {
  ns <- NS(id)
  div(
    class = "d-flex flex-column gap-2",
    conditionalPanel("!output.from_eln", ns = ns,
      downloadButton(ns(button), label, class = "w-100")
    ),
    conditionalPanel("output.from_eln", ns = ns,
      actionButton(ns(paste0(button, "_eln")), "Send all results to ELN", icon = icon("upload"), class = "w-100")
    )
  )
}

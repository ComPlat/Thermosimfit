dotSize <- function() {
  return(0.5)
}

lineSize <- function() {
  return(0.5)
}

baseSize <- function() {
  return(14)
}

tsf_plot_theme <- function(base_size = baseSize()) {
  theme_bw(base_size = base_size) +
    theme(
      plot.title = element_text(face = "bold"),
      axis.title = element_text(face = "bold"),
      strip.text = element_text(face = "bold"),
      legend.position = "bottom"
    )
}

hide_x_axis <- function() {
  theme(
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank()
  )
}

plotStatesBatch <- function(list, case) {
  spec <- model_spec(case)
  x_col <- titrated_column(spec)

  list <- list[["states"]]
  df <- Reduce(rbind, list)
  # besides the signals: titrated, species, repetition and dataset
  nsigs <- (ncol(df) - 3L - length(spec$species)) / 2L
  dataset_col <- ncol(df)
  repetion_col <- ncol(df) - 1L
  lapply(unique(df$dataset), function(i) {
    sub <- df[df$dataset == i, ]
    lapply(2:(nsigs + 1), function(s) {
      subsub <- sub[, c(1, s, s + nsigs, repetion_col, dataset_col)]
      ym_col <- names(subsub)[2]
      yis_col <- names(subsub)[3]
      p <- ggplot(data = subsub) +
        geom_boxplot(data = subsub,
          aes(x = .data[[x_col]], y = .data[[yis_col]], group = .data[[x_col]], fill = "Signal in silico")) +
        geom_point(data = subsub,
          aes(x = .data[[x_col]], .data[[ym_col]], colour = "Signal measured")) +
        scale_colour_manual(values = c("Signal measured" = "black"), name = NULL) +
        tsf_plot_theme() +
        guides(colour = guide_legend(title = NULL), fill = guide_legend(title = NULL)) +
        labs(title = sprintf("Dataset Nr.%s, Sig. Nr.%s", i, s - 1))
      add_axis_labels(p, case, "Signal [a.u]")
    })
  })
}

plotIParamsBatch <- function(list, case) {
  spec <- model_spec(case)
  list <- list[["params"]]
  df <- Reduce(rbind, list)
  # besides the signal parameters: ka, repetition and dataset
  i_inds <- (length(spec$ka) + 1L):(ncol(df) - 2L)
  lapply(unique(df$dataset), function(i) {
    sub <- df[df$dataset == i, ]
    sub <- sub[, i_inds]
    inds <- split(seq_len(ncol(sub)), ceiling(seq_along(sub) / length(spec$signal)))
    subs <- lapply(inds, function(i) sub[, i, drop = FALSE])
    lapply(subs, function(s) {
      sig <- names(s)[[1]]
      sig <- gsub(".*(Nr\\.?[0-9]+).*", "\\1", sig)
      title <- paste0("Dataset Nr.", i, " Signal ", sig)
      names(s) <- signal_names(spec)
      s <- stack(s)
      ggplot(data = s) +
        geom_boxplot(aes(y = values, group = 1L)) +
        labs(title = title, x = NULL, y = NULL) +
        facet_wrap(~ ind, scales = "free") +
        tsf_plot_theme() +
        hide_x_axis()
    })
  })
}

plotKaBatch <- function(list, case) {
  list <- list[["params"]]
  df <- Reduce(rbind, list)
  # One plot per binding constant, side by side
  ka_plot <- function(df, title) {
    plots <- lapply(ka_names(model_spec(case)), function(ka) {
      ggplot() +
        geom_boxplot(data = df, aes(y = .data[[ka]])) +
        labs(title = title) +
        tsf_plot_theme() +
        hide_x_axis()
    })
    Reduce(`+`, plots)
  }
  ps <- list()
  ps[[1]] <- ka_plot(df, "All datasets")
  ps[[2]] <- lapply(unique(df$dataset), function(i) {
    ka_plot(df[df$dataset == i, ], sprintf("Dataset Nr.%s", i))
  })
  ps
}

plotMetricesBatch <- function(list) {
  list <- list[["metrices"]]
  df <- Reduce(rbind, list)
  nsigs <- length(unique(df[["Signal"]]))
  lapply(unique(df$dataset), function(d) {
    sub <- df[df$dataset == d, ]
    lapply(seq_len(nsigs), function(s) {
      subsub <- sub[sub$Signal == s,]
      title <- paste0("Sig. Nr.", s)
      subsub <- stack(subsub[, 1:4])
      ggplot(data = subsub, aes(y = values)) +
        geom_boxplot() +
        facet_wrap(~ ind, scales = "free") +
        labs(title = title) +
        tsf_plot_theme() +
        hide_x_axis()
    })
  })
}

# One plot per species, side by side
plotSpeciesBatch <- function(list, case) {
  spec <- model_spec(case)
  x_col <- titrated_column(spec)
  list <- list[["states"]]
  df <- Reduce(rbind, list)
  lapply(unique(df$dataset), function(i) {
    sub <- df[df$dataset == i, ]
    plots <- lapply(SPECIES[species_order(spec)], function(species) {
      ggplot() +
        geom_boxplot(data = sub, aes(x = .data[[x_col]],
          y = .data[[species$column]],
          group = .data[[x_col]])) +
        labs(title = sprintf("Dataset Nr.%s", i))
    })
    Reduce(`+`, plots) & tsf_plot_theme()
  })
}

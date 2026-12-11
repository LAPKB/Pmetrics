# Use menu item Code -> Jump To... for rapid navigation
# Keyboard Option+Command+O (Mac) or Alt+O (Windows) to fold all

# R6 ----------------------------------------------------------------

#' @title Pmetrics Run Cycle Information
#'
#' @description
#' `r lifecycle::badge("stable")`
#'
#' Contains the cycle information after a run.
#'
#' @details
#' The [PM_cycle] object is both a data field within a [PM_result], and itself an R6 object
#' comprising data fields and associated methods suitable for analysis and plotting of
#' cycle information generated during the run.
#'
#' Because [PM_cycle] objects are automatically added to the [PM_result] at the end of a
#' successful run, it is generally not necessary for users to generate [PM_cycle] objects
#' themselves.
#'
#' The main results are contained in the `$data` field,
#' and it is this field which is passed to the `$plot` and `$summary` methods.
#' You can use this `$data` field for custom manipulations, e.g. `last <- run1$cycle$data$aic |> tail(1)`.
#' This will report the last cycle aic.
#' If you are unfamiliar with the base R `|>` pipe function, type `help("|>")`
#' into the R console for documentation and examples.
#'
#' To provide a more traditional experience in R,
#' the `$data` field is also separated by list items into the other data fields within the R6 object,
#' e.g. `mean` or `gamlam`. This
#' allows you to access them in an S3 way, e.g. `run1$cycle$mean` if `run1` is a
#' [PM_result] object.
#'
#' @author Michael Neely, Julian Otalvaro
#' @export

PM_cycle <- R6::R6Class(
  "PM_cycle",
  public = list(
    #' @field data A list with the following elements, which can also be extracted by name.
    #' e.e. `run1$cycle$objective`, which is equivalent to `run1$cycle$data$objective`.
    #' **names** Vector of names of the random parameters
    #' **objective** A tibble of -2*Log-likelihood, AIC and BIC at each cycle
    #' **gamlam** A tibble of cycle number and gamma or lambda at each cycle for each output equation
    #' **mean** A tibble of cycle number and the mean of each random parameter at each cycle, normalized to initial mean
    #' **median** A tibble of cycle number and the median of each random parameter at each cycle, normalized to initial median
    #' **sd** A tibble of cycle number and the standard deviation of each random parameter at each cycle, normalized to initial standard deviation
    #' **status** Status of the last cycle: "Converged", "Maximum cycles reached", or "Posterior".
    data = NULL,
    #' @description
    #' Create new object populated with  cycle information
    #' @details
    #' Creation of new `PM_cycle` object is automatic and not generally necessary
    #' for the user to do.
    #' @param PMdata include `r template("PMdata")`.
    #' @param path include `r template("path")`.
    #' @param ... Not currently used.

    initialize = function(PMdata = NULL, path = ".", ...) {
      self$data <- private$make(PMdata, path)
    },
    #' @description
    #' Plot method
    #' @details
    #' See [plot.PM_cycle].
    #' @param ... Arguments passed to [plot.PM_cycle]
    plot = function(...) {
      plot.PM_cycle(self, ...)
    },
    #' @description
    #' Summary method
    #' @details
    #' See [summary.PM_cycle].
    #' @param ... Arguments passed to [summary.PM_cycle]
    summary = function(...) {
      summary.PM_cycle(self, ...)
    },
    #' @description
    #' Print method
    #' @details
    #' Prints the last cycle summary information.
    print = function() {
      print(summary.PM_cycle(self))
    }
  ), # end public
  active = list(
    #' @field names Vector of names of the random parameters
    names = function() {
      self$data$names
    },
    #' @field objective A tibble of -2*Log-likelihood, AIC and BIC at each cycle
    objective = function() {
      self$data$objective
    },
    #' @field gamlam A tibble of cycle number and gamma or lambda at each cycle for each output equation
    gamlam = function() {
      self$data$gamlam
    },
    #' @field mean A tibble of cycle number and the mean of each random parameter
    #' at each cycle, normalized to initial mean
    mean = function() {
      self$data$mean
    },
    #' @field median A tibble of cycle number and the median of each random
    #' parameter at each cycle,  normalized to initial median
    median = function() {
      self$data$median
    },
    #' @field sd A tibble of cycle number and the standard deviation of each random parameter
    #' at each cycle,  normalized to initial standard deviation
    sd = function() {
      self$data$sd
    },
    #' @field status Status of the last cycle: "Converged", "Maximum cycles reached", or "Posterior"
    status = function() {
      self$data$status
    }
  ), # end active
  private = list(
    make = function(data, path) {
      if (file.exists(file.path(path, "cycles.csv"))) {
        raw <- readr::read_csv(file = file.path(path, "cycles.csv"), show_col_types = FALSE)
        if (nrow(raw) == 0) { # posterior
          raw <- data.frame(cycle = 0, status = "Posterior")
          write.csv(raw, file.path(path, "cycles.csv"), row.names = FALSE)
        }
      } else if (inherits(data, "PM_cycle") & !is.null(data$data)) { # file not there, and already PM_cycle
        upgraded_data <- PM_upgrade(data$data)
        class(upgraded_data) <- c("PM_cycle_data", "list")
        return(upgraded_data)
      } else {
        cli::cli_warn(c(
          "!" = "Unable to generate cycle information.",
          "i" = "{.file {file.path(path, 'cycles.csv')}} does not exist, and result does not have valid {.code PM_cycle} object."
        ))
        return(NULL)
      }


      if (file.exists(file.path(path, "pred.csv"))) {
        op_raw <- pm_read_pred_csv(file.path(path, "pred.csv")) # in PM_op.R
        # Legacy results named gamma/lambda columns by 0-based output slot.
        legacy <- isTRUE(attr(op_raw, "legacy"))
        op_raw <- op_raw |> filter(!is.na(obs))
      } else if (inherits(data, "PM_cycle")) { # file not there, and already PM_op
        upgraded_data <- PM_upgrade(data$data)
        class(upgraded_data) <- c("PM_cycle_data", "list")
        return(upgraded_data)
      } else {
        cli::cli_warn(c(
          "!" = "Unable to generate cycle information.",
          "i" = "{.file {file.path(path, 'pred.csv')}} does not exist, and result does not have valid {.code PM_cycle} object."
        ))
        return(NULL)
      }


      if (file.exists(file.path(path, "settings.json"))) {
        config <- jsonlite::fromJSON(file.path(path, "settings.json"))
        # Read error models unsimplified, so a legacy slot-indexed array stays an
        # unnamed list rather than being collapsed into a data frame.
        error_models <- jsonlite::read_json(file.path(path, "settings.json"))$errormodels$models
      } else if (inherits(data, "PM_cycle") & !is.null(data$data)) { # file not there, and already PM_op
        upgraded_data <- PM_upgrade(data$data)
        class(upgraded_data) <- c("PM_cycle_data", "list")
        return(upgraded_data)
      } else {
        cli::cli_warn(c(
          "!" = "Unable to generate cycle information.",
          "i" = "{.file {file.path(path, 'settings.json')}} does not exist, and result does not have valid {.code PM_cycle} object."
        ))
        return(NULL)
      }

      # Run was a posterior
      if (raw$status[1] == "Posterior") {
        res <- list(
          names = config$parameters$parameters$name,
          objective = tibble(cycle = 0, neg2ll = NA, aic = NA, bic = NA),
          gamlam = NA,
          mean = NA,
          sd = NA,
          median = NA,
          status = "Posterior"
        )
        class(res) <- c("PM_cycle_data", "list")
        return(res)
      }


      # Parameter statistics are `<parameter>.mean/.median/.sd`, picked by the
      # declared parameter names, so a parameter called `gamlam` is kept and
      # its columns are not mistaken for gamma/lambda.
      param_names <- config$parameters$parameters$name
      stat_cols <- intersect(
        paste0(rep(param_names, each = 3), c(".mean", ".median", ".sd")),
        names(raw)
      )
      cycle_data <- raw |>
        pivot_longer(cols = dplyr::all_of(stat_cols)) |>
        separate_wider_delim(name, delim = ".", names = c("parameter", "statistic"))

      num_params <- nrow((config$parameters$parameters))

      # For a posterior-only (POSTPROB) run, PMcore writes the log-likelihood
      # in the cycle-0 `neg2ll` column, not -2 times it, so it is put on the
      # same scale as the cycles of a normal run before AIC and BIC.
      if (nrow(raw) > 0 && all(raw$cycle == 0)) {
        raw$neg2ll <- -2 * raw$neg2ll
      }
      aic <- 2 * num_params + raw$neg2ll
      names(aic) <- raw$cycle
      bic <- num_params * log(length(unique(op_raw$id))) + raw$neg2ll
      names(bic) <- raw$cycle

      mean <- cycle_data |>
        filter(statistic == "mean") |>
        select(cycle, value, parameter) |>
        pivot_wider(names_from = parameter, values_from = value) |>
        arrange(cycle) |>
        mutate(across(.cols = -cycle, .fns = function(x) {
          x / dplyr::first(x)
        }))

      sd <- cycle_data |>
        filter(statistic == "sd") |>
        select(cycle, value, parameter) |>
        pivot_wider(names_from = parameter, values_from = value) |>
        arrange(cycle) |>
        mutate(across(.cols = -cycle, .fns = function(x) {
          x / dplyr::first(x)
        }))

      median <- cycle_data |>
        filter(statistic == "median") |>
        select(cycle, value, parameter) |>
        pivot_wider(names_from = parameter, values_from = value) |>
        arrange(cycle) |>
        mutate(across(.cols = -cycle, .fns = function(x) {
          x / dplyr::first(x)
        }))

      observed_outeq <- unique(op_raw$outeq)

      # gamlam
      model_types <- decode_error_model_rows(error_models, op_raw$outeq) |>
        dplyr::filter(.data$outeq %in% observed_outeq) |>
        dplyr::select(outeq, type)

      gamlam_cols <- setdiff(grep("^gamlam(\\.|$)", names(raw), value = TRUE), stat_cols)
      if (length(gamlam_cols) == 0) {
        gamlam <- tibble::tibble(
          cycle = numeric(),
          value = numeric(),
          outeq = character(),
          type = character()
        )
      } else {
        # Columns are `gamlam.<output label>`, written in key order rather than
        # model order, so they are matched to outputs by name, never by position.
        gamlam <- raw |>
          select(cycle, all_of(gamlam_cols)) |>
          pivot_longer(cols = -cycle, names_to = "outeq", values_to = "value")
        if (identical(gamlam_cols, "gamlam")) {
          # Oldest results: a single value shared by all outputs.
          gamlam <- gamlam |>
            select(-outeq) |>
            tidyr::crossing(outeq = model_types$outeq)
        } else {
          gamlam <- gamlam |>
            mutate(outeq = sub("^gamlam\\.", "", outeq))
          if (legacy) {
            # Before PMcore 0.30, gamlam.<k> named the 0-based output slot.
            gamlam$outeq <- pm_label_col(suppressWarnings(as.numeric(gamlam$outeq)) + 1)
          }
        }
        gamlam <- gamlam |>
          dplyr::inner_join(model_types, by = "outeq") |>
          arrange(cycle, match(outeq, pm_sort_labels(outeq))) |>
          select(cycle, value, outeq, type)
      }


      status <- tail(cycle_data$status, 1)
      # PMcore 0.30 writes a cycle-0 row for a posterior-only (POSTPROB) run.
      # It has a likelihood but no cycles, so it is reported as a posterior.
      if (nrow(raw) > 0 && all(raw$cycle == 0)) {
        status <- "Posterior"
      }

      res <- list(
        names = config$parameters$parameters$name,
        objective = raw |> select(cycle, neg2ll) |> mutate(aic = aic, bic = bic),
        gamlam = gamlam,
        mean = mean,
        sd = sd,
        median = median,
        status = status
      )
      class(res) <- c("PM_cycle_data", "list")
      return(res)
    }
  ) # end private
) # end R6

# PLOT --------------------------------------------------------------------

#' @title Plot Cycle Information
#' @description
#' `r lifecycle::badge("stable")`
#'
#' Plot PM_cycle objects. These objects are created by as part of a [PM_result] object
#' when [PM_load] is run.
#'
#' @method plot PM_cycle
#' @param x The name of a [PM_cycle]  object, e.g. `NPex$cycle`.
#' @param line `r template("line")` Default = `list(color = "dodgerblue", width = 2, dash = "solid")`.
#' **Note** The width will apply to all plots, but `color` and `dash` will only apply
#' to the first three plots (log-likelihood, AIC, gamma/lambda). Use `colors` and `linetypes`
#' below to control the appearance
#' of the line traces for the normalized plots, because each of those traces is mapped to
#' a parameter.
#' @param marker `r template("marker")` Here, the observation controlled is the value of a given
#' trace at a specific cycle number. Default = `list(symbol = "circle", color = "dodgerblue", size = 4)`.
#' **Note** the marker color for the normalized parameter value plots will be controlled by the `colors`
#' parameter below, but size and symbol will apply to all plots.
#' @param colors to use for normalized parameter value line traces. This can be a palette or a vector of colors.
#' For accepted palette names see `RColorBrewer::brewer.pal.info`. Examples include
#' "BrBG", or "Set2". An example vector could be `c("red", "green", "blue")`. It is not
#' necessary to specify the same number of colors parameters to be plotted, as colors
#' will be interpolated to generate the correct number. The default when `color`
#' is not specified is the "Set2" palette.
#' @param linetypes to use for normalized parameter value line traces.
#' See `plotly::schema()`, traces > scatter >
#' attributes > line > dash > values.
#' An example vector could be `c("solid", "dash", "longdash")`. It is not
#' necessary to specify the same number of linetype parameters to be plotted, as they
#' will be recycled to generate the correct number. The default when `linetypes`
#' is not specified is "solid".
#' @param omit Decimal between 0 and 1 specifying the proportion of "burn-in" cycles to omit from the plots.  If missing,
#' the first 20% will be omitted.
#' @param grid `r template("grid")`
#' @param xlab Controls the formatting of the x-axis label. The text is fixed by the function and cannot be altered.
#' Use the plotly `plotly::schema()` command in the console and navigate
#' to layout > layoutAttributes > xaxis > title to see the ways to customize
#' this axis label.
#' In addition to the plotly attributes, a custom Pmetrics attribute `bold`
#' may be included as a list element, either on its own or within the font
#' list. The default for `bold` is `TRUE`.<br>
#' <br>
#' Examples:
#' \itemize{
#' \item{`xlab = list(bold = F, font = list(color = "red", family = "Arial", size = 10))`}
#' \item{`xlab = list(font = list(bold = T))`}
#' }
#' @param ylab Format for y-axis label.
#' This argument maps to the the yaxis title element of the layout object in plotly.
#' See `xlab` for details. If `xlab` is specified as a list with formatting,
#' then the formatting for the
#' `xlab` will be applied to the `ylab`. To format `ylab` independently,
#' specify a formatting list as for `xlab`.
#' @param print If `TRUE`, will print the plotly object and return it. If `FALSE`, will only return the plotly object.
#' @param \dots Additional R plotting parameters.
#' @return Plots a panel with the following windows: -2 times the log-likelihood at each cycle, gamma/lambda at
#' each cycle; Akaike Information Criterion at each cyle and Bayesian (Schwartz) Information Criterion
#' at each cycle, the mean parameter values at each cycle (normalized to starting values); the normalized
#' standard deviation of the population distribution for each parameter at each cycle; and
#' the normalized median parameter values at each cycle.
#' @author Michael Neely
#' @seealso [PM_result], [schema]
#' @export
#' @examples
#' \dontrun{
#' NPex$cycle$plot()
#' NPex$cycle$plot(omit = 0, marker = list(symbol = "cross"), line = list(width = 1))
#' NPex$cycle$plot(
#'   linetypes = "dash", colors = "Blues", marker = list(size = 1),
#'   line = list(width = 3)
#' )
#' NPex$cycle$plot(
#'   grid = FALSE,
#'   xlab = list(bold = FALSE, font = list(color = "red", family = "Arial", size = 10))
#' )
#' }

#' @family PMplots

plot.PM_cycle <- function(
  x,
  line = TRUE,
  marker = TRUE,
  colors,
  linetypes,
  omit,
  grid = TRUE,
  xlab, ylab,
  print = TRUE,
  ...
) {
  if (inherits(x, "PM_cycle")) {
    data <- x$data
  } else {
    data <- x
  }
  if (data$status == "Posterior") {
    cli::cli_inform(c(
      "i" = "Posterior run, no cycles."
    ))
    return(invisible(NULL))
  }

  # housekeeping

  nvar <- if (inherits(data$mean, "matrix")) {
    ncol(data$mean)
  } else {
    ncol(data$mean |> select(-cycle))
  }

  line <- amendLine(line, default = list(color = "dodgerblue", width = 2))
  marker <- amendMarker(marker, default = list(
    symbol = "circle",
    color = "dodgerblue",
    size = 4, line = list(width = 0)
  ))

  if (missing(colors)) {
    colors <- "Set2"
  } else {
    palettes <- getPalettes() # in plotly_Utils
    if (length(colors) == 1 && !colors %in% palettes) {
      colors <- rep(colors, nvar) # ensure long enough
    }
  }

  if (missing(linetypes)) {
    linetypes <- "solid"
  } else {
    linetypes <- rep(linetypes, nvar) # ensure long enough
    if (length(linetypes) > 6) {
      cli::cli_warn(c(
        "!" = "Plotly supports a maximum of 6 linetypes.",
        "i" = "Using first 6 linetypes."
      ))
      linetypes <- linetypes[1:6]
    }
  }

  # process dots
  layout <- amendDots(list(...))

  # legend - not needed for this function
  layout <- modifyList(layout, list(showlegend = F))

  # grid
  layout$xaxis <- setGrid(layout$xaxis, grid)
  layout$yaxis <- setGrid(layout$yaxis, grid)

  # axis label formatting if needed
  xlab <- if (missing(xlab)) {
    "Cycle Number"
  } else {
    modifyList(xlab, list(text = "Cycle Number"))
  }
  ylab <- if (missing(ylab)) {
    ""
  } else {
    modifyList(ylab, list(text = ""))
  }

  layout$xaxis$title <- amendTitle(xlab)
  if (is.character(ylab)) {
    layout$yaxis$title <- amendTitle(ylab, layout$xaxis$title$font)
  } else {
    layout$yaxis$title <- amendTitle(ylab)
  }


  numcycles <- nrow(data$mean)
  if (missing(omit)) {
    omit <- floor(0.2 * numcycles)
  } else {
    omit <- floor(omit * numcycles)
  }
  if (omit == 0) omit <- 1

  include <- omit:numcycles

  # if (length(data$cycnum) == 0) {
  #   cycnum <- include
  # } else {
  #   cycnum <- data$cycnum[include]
  # }
  #

  # LL
  graph_data <- data$objective[include, ]

  layout$yaxis$title$text <- ifelse(layout$yaxis$title$font$bold,
    "<b>-2 * Log-Likelihood</b>",
    "-2 * Log-Likelihood"
  )
  p1 <- graph_data |>
    plotly::plot_ly(
      x = ~cycle, y = ~neg2ll,
      type = "scatter",
      mode = "markers+lines",
      line = line,
      marker = marker,
      showlegend = FALSE,
      hovertemplate = "Cycle: %{x:i}<br>-2*LL: %{y:.3f}<extra></extra>"
    ) |>
    layout(
      xaxis = layout$xaxis,
      yaxis = layout$yaxis
    )

  # AIC/BIC


  layout$yaxis$title$text <- ifelse(layout$yaxis$title$font$bold,
    "<b>AIC/BIC</b>",
    "AIC/BIC"
  )

  p2 <- graph_data |>
    select(-neg2ll) |>
    pivot_longer(cols = -cycle, names_to = "type", values_to = "value") |>
    plotly::plot_ly(
      x = ~cycle, y = ~value, type = "scatter", mode = "lines+markers",
      color = ~type,
      colors = colors,
      line = list(width = line$width),
      linetype = ~type,
      linetypes = linetypes,
      text = ~ toupper(type),
      marker = list(size = marker$size, symbol = marker$symbol),
      hovertemplate = "Cycle: %{x:i}<br>%{text}: %{y:.3f}<extra></extra>",
      showlegend = FALSE
    ) |>
    layout(
      xaxis = layout$xaxis,
      yaxis = layout$yaxis
    )

  # gamma/lambda
  layout$yaxis$title$text <- ifelse(layout$yaxis$title$font$bold,
    "<b>Gamma/Lambda</b>",
    "Gamma/Lambda"
  )

  # amend older versions of gamma if needed
  if (is.matrix(data$gamlam)) {
    # Older PM_cycle objects stored gamlam as a matrix. Reconstruct a tidy
    # tibble for plotting here using fields available on `data` rather than
    # relying on `raw`, `n_out` or `n_cyc` which are not in scope.
    gamlam_mat <- data$gamlam
    n_cyc_local <- nrow(gamlam_mat)
    n_out_local <- ncol(gamlam_mat)

    coln <- colnames(gamlam_mat)
    if (is.null(coln)) {
      # If columns are unnamed, create generic names so we can split into
      # type and outeq. Use a default type name 'Value'.
      coln <- paste0("Value.", seq_len(n_out_local))
    }

    gamlam <- tibble::as_tibble(gamlam_mat)
    names(gamlam) <- coln
    gamlam <- gamlam |>
      dplyr::mutate(cycle = seq_len(n_cyc_local)) |>
      tidyr::pivot_longer(
        cols = -cycle,
        values_to = "value",
        names_to = c("type", "outeq"),
        names_sep = "\\.",
        values_drop_na = FALSE
      ) |>
      dplyr::mutate(outeq = pm_legacy_outeq(outeq)) |>
      dplyr::select(cycle, value, outeq, type) |>
      dplyr::arrange(cycle, match(outeq, pm_sort_labels(outeq)))
  }

  # Use the reconstructed gamlam for plotting when needed; otherwise use
  # the `data$gamlam` already present.
  gamlam_plot <- if (exists("gamlam")) gamlam else data$gamlam
  p3 <- gamlam_plot |>
    mutate(
      type = ifelse(type == "Additive", "Lambda", "Gamma"),
      outeq = factor(outeq, levels = pm_sort_labels(outeq)),
      # Create list-column for customdata with multiple values per point
      text = paste0("Outeq ", outeq, "<br>", type)
    ) |>
    filter(cycle %in% include) |>
    plotly::plot_ly(
      x = ~cycle, y = ~value, type = "scatter", mode = "lines+markers",
      color = ~outeq,
      colors = colors,
      line = list(width = line$width),
      linetype = ~outeq,
      linetypes = linetypes,
      marker = list(size = marker$size, symbol = marker$symbol),
      text = ~text,
      hovertemplate = paste(
        "Cycle: %{x}<br>",
        "%{text}<extra></extra>: %{y:.3f}<br>"
      ),
      showlegend = FALSE
    ) |>
    layout(
      xaxis = layout$xaxis,
      yaxis = layout$yaxis
    )


  # normalized plots

  normalized_plot <- function(.par, range) {
    layout$yaxis$title$text <- ifelse(layout$yaxis$title$font$bold,
      paste0("<b>Normalized ", .par, "</b>"),
      paste0("Normalized ", .par)
    )
    layout$yaxis$range <- range

    .p <- graph_data[[.par]] |>
      pivot_longer(cols = -cycle, names_to = "par") |>
      plot_ly(
        x = ~cycle, y = ~value, type = "scatter", mode = "markers+lines",
        color = ~par,
        colors = colors,
        line = list(width = line$width),
        linetype = ~par,
        linetypes = linetypes,
        marker = list(size = marker$size, symbol = marker$symbol),
        text = ~par,
        hovertemplate = paste0("Cycle: %{x:i}<br>Parameter: %{text}<br>", .par, ": %{y:.3f}<br><extra></extra>"),
        showlegend = FALSE,
        legendgroup = "Normalized"
      ) |>
      layout(
        xaxis = layout$xaxis,
        yaxis = layout$yaxis
      )
    return(.p)
  }

  # update objects if needed
  if (is.matrix(data$mean)) {
    n_cyc <- max(data$cycnum)
    data$mean <- tibble::tibble(cycle = 1:n_cyc) |>
      dplyr::bind_cols(tidyr::as_tibble(data$mean))
    data$median <- tibble::tibble(cycle = 1:n_cyc) |>
      dplyr::bind_cols(tidyr::as_tibble(data$median))
    data$sd <- tibble::tibble(cycle = 1:n_cyc) |>
      dplyr::bind_cols(tidyr::as_tibble(data$sd))
  }


  graph_data$Mean <- data$mean[include, ]
  graph_data$Median <- data$median[include, ]
  graph_data$SD <- data$sd[include, ]

  graph_range <- range(graph_data$Mean[, -1], graph_data$Median[, -1], graph_data$SD[, -1])


  p4 <- normalized_plot("Mean", graph_range)
  p5 <- normalized_plot("Median", graph_range)

  if (!all(is.na(data$sd))) {
    p6 <- normalized_plot("SD", graph_range)
  } else {
    p6 <- plotly::plotly_empty(type = "scatter", mode = "markers", showlegend = F) |>
      layout(title = list(
        text = "Initial standard deviation = 0.\nAssay error may be too large.",
        yref = "paper",
        y = 0.5
      ))
  }


  p_r1 <- plotly::subplot(p1, p2, p3,
    nrows = 1,
    titleX = F, titleY = T,
    margin = c(0.05, 0.05, 0, 0.05)
  )
  p_r2 <- plotly::subplot(p4, p5, p6,
    nrows = 1,
    titleX = T, titleY = T,
    margin = c(0.05, 0.05, 0, 0.05)
  )
  p <- plotly::subplot(p_r1, p_r2,
    nrows = 2,
    titleX = T, shareX = F,
    titleY = T,
    margin = c(0.05, 0.05, 0, 0.05)
  ) |>
    layout(legend = list(y = 0.4))

  if (print) print(p)
  return(invisible(p))
}


#' @title Plot PM_cycle_data objects
#' @description
#' `r lifecycle::badge("stable")`
#' Plots the raw data (`class: PM_cycle_data`) from a [PM_cycle] object in the same way as plotting a [PM_cycle] object.
#' Both use [plot.PM_cycle].
#' @method plot PM_cycle_data
#' @param x A `PM_cycle_data` object
#' @param ... Additional arguments passed to [plot.PM_cycle]
#' @examples
#' # There is no example we can think of to filter or otherwise process a PM_cycle object,
#' # but we provide this function for completeness.
#' NPex$cycle$data |> plot()
#' @export
#'
plot.PM_cycle_data <- function(x, ...) {
  plot.PM_cycle(x, ...)
}

# SUMMARY -----------------------------------------------------------------

#' @title Summarize Final Cycle Statistics
#' @description
#' `r lifecycle::badge("stable")`
#'
#' Summarize a Pmetrics Cycle object
#'
#' @details This is a function usually called by the `$summary()` method for [PM_cycle] objects
#' within a [PM_result] to summarize final cycle statistics. The function can
#' be called directly on a [PM_cycle] object. See examples.
#'
#' @method summary PM_cycle
#' @param object A [PM_cycle] object
#' @param cycle Cycle number to summarize. Default is last cycle.
#' @param digits Number of digits to round to. Default is 3.
#' @param ... Not used.
#' @return A list of class *summary.PM_cycle* whose elements are the last cycle values for the following fields
#' in a [PM_cycle] object.
#' * **cycle** Maximum cycle number
#' * **ll** Log likelihood
#' * **aic** Akaike Information Criterion
#' * **bic** Bayesian Information Criterion
#' * **gamlam** Value of gamma or lambda for each output equation
#' * **mean** Normalized mean parameter values compared to initial value
#' * **sd** Normalized standard deviation of parameter values compared to initial value
#' * **median** Normalized median parameter values compared to initial value
#' @author Michael Neely
#' @examples
#' #'
#' \dontrun{
#' NPex$cycle$summary() # preferred
#' summary(NPex$cycle) # alternative
#' }

#' @seealso [PM_cycle]
#' @export

summary.PM_cycle <- function(object, cycle = NULL, digits = 3, ...) {
  if (inherits(object, "PM_cycle")) {
    object <- object$data
  }

  if (object$status == "Posterior") {
    # A posterior run has no cycles; its objective row (if any) still gives
    # the likelihood of the data under the prior.
    obj <- object$objective
    pick <- function(col) {
      if (is.data.frame(obj) && col %in% names(obj) && nrow(obj) > 0) round(obj[[col]][1], digits) else NA
    }
    ret <- list(
      cycle = 0,
      max_cycle = 0,
      status = "Posterior",
      ll = pick("neg2ll"),
      aic = pick("aic"),
      bic = pick("bic"),
      gamlam = NA,
      mean = NA,
      sd = NA,
      median = NA
    )
    class(ret) <- c("summary.PM_cycle", "list")
    return(ret)
  }

  if (is.null(cycle)) {
    cyc <- max(object$objective$cycle)
  } else {
    cyc <- cycle[1]
  }
  if (cyc > max(object$objective$cycle)) {
    cli::cli_abort(c("x" = "Cycle number exceeds maximum cycle number."))
  }

  if (!cyc %in% object$objective$cycle) {
    cli::cli_abort(c("x" = "There is no cycle {cyc}.", "i" = "Cycles: {.val {object$objective$cycle}}."))
  }
  # Rows are picked by cycle number, not position: cycle numbering need not
  # start at 1.
  obj_row <- match(cyc, object$objective$cycle)
  stat_row <- function(tbl) {
    round(tbl[match(cyc, tbl$cycle), , drop = FALSE], digits)
  }
  ret <- list(
    cycle = cyc,
    max_cycle = max(object$objective$cycle),
    status = object$status,
    ll = round(object$objective$neg2ll[obj_row], digits),
    aic = round(object$objective$aic[obj_row], digits),
    bic = round(object$objective$bic[obj_row], digits),
    gamlam = object$gamlam |> filter(cycle == cyc) |> mutate(value = round(value, digits)),
    mean = stat_row(object$mean),
    sd = stat_row(object$sd),
    median = stat_row(object$median)
  )
  class(ret) <- c("summary.PM_cycle", "list")
  return(ret)
}

# PRINT SUMMARY -------------------------------------------------------------------

#' @title Print Summary of Cycle Statistics
#' @description
#' `r lifecycle::badge("stable")`
#'
#' Print a Pmetrics Cycle Summary Object
#'
#' @details
#' Print a summary a summary.PM_cycle object
#' made by [summary.PM_cycle]. Users do not normally need to call this
#' function directly, as it will be the default method to display the object.
#'
#' @title Print Summary of Observations and Predictions
#' @method print summary.PM_cycle
#' @param x An object made by [summary.PM_cycle].
#' @param ... Not used.
#' @return A printed object.
#' @author Michael Neely
#' @seealso [summary.PM_cycle]
#' @examples
#' #'
#' \dontrun{
#' NPex$cycle$summary()
#' }

#' @export

print.summary.PM_cycle <- function(x, ...) {
  if (x$status == "Posterior") {
    cli::cli_inform(c("i" = "Posterior run, no cycles."))
    if (!is.na(x$ll)) {
      cli::cli_text("-2 x log-likelihood: {x$ll}")
      cli::cli_text("AIC: {x$aic}")
      cli::cli_text("BIC: {x$bic}")
    }
    return(invisible(NULL))
  }

  cli::cli_div(theme = list(
    span.blue = list(color = navy())
  ))
  cli::cli_h2("Cycle Summary")

  cli::cli_text("Cycle number: {.blue {x$cycle}} of {.blue {x$max_cycle}}")
  cli::cli_text("Status: {.blue {x$status}}")
  cli::cli_text("-2 x log-likelihood: {.blue {x$ll}}")
  cli::cli_text("AIC: {.blue {x$aic}}")
  cli::cli_text("BIC: {.blue {x$bic}}")

  for (i in seq_len(nrow(x$gamlam))) {
    type <- c("Gamma", "Lambda")[1 + as.numeric(x$gamlam$type[i] == "Additive")]
    cli::cli_text("Outeq {.blue {x$gamlam$outeq[i]}}: {type} = {.blue {x$gamlam$value[i]}}")
  }

  cli::cli_h3("Normalized parameter values:")
  cli::cli_end()
  par_tbl <- bind_rows(x$mean, x$sd, x$median) |> mutate(stat = c("mean", "sd", "median"))
  print(par_tbl)
}


#' @title Summarize PM_cycle_data objects
#' @description
#' `r lifecycle::badge("stable")`
#' Summarizes the raw data (`class: PM_cycle_data`) from a [PM_cycle] object in the same way as summarizing a [PM_cycle] object.
#' Both use [summary.PM_cycle].
#' @method summary PM_cycle_data
#' @param object A `PM_cycle_data` object
#' @param ... Additional arguments passed to [summary.PM_cycle]
#' @examples
#' # There is no example we can think of to filter or otherwise process a PM_cycle object,
#' # but we provide this function for completeness.
#' NPex$cycle$data |> summary()
#' # all the below are the same
#' # summary(NPex$cycle$data)
#' # summary(NPex$cycle)
#' # NPex$cycle$summary()
#' @export
#'
summary.PM_cycle_data <- function(object, ...) {
  summary.PM_cycle(object, ...)
}

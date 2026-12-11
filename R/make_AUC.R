#' @title Calculation of AUCs
#' @description
#' `r lifecycle::badge("stable")`
#'
#' Calculates AUC from a variety of inputs
#' @details
#' Calculates the area under the time concentration curve using the
#' trapezoidal approximation from a variety of inputs.
#' If a PM_pop, PM_post, PM_op, or PMsim object is specified,
#' `formula` is not required.
#'
#' @param formula A formula of the form `obs ~ time | group`. Default value for
#' `group` is "id", so when if the data contain an "id" column, the formula can simply
#' be `obs ~ time`.  If the data contain a grouping variable, it can be specified
#' as `obs ~ time | group`, where `group` is the name of the grouping variable.
#' This is only required with data that is not of class PM_pop, PM_post, PM_op or PM_sim.
#' @param data A suitable data object, i.e. [PM_pop], [PM_post], [PM_op],
#' [PM_sim], or some other suitable dataframe
#' with at least time/observation columns referred to by `formula`.
#' @param include `r template("include")`
#' @param exclude `r template("exclude")`
#' @param start Specify the time to begin AUC calculations. Default is 0.
#' @param end Specify the time to end AUC calculations so that AUC is calculated
#' from `start` to `end`.  Default for end is the maximum observation
#' time for each subject.  Subjects with insufficient data for a specified interval will have
#' AUC calculated for the available data, not to exceed the specified interval.
#' @param icen `r template("icen")` Only relevant for PMpost or PMpop objects.
#' @param outeq `r template("outeq")` Default is `NULL`, which uses the first
#' output label in the data. Data without an `outeq` column are treated as a
#' single output with the requested label.
#' @param occasion `r template("occasion")`
#' @param block `r lifecycle::badge("deprecated")` Use `occasion` instead.
#' @param method Default is "linear" for AUC trapezoidal calculation.  Any other value will result in
#' linear up, log down.
#' @param addZero Boolean to add a zero concentration at time 0. Default is \code{FALSE}.
#' @return A dataframe of class *PMauc*, which has 2 columns:
#' * `group` - Subject identification, usually "id"
#' * tau - AUC from `start` to `end`
#' @author Michael Neely
#' @seealso [PM_result], [PM_sim], [PM_op]
#' @examples
#' \dontrun{
#' NPex$cov$plot(V ~ wt)
#' NPex$cov$plot(Ke ~ wt, line = list(lm = TRUE, ref = FALSE, loess = FALSE))
#' NPex$cov$plot(Ke ~ wt, line = list(loess = list(ci = 0.9, color = "green")))
#' NPex$cov$plot(V ~ time, marker = list(color = "blue"))
#' NPex$cov$plot(V ~ wt,
#'   line = list(lm = TRUE, loess = FALSE),
#'   stats = list(x = 0.5, y = 0.2, font = list(size = 7, color = "blue"))
#' )
#' }
#' @export

make_AUC <- function(
  data = NULL,
  formula = NULL,
  include = NULL, exclude = NULL,
  start = 0, end = Inf,
  icen = "median",
  outeq = NULL, occasion = 1,
  method = "linear",
  addZero = FALSE,
  block = lifecycle::deprecated()
) {
  occasion_supplied <- !missing(occasion)
  if (lifecycle::is_present(block)) {
    if (occasion_supplied) {
      cli::cli_abort(c(
        "x" = "Arguments {.arg occasion} and deprecated {.arg block} were both supplied.",
        "i" = "Supply only {.arg occasion}."
      ))
    }
    lifecycle::deprecate_warn("3.2.7", "make_AUC(block)", "make_AUC(occasion)")
    occasion <- block
  }

  # handle objects
  if (is.null(data)) {
    cli::cli_abort("Please supply a data object to calculate AUC.")
  }

  data_class <- which(
    inherits(data, c(
      "PM_sim_data", "PM_sim",
      "PM_op_data", "PM_op",
      "PM_pop_data", "PM_pop",
      "PM_post_data", "PM_post",
      "PM_data_data", "PM_data"
    ), which = TRUE) > 0
  ) # will be all zeros except matching class, undefined if none

  model_outputs <- NULL
  if (length(data_class) > 0) { # there was a match
    model_outputs <- switch(data_class,
      pm_model_outputs_of(data),
      pm_model_outputs_of(data$data),
      NULL
    )
    data2 <- switch(data_class,
      pm_upgrade_sim_data(data)$obs, # PM_sim_data (an older one gets labels)
      data$obs, # PM_sim
      data |> mutate(out = obs), # PM_op_data
      data$data |> mutate(out = obs), # PM_op
      data |> mutate(out = pred), # PM_pop_data
      data$data |> mutate(out = pred), # PM_pop
      data |> mutate(out = pred), # PM_post_data
      data$data |> mutate(out = pred), # PM_post
      data |>
        makePMdataOccasion() |>
        filter(!is.na(out)), # PM_data_data
      data$standard_data |>
        makePMdataOccasion() |>
        filter(!is.na(out)) # PM_data
    )
    group <- "id"
  } else { # class not matched, so needs formula
    if (is.null(formula)) {
      cli::cli_abort(c("x" = "Please supply a formula of form {.code out~time} for objects other than class {.cls PM_sim}, {.cls PM_op}, {.cls PM_pop}, {.cls PM_post}, or {.cls PM_data}."))
    }

    x_name <- all.vars(formula[[3]])[1]
    y_name <- all.vars(formula[[2]])
    group <- all.vars(formula[[3]])[2]
    if (is.na(group)) group <- "id" # default group is id
    if (!y_name %in% names(data)) {
      cli::cli_abort("{.var y_name} is not a variable in the data.")
    }
    if (!x_name %in% names(data)) {
      cli::cli_abort("{.var x_name} is not a variable in the data.")
    }
    data2 <- data |> dplyr::mutate(time = get(x_name), out = get(y_name))
  }


  # create dummy variables if missing
  if (!group %in% names(data2)) data2[[group]] <- 1 # add id if missing
  if (!"outeq" %in% names(data2)) { # add outeq if missing, as the requested label
    data2$outeq <- if (is.null(outeq)) "1" else pm_label_col(outeq)[1]
  }
  data2 <- PM_upgrade(data2)
  data2$outeq <- pm_label_col(data2$outeq) # outputs are labels
  outeq <- pm_resolve_labels(outeq, data2$outeq, order = model_outputs)
  if (!"occasion" %in% names(data2)) data2$occasion <- 1
  if (!"icen" %in% names(data2)) data2$icen <- "median" # add icen if missing
  if (is.null(include)) include <- unique(data2[[group]])
  if (is.null(exclude)) exclude <- NA

  group_vars <- c(group, "outeq", "occasion")
  if (!"nsim" %in% group && "nsim" %in% names(data2)) group_vars <- c(group_vars, "nsim")
  group_syms <- rlang::syms(group_vars)
  # filter to create object to pass to auc calculation
  data3 <- data2 |>
    dplyr::filter(
      .data$outeq %in% .env$outeq,
      .data$occasion %in% .env$occasion,
      !!rlang::sym(group) %in% include,
      !(!!rlang::sym(group)) %in% exclude,
      time >= start & time <= end,
      icen == !!icen,
      !is.na(out)
    ) |>
    dplyr::select(dplyr::all_of(c(group_vars, "time", "out"))) |>
    dplyr::group_by(!!!group_syms)

  if (nrow(data3) < 2) {
    cli::cli_warn(c("!" = "You have selected fewer than 2 rows in your data.", "i" = "Check the values of {.code include}, {.code exclude}, {.code outeq}, {.code occasion}, {.code start}, and {.code end}."))
  }


  # auc function
  get_auc <- function(df, addZero, method) {
    df <- df[order(df$time), ]
    if (addZero && !any(df$time == 0)) df <- rbind(data.frame(time = 0, out = 0), df)
    n_row <- nrow(df)
    if (n_row <= 1) {
      return(NA_real_)
    }
    # (t_i - t_i-1)
    diff_times <- diff(df$time)
    # (C_i + C_i-1)
    sum_conc <- df$out[-1] + df$out[-n_row]
    # (C_i - C_i-1)
    diff_conc <- diff(df$out)
    # log(C_i/C_i-1)
    log_conc <- log(df$out[-1] / df$out[-n_row])
    # tmax (first occurrence if tied)
    tmax <- which.max(df$out)

    # auc
    if (method == "linear") {
      auc <- 0.5 * sum(diff_times * sum_conc)
    } else {
      up_idx <- seq_len(min(tmax, n_row - 1))
      down_idx <- if (tmax < n_row - 1) seq.int(tmax + 1L, n_row - 1L) else integer(0)
      auc <- sum(
        # linear up
        0.5 * sum(diff_times[up_idx] * sum_conc[up_idx]),
        # log down (empty when tmax is at or past last interval)
        if (length(down_idx) > 0L) {
          sum(diff_times[down_idx] * diff_conc[down_idx] / log_conc[down_idx])
        } else {
          0
        }
      )
    }

    return(auc)
  }

  # calculate AUC
  auc_df <- tidyr::nest(data3, pk = -dplyr::all_of(group_vars)) |>
    dplyr::mutate(tau = sapply(pk, get_auc, addZero, method)) |>
    dplyr::select(dplyr::all_of(group_vars), tau)

  # Reorder auc_df to match the order of id (or group) in the input data
  # Only applies if group is present in both
  if (group %in% names(auc_df) && group %in% names(data2)) {
    id_order <- unique(data2[[group]])
    group_factor <- factor(auc_df[[group]], levels = id_order)
    if ("nsim" %in% names(auc_df)) {
      auc_df <- auc_df[order(group_factor, auc_df$nsim), , drop = FALSE]
    } else {
      auc_df <- auc_df[order(group_factor), , drop = FALSE]
    }
  }

  class(auc_df) <- c("PMauc", class(auc_df))
  return(auc_df)
}

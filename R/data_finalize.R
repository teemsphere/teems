#' @importFrom data.table data.table setnames setkeyv setattr is.data.table
#' @importFrom purrr map2 map_chr map_lgl map_int pluck
#' @keywords internal
#' @noRd
.finalize_data <- function(.data,
                           sets,
                           model,
                           call,
                           model_call) {
  Value <- NULL

  model_coeff <- model[model$type %in% c("Coefficient", "Variable") & !is.na(model$file), "header"][[1]]
  .data <- .data[names(.data) %in% model_coeff]

  if (attr(sets, "intertemporal")) {
    int_sets <- sets[grepl("\\(intertemporal\\)", sets$qualifier_list), "ele"][[1]]

    l_idx <- match(names(.data), model$header)
    .data <- purrr::map2(
      .data,
      l_idx,
      \(dt, id) {
        full_sets <- model$ls_upper_idx[[id]]
        if (any(duplicated(full_sets))) {
          full_sets[duplicated(full_sets)] <- attr(dt, "sorted")[which(duplicated(full_sets))]
        }
        if (any(names(int_sets) %in% full_sets)) {
          int_set <- intersect(names(int_sets), full_sets)
          nonint_set <- full_sets[!full_sets %in% int_set]
          dt <- dt[, list(with(int_sets, get(int_set)), Value), by = nonint_set]
          data.table::setnames(dt, new = c(full_sets, "Value"))
          data.table::setkeyv(dt, cols = full_sets)
        }
        return(dt)
      }
    )

    n_timestep_header <- .o_n_timestep_header()
    timestep_header <- .o_timestep_header()
    n_timestep <- data.table::data.table(Value = length(attr(sets, "time_steps")))
    class(n_timestep) <- c(n_timestep_header, "dat", class(n_timestep))

    timestep_coeff <- model$name[match(timestep_header, model$header)]
    t_header_set <- purrr::pluck(model, "ls_upper_idx", timestep_coeff)
    timesteps <- data.table::data.table(
      with(sets$ele, get(t_header_set)),
      attr(sets, "time_steps")
    )
    class(timesteps) <- c(timestep_header, "par", class(timesteps))
    data.table::setnames(timesteps, c(t_header_set, "Value"))
    data.table::setkeyv(timesteps, cols = t_header_set)
    append <- list(n_timestep, timesteps)
    names(append) <- purrr::map_chr(append, \(c) {
      class(c)[[1]]
    })
    .data <- c(.data, append)
  }

  if (any(purrr::map_lgl(attributes(model), data.table::is.data.table))) {
    .data <- .inject_agg_input(
      .data = .data,
      sets = sets,
      model = model,
      call = model_call
    )

    names(.data) <- purrr::map_chr(.data, \(d) {
      class(d)[[1]]
    })
  }

  .data <- lapply(.data, \(dt) {
    if (!is.null(attr(dt, "positional_dim"))) {
      dt <- .dimension_positional(
        dt = dt,
        model = model,
        set_ele = sets$ele,
        call = call
      )
    }
    dup_col <- unique(colnames(dt)[duplicated(colnames(dt))])
    if (length(dup_col) > 0L) {
      .cli_action(deploy_err$dup_data_col,
        action = "abort",
        call = call
      )
    }
    if (colnames(dt) %!=% "Value") {
      dt_col <- gsub("\\.[0-9]+", "", colnames(dt))
      dt_sets <- with(sets$ele, mget(dt_col[!dt_col %in% "Value"]))
      expected <- as.integer(prod(lengths(dt_sets)))
      .order_by_sets(dt, dt_sets)
      data.table::setattr(dt, "dim_sizes", lengths(dt_sets))
      data.table::setattr(dt, "dimen", paste(lengths(dt_sets), collapse = " "))
    } else {
      expected <- 1L
      data.table::setattr(dt, "dim_sizes", expected)
      data.table::setattr(dt, "dimen", as.character(expected))
    }

    if (expected %!=% nrow(dt)) {
      .cli_action(deploy_err$data_set_mismatch,
        action = "abort",
        call = call
      )
    }
    return(dt)
  })

  r_idx <- match(names(.data), model$header)
  ndigits <- .o_ndigits()

  .data <- purrr::map2(
    .data,
    r_idx,
    \(dt, id) {
      data.table::setattr(dt, "file", model$file[id])
      if (!isTRUE(grepl("integer", model$qualifier_list[id]))) {
        type <- "Real"
      } else {
        type <- "Integer"
      }

      dt[, let(Value = .typed_values(Value, type, ndigits))]

      lead <- paste(
        attr(dt, "dimen"),
        type,
        "SpreadSheet Header",
        paste0('"', class(dt)[1], '"'),
        "LongName",
        paste0('"', model$label[id], '";')
      )

      data.table::setattr(dt, "lead", lead)
      return(dt)
    }
  )

  model_sets <- model[model$type == "Set" & !is.na(model$file), "name"][[1]]
  sets <- sets[sets$name %in% model_sets, "ele"][[1]]
  r_idx <- match(names(sets), model$name)
  sets <- purrr::map2(
    sets,
    r_idx,
    \(s, id) {
      lead <- paste(
        length(s),
        "Strings Length",
        max(purrr::map_int(s, nchar)),
        "Header",
        paste0("\"", model$header[id], "\""),
        "LongName",
        paste0('"', model$label[id], '";')
      )

      attr(s, "lead") <- lead
      attr(s, "file") <- model$file[id]
      class(s) <- c("set", class(s))
      return(s)
    }
  )

  .data <- c(.data, sets)
  return(.data)
}

getWideTibble <- function(columns, wide) {
  tib <- columns %>% dplyr::select("name")
  count <- 1
  for (k in seq_along(wide)) {
    tib <- tib %>%
      dplyr::mutate(!!paste0("sep_", k) := names(wide)[k])
    cols <- wide[[k]]
    if ("name" %in% names(cols)) {
      cols <- columns %>%
        dplyr::select("name", dplyr::all_of(unname(cols))) %>%
        tidyr::pivot_wider(
          names_from = unname(cols["name"]), values_from = unname(cols["level"])
        )
      for (i in 2:length(cols)) {
        tib <- tib %>%
          dplyr::mutate(!!paste0("cat_", count) := colnames(cols)[i]) %>%
          dplyr::left_join(
            cols %>%
              dplyr::select(
                "name", !!paste0("lab_", count) := colnames(cols)[i]
              ),
            by = "name"
          )
        count <- count + 1
      }
    } else {
      tib <- tib %>%
        dplyr::left_join(
          columns %>%
            dplyr::select(
              "name", !!paste0("lab_", count) := unname(cols["level"])
            ),
          by = "name"
        )
      count <- count + 1
    }
  }
  return(tib)
}
arrangeLong <- function(summaryResult, long, wideTibble) {
  for (k in seq_along(long)) {
    x <- long[[k]]
    if ("name" %in% names(x)) {
      newCol <- names(long)[k]
      name <- unname(x["name"])
      level <- unname(x["level"])
      newName <- summaryResult %>%
        dplyr::select(dplyr::all_of(unname(x))) %>%
        dplyr::distinct() %>%
        dplyr::mutate(!!paste0("break_", newCol) := dplyr::if_else(
          is.na(.data[[level]]), as.character(NA), .data[[name]]
        )) %>%
        dplyr::mutate(!!newCol := dplyr::if_else(
          is.na(.data[[level]]), .data[[name]],
          paste0("     ", .data[[level]])
        ))
      summaryResult <- summaryResult %>%
        dplyr::left_join(newName, by = unname(x)) %>%
        dplyr::select(-dplyr::all_of(unname(x)))
    } else {
      summaryResult <- summaryResult %>%
        dplyr::rename(!!names(long)[k] := unname(x["level"]))
    }
  }
  summaryResult <- summaryResult %>%
    dplyr::select(
      dplyr::starts_with("break_"),
      dplyr::all_of(c(names(long), wideTibble$name))
    )
  return(summaryResult)
}
addBreaks <- function(summaryResult) {
  findOrderId <- function(summaryResult, lab, colNew) {
    min(summaryResult$order_id[summaryResult[[colNew]] == lab]) - 0.5
  }
  x <- colnames(summaryResult)
  x <- x[substr(x, 1, 6) == "break_"]
  for (col in x) {
    colNew <- substr(col, 7, nchar(col))
    labels <- summaryResult[[col]] %>% unique()
    labels <- labels[!is.na(labels)]
    summaryResult <- summaryResult %>%
      dplyr::mutate(order_id = dplyr::row_number())
    breakTibble <- dplyr::tibble(!!colNew := labels) %>%
      dplyr::rowwise() %>%
      dplyr::mutate(
        order_id = findOrderId(summaryResult, .data[[colNew]], colNew)
      )
    summaryResult <- summaryResult %>%
      dplyr::union_all(breakTibble) %>%
      dplyr::arrange(.data$order_id) %>%
      dplyr::select(-"order_id")
  }
  return(summaryResult)
}
addWideLabels <- function(gtTable, wideTibble) {
  wideTibble[is.na(wideTibble)] <- "-"
  # style <- list(
  #   sep = list(gt::cell_fill(color = "#969696"), gt::cell_text(weight = "bold"))#c(background = "gray", join = TRUE),
  #   cat = c(background = "none", join = TRUE),
  #   lab = c(background = "none", join = TRUE)
  # )
  for (k in length(wideTibble):2) {
    x <- wideTibble[[k]]
    type <- substr(names(wideTibble)[k], 1, 3)
    ii <- 1
    spannerIds <- NULL
    for (i in unique(x)) {
      id <- bwlabel(as.numeric(x == i))
      for (j in seq_len(max(id))) {
        spannerId <- paste0(names(wideTibble)[k], "_", ii, "_", j)
        gtTable <- gtTable %>%
          gt::tab_spanner(
            label = i, columns = dplyr::all_of(wideTibble$name[id == j]),
            id = spannerId
          )
        spannerIds <- c(spannerIds, spannerId)
      }
      ii <- ii + 1
    }
    # if (type == "sep") {
    # } else if (type == "cat") {
    # } else if (type == "lab") {
    # }
    if (type == "sep") {
      gtTable <- gtTable %>%
        gt::tab_style(
          style = list(gt::cell_fill(color = "#c8c8c8"), gt::cell_text(weight = "bold")),
          locations = gt::cells_column_spanners(spanners = spannerIds)
        )
    } else if (type == "cat") {
      gtTable <- gtTable %>%
        gt::tab_style(
          style = gt::cell_fill(color = "#c8c8c8"),
          locations = gt::cells_column_spanners(spanners = spannerIds)
        )
    }
  }
  return(gtTable)
}
bwlabel <- function(x) {
  runs <- rle(x)
  labels <- rep(0, length(x))
  count <- 1
  for (i in 1:length(runs$lengths)) {
    if (runs$values[i] == 1) {
      labels[sum(runs$lengths[1:i]) - runs$lengths[i] + 1:runs$lengths[i]] <- count
      count <- count + 1
    }
  }
  return(labels)
}
pivotSettings <- function(summaryResult, long, wide) {
  order <- summaryResult %>%
    dplyr::select("variable") %>%
    dplyr::distinct() %>%
    dplyr::mutate(order = dplyr::row_number())
  summaryResult <- formatNumbers(
    summaryResult, decimals = c(default = 0), decimalMark = ".", bigMark = ","
  )
  summaryResult <- tidyEstimates(
    summaryResult,
    format = c(
      "N (%)" = "count (%)", "mean (sd)",
      "median [min; q25 - q75; max]",
      "median [q25 - q75]", "[min - max]",
      "N" = "count"
    ),
    keepNotFromatted = TRUE
  )
  getColumns <- function(elements) {
    lapply(elements, unname) %>%
      unlist() %>%
      unname()
  }
  join <- getColumns(wide)
  columns <- summaryResult %>%
    dplyr::select(dplyr::all_of(join)) %>%
    dplyr::distinct() %>%
    dplyr::mutate(name = paste0("cohort", dplyr::row_number()))
  wideTibble <- getWideTibble(columns, wide)
  summaryResult <- summaryResult %>%
    dplyr::left_join(columns, by = join) %>%
    dplyr::select("name", dplyr::all_of(getColumns(long)), "estimate") %>%
    tidyr::pivot_wider(names_from = "name", values_from = "estimate") %>%
    dplyr::left_join(order, by = "variable") %>%
    dplyr::arrange(.data$order, .data$variable_level) %>%
    dplyr::select(-"order")
  summaryResult <- arrangeLong(summaryResult, long, wideTibble)
  summaryResult <- addBreaks(summaryResult)
  summaryResult <- cleanResult(summaryResult, names(long)[!(names(long) %in% c("Format", "Window"))])
  gtTable <- summaryResult %>%
    gt() %>%
    tab_style(
      style = list(cell_borders(
        sides = "right", color = "#000000", weight = px(1)
      )),
      locations = list(cells_body(columns = "Format"))
    ) %>%
    addWideLabels(wideTibble)
  gtTable <- cleanBorders(gtTable, summaryResult) %>%
    cols_width(
      # num ~ px(150),
      # ends_with("r") ~ px(100),
      # starts_with("cohort") ~ px(200),
      Variable ~ px(250),
      Format ~ px(250),
      everything() ~ px(200)
    )
  gtTable
}
formatEstimates <- function(summaryResult,
                            long = c("variable" = "variable_level", "format"),
                            wide = c(
                              "cdm_name", "group_name" = "group_level",
                              "strata_name" = "strata_level"
                            ),
                            format = c(
                              "N (%)" = "count (%)",
                              "median [min; q25 - q75; max]",
                              "mean (sd)",
                              "median [q25 - q75]",
                              "N" = "count"
                            ),
                            keepNotFromatted = TRUE,
                            decimals = c(default = 0),
                            decimalMark = ".",
                            bigMark = ",") {
  # initial checks
  #checkInput(
  #  summaryResult = summaryResult, format = format, decimals = decimals,
  #  keepNotFormatted = keepNotFormatted
  #)
  
  # variableColumn <- "variable"
  # variableLevel <- "variable_level"
  # estimateType <- "estimate_type"
  # estimateColumn <- "estimate"
  
  # format decimals
  summaryResult <- formatNumbers(summaryResult, decimals, decimalMark, bigMark)
  
  # tidy estimates
  summaryResult <- tidyEstimates(summaryResult, format, keepNotFromatted)
  
  #variables = c("variable" = "variable_level", "format")
  # pivot variables
  # pivot settings
  
  return(summaryResult)
}
tidyEstimates <- function(summaryResult, format, keepNotFromatted) {
  # tidy by groups
  label <- names(format)
  if (is.null(label)) {
    label <- format
  } else {
    label <- ifelse(label == "", format, label)
  }
  toGroup <- names(summaryResult)
  toGroup <- toGroup[!(toGroup %in% c("estimate", "estimate_type"))]
  summaryResult <- summaryResult %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(toGroup))) %>%
    dplyr::mutate(formats = paste0(.data$estimate_type, collapse = " ")) %>%
    dplyr::ungroup()
  formattedResult <- NULL
  allEstimates <- PatientProfiles:::formats$format_key %>% unique()
  for (k in seq_along(format)) {
    estimates <- allEstimates[sapply(allEstimates, grepl, format[k])]
    toEvaluate <- getEvaluate(format[k], estimates)
    toFormat <- summaryResult %>%
      dplyr::rowwise() %>%
      dplyr::filter(sum(.data$estimate_type == .env$estimates) == 1) %>%
      dplyr::group_by(dplyr::across(dplyr::all_of(toGroup))) %>%
      dplyr::filter(dplyr::n() == length(.env$estimates)) %>%
      dplyr::ungroup()
    if (nrow(toFormat) > 0) {
      summaryResult <- summaryResult %>%
        dplyr::anti_join(toFormat, by = names(summaryResult))
      formattedResult <- formattedResult %>%
        dplyr::union_all(
          toFormat %>%
            tidyr::pivot_wider(
              names_from = "estimate_type", values_from = "estimate"
            ) %>%
            dplyr::mutate(
              format = .env$label[k],
              estimate = !!rlang::parse_expr(toEvaluate)
            ) %>%
            dplyr::select(-dplyr::all_of(estimates))
        )
    }
  }
  
  # keep formatted?
  if (keepNotFromatted == TRUE) {
    formattedResult <- formattedResult %>%
      dplyr::union_all(
        summaryResult %>% dplyr::rename("format" = "estimate_type")
      )
  }
  
  formattedResult <- formattedResult %>%
    dplyr::select(-"formats")
  
  return(formattedResult)
}
getEvaluate <- function(format, estimates) {
  toEvaluate <- format
  for (j in seq_along(estimates)) {
    toEvaluate <- gsub(
      estimates[j], paste0("', .data$`", estimates[j], "`, '"), toEvaluate
    )
  }
  toEvaluate <- paste0("paste0('", toEvaluate, "')")
  return(toEvaluate)
}
formatNumbers <- function(summaryResult, decimals, decimalMark, bigMark) {
  summaryResult <- summaryResult %>%
    dplyr::mutate(
      is_numeric = !is.na(suppressWarnings(as.numeric(.data$estimate))),
      formatted = FALSE
    )
  defaultDecimal <- decimals["default"]
  decimals <- decimals[names(decimals) != "default"]
  for (k in seq_along(decimals)) {
    summaryResult <- summaryResult %>%
      dplyr::mutate(estimate = formatEst(
        .data$estimate_type == names(decimals)[k] & .data$is_numeric &
          .data$formatted == FALSE,
        .data$estimate, decimals[k], bigMark, decimalMark
      )) %>%
      dplyr::mutate(formatted = dplyr::if_else(
        .data$estimate_type == names(decimals)[k] & .data$is_numeric &
          .data$formatted == FALSE,
        TRUE,
        .data$formatted
      ))
  }
  summaryResult <- summaryResult %>%
    dplyr::mutate(estimate = formatEst(
      .data$is_numeric & .data$formatted == FALSE, .data$estimate,
      defaultDecimal, bigMark, decimalMark
    )) %>%
    dplyr::select(-"is_numeric", -"formatted") 
  
  return(summaryResult)
}
formatEst <- function(condition, x, dec, bm, dm) {
  xnew <- x
  xnew[condition] <- gsub(" ", "", base::format(
    round(as.numeric(x[condition]), dec), nsmall = dec, big.mark = bm,
    decimal.mark = dm
  ))
  return(xnew)
}
cleanResult <- function(summaryResult, cols) {
  for (col in cols) {
    x <- summaryResult[[col]]
    x[is.na(x)] <- ""
    x[x == dplyr::lag(x)] <- ""
    summaryResult[[col]] <- x
  }
  return(summaryResult)
}
cleanBorders <- function(gtTable, summaryResult) {
  id <- which(summaryResult$Variable == "")
  gtTable <- gtTable %>%
    tab_style(
      style = list(cell_borders(style = "hidden", sides = "top")),
      locations = list(cells_body(columns = "Variable", rows = id))
    )
}

snakeCaseToCamelCase <- function(string) {
  errorMessages <- checkmate::makeAssertCollection()
  checkmate::assertCharacter(string, add = errorMessages)
  checkmate::reportAssertions(collection = errorMessages)
  
  string <- tolower(string)
  for (letter in letters) {
    string <- gsub(paste("_", letter, sep = ""), toupper(letter), string)
  }
  string <- gsub("_([0-9])", "\\1", string)
  return(string)
}
# utility functions

# copied from SQLRender, so we don't need to include this dependency (and rJava)
snakeCaseToCamelCase <- function(string) {
  string <- tolower(string)
  for (letter in letters) {
    string <- gsub(paste("_", letter, sep = ""), toupper(letter), string)
  }
  string <- gsub("_([0-9])", "\\1", string)
  return(string)
}

doGroupCombinations <- function(treatmentPathways, groupCombinations) {
  if (groupCombinations) {
    treatmentPathways$path <- treatmentPathways$path %>%
      stringr::str_replace_all(
        pattern = "\\w+\\+\\w+",
        replacement = "Combination"
      )
  }
  return(treatmentPathways)
}

createSunburstPlot2 <- function(treatmentPathways, groupCombinations = FALSE, ...) {
  treatmentPathways <- doGroupCombinations(
    treatmentPathways = treatmentPathways,
    groupCombinations = groupCombinations
  )
  
  sunburstR::sunburst(
    data = treatmentPathways,
    ...
  )
}

createSankeyDiagram <- function(treatmentPathways,
                                outputFile,
                                returnHTML = FALSE,
                                groupCombinations = FALSE,
                                minFreq = 5) {
  
  data <- treatmentPathways %>%
    rowwise() %>%
    dplyr::mutate(path = stringr::str_split(.data$path, pattern = "-")) %>%
    dplyr::mutate(freq = as.integer(.data$freq))
  
  data <- data %>%
    tidyr::unnest_wider(path, names_sep = "")
  
  data <- data %>%
    dplyr::group_by_at(grep("path", names(data))) %>%
    dplyr::summarise(freq = sum(.data$freq), .groups = "drop")
  
  data[is.na(data)] <- "Stopped"
  
  result1 <- data %>%
    mutate(
      source = paste("1.", .data$path1),
      target = paste("2.", .data$path2)
    ) %>%
    select("source", "target", "freq")
  
  
  if (suppressWarnings(!is.null(data$path3))) {
    result2 <- data %>%
      mutate(
        source = paste("2.", .data$path2),
        target = paste("3.", .data$path3)
      ) %>%
      select("source", "target", "freq")
    
    links <- dplyr::bind_rows(
      result1, result2
    )
  } else {
    links <- result1
  }
  
  links <- links %>%
    dplyr::filter(.data$freq >= minFreq) %>%
    dplyr::mutate(`%` = round(freq / sum(freq) * 100, 2)) %>%
    dplyr::select(-"freq")
  
  if (groupCombinations) {
    links$source <- stringr::str_replace_all(
      string = links$source, "\\w+\\+\\w+", replacement = "Combination"
    )
    links$target <- stringr::str_replace_all(
      string = links$target, "\\w+\\+\\w+", replacement = "Combination"
    )
  }
  
  # Draw sankey network
  plot <- googleVis::gvisSankey(
    links,
    from = "source",
    to = "target",
    weight = "%",
    chartid = 1,
    options = list(sankey = "{node: { colors: ['#B5482A'], width: 5}}")
  )
  
  if (returnHTML) {
    return(plot)
  } else {
    message(sprintf("Writing Sankey diagram to %s", file.path(outputFile)))
    
    writeLines(
      text = plot$html$chart,
      con = file.path(outputFile)
    )
    
    return(invisible(NULL))
  }
}

psycholepticStatus <- function(string){
  seperated <- strsplit(string, "-")[[1]]
  return(case_when(!grepl("Psycholeptics",string) ~ "None",
                   length(seperated) == 1 ~ "continue",
                   grepl("Psycholeptics", seperated[1]) & grepl("Psycholeptics", seperated[length(seperated)]) ~ "continue",
                   !grepl("Psycholeptics", seperated[1]) & grepl("Psycholeptics", seperated[length(seperated)]) ~ "initiate",
                   grepl("Psycholeptics", seperated[1]) & !grepl("Psycholeptics", seperated[length(seperated)]) ~ "discontinue",
                   !grepl("Psycholeptics", seperated[1]) & !grepl("Psycholeptics", seperated[length(seperated)]) & grepl("Psycholeptics", string) ~ "initiate and discontinue"
                   
  ))
}

getInitialMed <- function(string){
  checkPsycholeptic <- tolower(strsplit(string, '-')[[1]])
  seperated <- NULL
  for(chunk in checkPsycholeptic)(
    if(grepl("ssri", chunk) | grepl("nsri", chunk) | grepl("otherad", chunk)){
      seperated <- chunk
      break
    }
    else if (grepl("none", chunk)){
      seperated <- "None"
    } else if (grepl("lost", chunk)){
      seperated <- "lost to FUP"
    }
  )
  if(is.null(seperated)){
    seperated <- "Psycholeptics"
  }
  result <- case_when(grepl("ssri", seperated) & grepl("nsri", seperated) & grepl("otherad", seperated) ~ "SSRI, NSRI, otherad",
                      grepl("ssri", seperated) & grepl("nsri", seperated) ~ "SSRI, NSRI",
                      grepl("ssri", seperated) & grepl("otherad", seperated) ~ "SSRI, otherad",
                      grepl("nsri", seperated) & grepl("otherad", seperated) ~ "NSRI, otherad",
                      grepl("ssri", seperated) ~ "SSRI",
                      grepl("nsri", seperated) ~ "NSRI",
                      grepl("otherad", seperated) ~ "otherad",
                      .default = "Psycholeptics"
  )
  return(result)
}
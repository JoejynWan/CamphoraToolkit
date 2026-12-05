## generate_report.R
## Core logic for generating the Excel arbo report from the Arbo tab of the master datasheet.
## Called by app.R — do not run this file directly.
##
## Companion to sort_arbo_xl_photos() (sort_photos.R): run both with the same datasheet and phase
## into the same output folder, so the Photo Link column opens ArboReportPhotos/<Tree ID>. The
## wording rules live in data/ArboExcel_Rules.xlsx and modules/report_rules.R.


#### Report layout ####

## Report columns, in order, with their widths from the Phase 1A report
ARBO_XL_COLUMNS <- c(
  "Site"                = 10.3, "Tree ID"             = 7.8,  "Species"             = 22.5,
  "Family"              = 14.8, "Origin"              = 10.8, "Status"              = 13.8,
  "Habit"               = 6.2,  "Northing"            = 12.5, "Easting"             = 11.5,
  "Girth/ spread (m)"   = 16.3, "Height (m)"          = 10.3, "Photo Link"          = 13.3,
  "Health"              = 7.8,  "Crown form"          = 15.2, "Lean"                = 23.5,
  "Observations"        = 138.8, "Assessment"         = 106.3, "Construction Impact" = 50.7,
  "Recommendation"      = 47.8
)

## Long-text columns: wrapped and left-aligned
ARBO_XL_WRAP_COLUMNS <- c("Observations", "Assessment", "Construction Impact", "Recommendation")


#### Helper functions ####

#' Fill blank Family / Origin / Status / Habit from Camphora's flora database, matched on Species.
#'
#' Values already in the datasheet are kept. Database values come from the Accepted_* columns (see
#' read_arbo_xl_flora_db() and format_arbo_xl_flora_values() in modules/flora_lookup.R). A Habit
#' still blank afterwards becomes "Tree", as every tree in an arbo report is a tagged tree.
#'
#' @param data          Datasheet rows (read.xlsx names).
#' @param flora_db_path Path to the flora database (.xlsx); NULL leaves Family / Origin / Status
#'                      blank.
#' @param log           A function used for progress messages.
fill_arbo_xl_species_info <- function(data, flora_db_path, log){

  info_cols <- c("Family", "Origin", "Status", "Habit")
  for (col in setdiff(info_cols, names(data))) data[[col]] <- NA_character_

  if (is.null(flora_db_path) || !nzchar(flora_db_path)) {
    log("No flora database given: Family, Origin and Status are left as in the datasheet.")
  } else {
    flora <- read_arbo_xl_flora_db(flora_db_path, log)
    found <- match_arbo_xl_flora(data$Species, flora, log)

    for (col in info_cols) {
      data[[col]] <- coalesce(data[[col]], format_arbo_xl_flora_values(found[[col]], col))
    }
  }

  data$Habit <- coalesce(data$Habit, "Tree")

  data
}


#' Convert a text column to numbers when every non-blank value is a number; otherwise keep text.
as_arbo_xl_number <- function(x){
  num <- suppressWarnings(as.numeric(x))
  if (all(is.na(x) | !is.na(num))) num else x
}


#' Estimate a row height (points) that fits the wrapped text in each row.
#'
#' openxlsx cannot auto-fit row heights, so this counts the wrapped lines in the long-text columns
#' (roughly one character per unit of column width in Times New Roman 12).
estimate_arbo_xl_row_heights <- function(report){
  lines <- sapply(ARBO_XL_WRAP_COLUMNS, function(col){
    width <- ARBO_XL_COLUMNS[[col]]
    vapply(report[[col]], function(txt){
      if (is.na(txt)) return(1)
      sum(pmax(1, ceiling(nchar(unlist(strsplit(txt, "\n"))) / width)))
    }, numeric(1))
  })
  lines <- matrix(lines, nrow = nrow(report))
  pmax(30, apply(lines, 1, max) * 15.75 + 6)
}


#' Write the report data frame to a formatted workbook.
write_arbo_xl_report <- function(report, out_path){

  wb    <- createWorkbook()
  sheet <- "Arbo Report"
  addWorksheet(wb, sheet)

  n         <- nrow(report)
  col_index <- setNames(seq_along(report), names(report))
  body_rows <- seq_len(n) + 1

  ## Photo Link is a formula, written after the values so it isn't overwritten
  values <- report
  values[["Photo Link"]] <- NA
  writeData(wb, sheet, values, keepNA = FALSE)

  tag_col <- int2col(col_index[["Tree ID"]])
  writeFormula(wb, sheet, startCol = col_index[["Photo Link"]], startRow = 2,
               x = sprintf('IF(%1$s%2$d="", "", HYPERLINK("ArboReportPhotos/" & %1$s%2$d, %1$s%2$d & " photos"))',
                           tag_col, body_rows))

  base <- list(fontName = "Times New Roman", fontSize = 12, border = "TopBottomLeftRight",
               borderStyle = "thin", valign = "center")

  header_style <- do.call(createStyle, c(base, textDecoration = "bold", halign = "center",
                                          fgFill = "#D0D0D0", wrapText = TRUE))
  body_style   <- do.call(createStyle, c(base, halign = "center"))
  wrap_style   <- do.call(createStyle, c(base, halign = "left", wrapText = TRUE))
  italic_style <- do.call(createStyle, c(base, halign = "center", textDecoration = "italic"))
  link_style   <- do.call(createStyle, c(base, halign = "center", fontColour = "#0070C0",
                                          textDecoration = "underline"))

  addStyle(wb, sheet, header_style, rows = 1, cols = col_index, gridExpand = TRUE)

  if (n > 0) {
    addStyle(wb, sheet, body_style, rows = body_rows, cols = col_index, gridExpand = TRUE)
    addStyle(wb, sheet, wrap_style, rows = body_rows, cols = col_index[ARBO_XL_WRAP_COLUMNS],
             gridExpand = TRUE)
    addStyle(wb, sheet, italic_style, rows = body_rows, cols = col_index[["Species"]])
    addStyle(wb, sheet, link_style, rows = body_rows, cols = col_index[["Photo Link"]])
    setRowHeights(wb, sheet, rows = body_rows, heights = estimate_arbo_xl_row_heights(report))
  }

  setRowHeights(wb, sheet, rows = 1, heights = 28.75)
  setColWidths(wb, sheet, cols = col_index, widths = unname(ARBO_XL_COLUMNS[names(report)]))
  freezePane(wb, sheet, firstRow = TRUE)

  saveWorkbook(wb, out_path, overwrite = TRUE)
}


#### Main function ####

#' Generate the Excel arbo report for one phase from the Arbo tab of the master datasheet.
#'
#' @param datasheet_path Path to the master datasheet (.xlsx).
#' @param phase          Value of the Phase column to report, e.g. "1A"; NULL reports every row.
#' @param output_dir     Folder to write the report into (the same folder that holds
#'                       ArboReportPhotos/ from sort_arbo_xl_photos()).
#' @param rules_path     Path to ArboExcel_Rules.xlsx.
#' @param flora_db_path  Optional flora database used to fill blank Family / Origin / Status /
#'                       Habit; NULL leaves them blank.
#' @param sheet_name     Sheet holding the arbo data.
#' @param file_name      Report file name; NULL gives "Arbo_report_phase_<phase>.xlsx".
#' @param log            A function used for progress messages, e.g. message (default) or a Shiny
#'                       logger.
#'
#' @return Invisibly, a list of `path` (the report written) and `report` (its data frame).
generate_arbo_xl_report <- function(datasheet_path,
                                    phase,
                                    output_dir,
                                    rules_path,
                                    flora_db_path = NULL,
                                    sheet_name    = "Arbo",
                                    file_name     = NULL,
                                    log           = message){

  #### Read data and rules ####

  data  <- read_arbo_xl_datasheet(datasheet_path, sheet_name, phase, log)
  rules <- read_arbo_xl_rules(rules_path)

  required_cols <- c("Site", "Tree.ID", "Species", "Northing", "Easting", "Girth/.spread.(m)",
                     "Height.(m)", "Health", "Crown.form", "Lean", "Observations",
                     "Other.observations")
  missing_cols  <- setdiff(required_cols, names(data))

  if (length(missing_cols) > 0) {
    stop("The datasheet is missing required column(s): ",
         paste(gsub("\\.", " ", missing_cols), collapse = ", "),
         "\nFound: ", paste(names(data), collapse = ", "))
  }

  ## Optional columns: absent ones behave as if every cell were blank
  optional <- function(col) if (col %in% names(data)) data[[col]] else rep(NA_character_, nrow(data))

  if (!"Construction.Impact" %in% names(data)) {
    log("No 'Construction Impact' column: every tree is reported as not affected by construction.")
  }

  data <- fill_arbo_xl_species_info(data, flora_db_path, log)


  #### Build report columns ####

  log("Building Observations, Assessment, Construction Impact and Recommendation...")

  unknown <- find_unknown_arbo_xl_terms(data$Observations, rules)

  if (length(unknown) > 0) {
    log(paste("WARNING:", length(unknown), "checklist terms are not in the phrase sheet and were",
              "used as-is. Add them to 'Observation phrases' in the rules workbook:"))
    for (term in names(unknown)) log(paste0(" - ", term, " (", unknown[[term]], " trees)"))
  }

  height <- suppressWarnings(as.numeric(data[["Height.(m)"]]))
  girth  <- suppressWarnings(as.numeric(data[["Girth/.spread.(m)"]]))

  impact       <- optional("Construction.Impact")
  construction <- build_arbo_xl_construction(impact, rules)

  report <- data.frame(
    "Site"                = data$Site,
    "Tree ID"             = data$Tree.ID,
    "Species"             = data$Species,
    "Family"              = data$Family,
    "Origin"              = data$Origin,
    "Status"              = data$Status,
    "Habit"               = data$Habit,
    "Northing"            = as_arbo_xl_number(data$Northing),
    "Easting"             = as_arbo_xl_number(data$Easting),
    "Girth/ spread (m)"   = as_arbo_xl_number(data[["Girth/.spread.(m)"]]),
    "Height (m)"          = as_arbo_xl_number(data[["Height.(m)"]]),
    "Photo Link"          = NA,
    "Health"              = data$Health,
    "Crown form"          = data$Crown.form,
    "Lean"                = format_arbo_xl_lean(data$Lean),
    "Observations"        = mapply(build_arbo_xl_observations, data$Observations,
                                   data$Other.observations, MoreArgs = list(rules = rules),
                                   USE.NAMES = FALSE),
    "Assessment"          = mapply(build_arbo_xl_assessment, data$Observations, height, girth,
                                   data$Species, optional("Additional.assessment"),
                                   MoreArgs = list(rules = rules), USE.NAMES = FALSE),
    "Construction Impact" = construction,
    "Recommendation"      = build_arbo_xl_recommendation(optional("Recommendation"), data$Species,
                                                         !is.na(impact),
                                                         optional("Retention.Value"), rules),
    check.names = FALSE
  )

  ## Sort by the number in the Tree ID, as the Word ArboReport does
  tree_num <- suppressWarnings(as.integer(gsub("[^0-9]", "", report[["Tree ID"]])))
  report   <- report[order(tree_num, report[["Tree ID"]]), ]
  rownames(report) <- NULL

  n_other <- sum(!is.na(data$Other.observations))
  if (n_other > 0) {
    log(paste(n_other, "trees have 'Other observations', added to Observations as written.",
              "These need rephrasing by the arborist."))
  }


  #### Write workbook ####

  if (is.null(file_name) || !nzchar(file_name)) {
    file_name <- if (!is.null(phase) && nzchar(trimws(phase))) {
      paste0("Arbo_report_phase_", trimws(phase), ".xlsx")
    } else "Arbo_report.xlsx"
  }

  if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)
  out_path <- file.path(normalise_dir_path(output_dir), file_name)

  write_arbo_xl_report(report, out_path)
  log(paste("Report with", nrow(report), "trees saved to:", out_path))

  invisible(list(path = out_path, report = report))
}

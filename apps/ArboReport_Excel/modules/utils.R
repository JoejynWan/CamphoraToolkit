## utils.R
## Helpers shared by sort_photos.R and generate_report.R: reading the Arbo datasheet and resolving
## arbo photo number ranges into full photo paths.
## Sourced by app.R — do not run this file directly.
##
## NOTE: depends on parse_flora_photo_nums() and normalise_dir_path() from
## apps/FloraPhotoFiling/modules/utils.R, which must be sourced first. Named *_arbo_xl_*() so it
## does not clash with get_photo_paths() (ArboReport) or get_flora_photo_paths() (FloraPhotoFiling),
## as app.R sources every module into the same global environment.


#### Datasheet helpers ####

#' Coerce a Date column read by read.xlsx() into "YYYY-MM-DD" strings.
#'
#' detectDates = TRUE gives a Date for proper Excel dates, but a column with any text in it comes
#' back as character, holding either Excel serial numbers or typed dates.
#'
#' @param x A Date, numeric or character vector.
#'
#' @return A character vector of "YYYY-MM-DD" dates, NA where the value could not be read.
format_arbo_xl_date <- function(x){
  if (inherits(x, "Date")) return(format(x, "%Y-%m-%d"))

  x   <- trimws(as.character(x))
  out <- rep(NA_character_, length(x))

  is_serial      <- grepl("^[0-9]+(\\.[0-9]+)?$", x)
  out[is_serial] <- format(convertToDate(as.numeric(x[is_serial])), "%Y-%m-%d")

  for (fmt in c("%Y-%m-%d", "%d/%m/%Y", "%d/%m/%y", "%d-%m-%Y", "%d.%m.%Y")) {
    todo <- is.na(out) & !is.na(x)
    if (!any(todo)) break
    parsed    <- as.Date(x[todo], format = fmt)
    out[todo] <- ifelse(is.na(parsed), NA_character_, format(parsed, "%Y-%m-%d"))
  }

  out
}


#' Undo XML leftovers that openxlsx::read.xlsx() leaves in some text cells.
#'
#' Cells whose text starts or ends with a space or line break come back prefixed with
#' 'xml:space="preserve">', and escaped characters such as "&amp;" are not decoded. Both appear
#' throughout the Arbo tab (e.g. hundreds of Other observations cells).
#'
#' @param x A character vector.
#'
#' @return The cleaned character vector.
clean_arbo_xl_text <- function(x){
  x <- gsub('xml:space="preserve">', "", x, fixed = TRUE)
  x <- gsub("&lt;", "<", x, fixed = TRUE)
  x <- gsub("&gt;", ">", x, fixed = TRUE)
  x <- gsub("&quot;", "\"", x, fixed = TRUE)
  x <- gsub("&apos;", "'", x, fixed = TRUE)
  gsub("&amp;", "&", x, fixed = TRUE)   # last, so "&amp;lt;" stays "&lt;"
}


#' Read the Arbo datasheet and keep the rows that belong in one report.
#'
#' Keeps rows whose Phase column matches `phase` (when given) and drops rows marked Remove = Y /
#' Yes / T, the same rule as the Word ArboReport. Every column is read as text (trimmed, "" -> NA),
#' so numbers and free text are left exactly as typed.
#'
#' @param datasheet_path Path to the master datasheet (.xlsx).
#' @param sheet_name     Sheet to read; NULL or "" reads the first sheet.
#' @param phase          Value of the Phase column to keep, e.g. "1A"; NULL keeps every row.
#' @param log            A function used for progress messages.
#'
#' @return A data frame with read.xlsx() column names (e.g. Tree.ID, Photo.no.) plus Date_chr.
read_arbo_xl_datasheet <- function(datasheet_path, sheet_name = NULL, phase = NULL, log = message){

  if (is.null(sheet_name) || !nzchar(trimws(sheet_name))) sheet_name <- 1

  log(paste("Reading datasheet sheet:", sheet_name))

  data <- read.xlsx(datasheet_path, sheet = sheet_name, detectDates = TRUE, skipEmptyRows = TRUE)

  if (!"Tree.ID" %in% names(data)) {
    stop("Sheet '", sheet_name, "' has no 'Tree ID' column.\nFound: ",
         paste(names(data), collapse = ", "))
  }

  data <- data %>%
    mutate(Date_chr = if ("Date" %in% names(data)) format_arbo_xl_date(Date) else NA_character_,
           across(-Date_chr, ~ na_if(trimws(clean_arbo_xl_text(as.character(.x))), ""))) %>%
    filter(!is.na(Tree.ID))

  log(paste("Read", nrow(data), "trees."))

  if (!is.null(phase) && nzchar(trimws(phase))) {
    if (!"Phase" %in% names(data)) {
      stop("A phase ('", phase, "') was given, but sheet '", sheet_name, "' has no 'Phase' column.",
           "\nAdd a 'Phase' column to the Arbo tab and fill it in for the trees in this report.")
    }

    data <- data %>% filter(tolower(trimws(Phase)) %in% tolower(trimws(phase)))

    if (nrow(data) == 0) stop("No trees have Phase = '", phase, "'.")

    log(paste0("Kept ", nrow(data), " trees with Phase = '", phase, "'."))
  }

  if ("Remove" %in% names(data)) {
    removed <- data %>% filter(tolower(Remove) %in% c("y", "yes", "t", "true"))

    if (nrow(removed) > 0) {
      reason <- if ("Reason" %in% names(removed)) removed$Reason else NA
      log(paste("Left out", nrow(removed), "trees marked Remove:"))
      for (i in seq_len(nrow(removed))) {
        log(paste0(" - ", removed$Tree.ID[i],
                   if (!is.na(reason[i])) paste0(" (", reason[i], ")") else ""))
      }
      data <- data %>% filter(!Tree.ID %in% removed$Tree.ID)
    }
  }

  dup_ids <- unique(data$Tree.ID[duplicated(data$Tree.ID)])

  if (length(dup_ids) > 0) {
    stop("These Tree IDs appear more than once: ", paste(dup_ids, collapse = ", "),
         "\nGive each tree a unique Tree ID before generating the report.")
  }

  data
}


#### Photo helpers ####

#' Resolve one photo folder + photo number cell into full photo paths.
#'
#' Unlike the ArboReport/Flora lookups, the zero-padded number must sit at the END of the file name,
#' e.g. "140" matches "P1150140.JPG" but not "P1014099.JPG", which an unanchored "0140" would.
#'
#' @param photo_folder_input A single photo folder path.
#' @param photo_num_input    A single Photo.no. cell, e.g. "144-47".
#'
#' @return A list of `paths` (character vector of matched photos) and `expected` (number of photo
#'         numbers in the cell).
get_arbo_xl_photo_paths_row <- function(photo_folder_input, photo_num_input){

  photo_nums_all <- parse_flora_photo_nums(photo_num_input)$nums

  if (length(photo_nums_all) == 0 || is.na(photo_folder_input)) {
    return(list(paths = character(0), expected = length(photo_nums_all)))
  }

  photo_all_files <- list.files(photo_folder_input)
  photo_all       <- tools::file_path_sans_ext(photo_all_files)
  photo_pattern   <- paste0("(", paste(sprintf("%04d", photo_nums_all), collapse = "|"), ")$")
  photo_names_ext <- photo_all_files[grepl(photo_pattern, photo_all)]

  list(paths    = file.path(photo_folder_input, photo_names_ext),
       expected = length(photo_nums_all))
}


#' Resolve photo folder + photo number columns into lists of full photo paths.
#'
#' Every photo number is parsed first, so all malformed cells are reported in one go along with
#' their tags, instead of erroring part-way through.
#'
#' @param photo_folder_col Character vector of photo folder paths.
#' @param photo_num_col    Character vector of photo numbers, e.g. "140-143".
#' @param tag_col          Character vector of tags, used to name offending rows in the error.
#'
#' @return A list, one element per row, each a list of `paths` and `expected`.
get_arbo_xl_photo_paths <- function(photo_folder_col, photo_num_col, tag_col){

  issues <- character(0)

  for (i in seq_along(photo_num_col)) {
    bad_parts <- parse_flora_photo_nums(photo_num_col[i])$issues

    if (length(bad_parts) > 0) {
      issues <- c(issues, paste0(" - Tree ", tag_col[i], ": '", photo_num_col[i],
                                 "' — cannot read: ", paste(bad_parts, collapse = ", ")))
    }
  }

  if (length(issues) > 0) {
    stop("There are issues with the photo numbers of ", length(issues), " trees.\n",
         "Expected numbers or number ranges, e.g. '140-143, 150'.\n",
         paste(unique(issues), collapse = "\n"))
  }

  mapply(get_arbo_xl_photo_paths_row, photo_folder_col, photo_num_col,
         SIMPLIFY = FALSE, USE.NAMES = FALSE)
}

## flora_lookup.R
## Looks up Family / Origin / Status / Habit for each species in Camphora's flora database
## (In-house Databases/Flora Database/Camphora_FloraDatabase_*.xlsx, 'Master List' sheet).
## Sourced by app.R — do not run this file directly.
##
## The database's Accepted_Name_NoAuthor column is an array formula with no saved value, so names
## are matched on Accepted_Name with the author stripped, then the Species column, then
## Synonyms_for_Accepted_Name.


#### Name helpers ####

## Red Data Book codes in Accepted_Status, written out in full as in the Phase 1A report
ARBO_XL_STATUS_CODES <- c("LC" = "Least Concern", "NT" = "Near Threatened", "VU" = "Vulnerable",
                          "EN" = "Endangered", "CR" = "Critically Endangered",
                          "NEx" = "Nationally Extinct", "DD" = "Data Deficient")

#' Reduce a scientific name to a lower-case matching key without the author.
#'
#' Keeps the genus and species epithet, plus any infraspecific rank and name even when it comes
#' after the author, e.g. "Leucaena leucocephala (Lam.) de Wit subsp. leucocephala" ->
#' "leucaena leucocephala subsp. leucocephala".
#'
#' @param x Character vector of names.
#'
#' @return Character vector of keys (NA for blanks).
arbo_xl_species_key <- function(x){
  vapply(x, function(name){
    if (is.na(name) || !nzchar(trimws(name))) return(NA_character_)

    ## Non-breaking and other Unicode spaces are not matched by "\\s", so turn them into spaces
    name <- gsub("[  -​ 　]", " ", gsub("×", "x", name))
    w    <- strsplit(trimws(name), "\\s+")[[1]]
    n_core <- if (length(w) >= 3 && w[2] == "x") 3 else 2   # hybrids: "Genus x epithet"
    key    <- w[seq_len(min(n_core, length(w)))]

    rank <- which(w %in% c("var.", "subsp.", "f."))
    if (length(rank) > 0 && rank[1] < length(w)) key <- c(key, w[rank[1]], w[rank[1] + 1])

    tolower(paste(key, collapse = " "))
  }, character(1), USE.NAMES = FALSE)
}


#' Tidy a datasheet species name before matching: drop "cf." and trailing "sp." markers.
#'
#' e.g. "Planchonella cf. obovata", "Dimocarpus longan, cf." and "Planchonella obovata sp" all
#' match their species. Cells naming several species (e.g. "Ficus destruens,Ficus microcarpa") are
#' left with their comma, and are reported as unmatched.
#'
#' @param x Character vector of datasheet species names.
clean_arbo_xl_species_name <- function(x){
  x <- gsub("[  -​ 　]", " ", x)
  x <- gsub("\\bcf\\.?(\\s+|$)", "", x)
  x <- gsub("[,\\s]*\\b(sp|spp)\\.?\\s*$", "", x, perl = TRUE)
  x <- gsub("[,\\s]+$", "", x, perl = TRUE)
  gsub("\\s+", " ", trimws(x))
}


#### Reading and matching ####

#' Read the 'Master List' sheet of the flora database and build matching keys.
#'
#' @param flora_db_path Path to Camphora_FloraDatabase_*.xlsx.
#' @param log           A function used for progress messages.
#'
#' @return A list of `entries` (one row per database entry) and `synonyms` (synonym key ->
#'         entry row).
read_arbo_xl_flora_db <- function(flora_db_path, log = message){

  log(paste("Reading flora database:", basename(flora_db_path)))

  flora <- read.xlsx(flora_db_path, sheet = "Master List", startRow = 2)

  needed  <- c("Accepted_Name", "Species", "Synonyms_for_Accepted_Name", "Accepted_Family",
               "Accepted_Origin", "Accepted_Status", "Accepted_Habit")
  missing <- setdiff(needed, names(flora))

  if (length(missing) > 0) {
    stop("The flora database's 'Master List' sheet is missing column(s): ",
         paste(missing, collapse = ", "))
  }

  entries <- flora %>%
    select(all_of(needed)) %>%
    mutate(across(everything(), ~ trimws(clean_arbo_xl_text(as.character(.x)))),
           key_accepted = arbo_xl_species_key(Accepted_Name),
           key_species  = arbo_xl_species_key(Species),
           row          = row_number())

  ## Synonym lists are comma-separated names with authors; split only before a capital letter so
  ## authors such as "Fée) S.E.Fawc. & A.R.Sm." stay whole
  synonyms <- entries %>%
    filter(!is.na(Synonyms_for_Accepted_Name)) %>%
    transmute(row, name = strsplit(Synonyms_for_Accepted_Name, ",\\s*(?=[A-Z])", perl = TRUE)) %>%
    unnest(name) %>%
    mutate(key = arbo_xl_species_key(name)) %>%
    distinct(key, row)

  log(paste("Read", nrow(entries), "flora database entries."))

  list(entries = entries, synonyms = synonyms)
}


#' Find each species' flora database entry and return its Accepted_* values.
#'
#' Matching order: accepted name (author stripped), then the database's Species column, then a
#' synonym that points to exactly one entry. Unmatched names are logged with the closest database
#' name, so typos can be fixed in the datasheet.
#'
#' @param species Character vector of datasheet species names.
#' @param flora   Output of read_arbo_xl_flora_db().
#' @param log     A function used for progress messages.
#'
#' @return A data frame, one row per `species`, with raw Family, Origin, Status and Habit values
#'         (NA where unmatched).
match_arbo_xl_flora <- function(species, flora, log = message){

  entries <- flora$entries
  keys    <- arbo_xl_species_key(clean_arbo_xl_species_name(species))

  row <- match(keys, entries$key_accepted)
  row <- coalesce(row, match(keys, entries$key_species))

  ## A synonym can belong to more than one accepted name; only use it when it is unambiguous
  unique_syn <- flora$synonyms %>% group_by(key) %>% filter(n() == 1) %>% ungroup()
  row        <- coalesce(row, unique_syn$row[match(keys, unique_syn$key)])

  unmatched <- sort(unique(species[is.na(row) & !is.na(species)]))

  if (length(unmatched) > 0) {
    log(paste("WARNING:", length(unmatched), "species not found in the flora database (Family,",
              "Origin and Status left blank). Check the spelling in the datasheet:"))

    all_keys <- unique(na.omit(entries$key_accepted))

    for (sp in unmatched) {
      key       <- arbo_xl_species_key(clean_arbo_xl_species_name(sp))
      distances <- adist(key, all_keys)[1, ]
      hint      <- if (min(distances) <= 3) {
        nearest <- entries$Accepted_Name[match(all_keys[which.min(distances)], entries$key_accepted)]
        paste0(" — did you mean '", nearest, "'?")
      } else ""
      log(paste0(" - ", sp, hint))
    }
  }

  matched <- unique(species[!is.na(row)])
  log(paste("Matched", length(matched), "of", length(unique(na.omit(species))),
            "species to the flora database."))

  data.frame(Family = entries$Accepted_Family[row],
             Origin = entries$Accepted_Origin[row],
             Status = entries$Accepted_Status[row],
             Habit  = entries$Accepted_Habit[row])
}


#' Format raw Accepted_* values for the report.
#'
#' "-", "n/a" and errors become blank; Status codes are written out (LC -> Least Concern); the first
#' letter is capitalised (exotic -> Exotic, tree -> Tree).
#'
#' @param x   Raw values from match_arbo_xl_flora().
#' @param col Which column: "Family", "Origin", "Status" or "Habit".
format_arbo_xl_flora_values <- function(x, col){
  x <- trimws(x)
  x[tolower(x) %in% c("-", "", "#ref!", "#n/a", "n/a", "na")] <- NA

  if (col == "Status") {
    is_code    <- x %in% names(ARBO_XL_STATUS_CODES)
    x[is_code] <- ARBO_XL_STATUS_CODES[x[is_code]]
  }

  ok <- !is.na(x)
  if (col != "Family") x[ok] <- paste0(toupper(substr(x[ok], 1, 1)), substr(x[ok], 2, nchar(x[ok])))

  x
}

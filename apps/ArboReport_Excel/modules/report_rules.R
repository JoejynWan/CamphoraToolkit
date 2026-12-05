## report_rules.R
## Rules that turn Arbo datasheet rows into the text columns of the Excel arbo report (Lean,
## Observations, Assessment, Construction Impact, Recommendation).
## Sourced by app.R — do not run this file directly.
##
## The wording lives in data/ArboExcel_Rules.xlsx so the arborists can change it without touching
## code. Its 'Other rules' sheet describes every rule below in plain English — keep the two in sync
## when a rule here changes.


#### Reading the rules workbook ####

ARBO_XL_SENTENCE_KEYS <- c("not_affected", "removal", "retain", "low_retention", "no_recommendation",
                           "no_observations", "included_bark", "small_tree_lt5", "small_tree_5m",
                           "storm_vulnerable")

#' Read the phrase table, standard sentences and storm-vulnerable species from the rules workbook.
#'
#' @param rules_path Path to ArboExcel_Rules.xlsx.
#'
#' @return A list of `phrases` (data frame: key, sentence, order), `sentences` (named character
#'         vector) and `storm_spp` (character vector).
read_arbo_xl_rules <- function(rules_path){

  phrases <- read.xlsx(rules_path, sheet = "Observation phrases")

  if (!all(c("Checklist.term", "Report.sentence", "Order") %in% names(phrases))) {
    stop("Sheet 'Observation phrases' in ", basename(rules_path), " needs the columns ",
         "'Checklist term', 'Report sentence' and 'Order'.")
  }

  phrases <- phrases %>%
    transmute(key      = tolower(trimws(Checklist.term)),
              sentence = na_if(trimws(Report.sentence), ""),
              order    = as.numeric(Order)) %>%
    filter(!is.na(key)) %>%
    distinct(key, .keep_all = TRUE)

  sentences_df <- read.xlsx(rules_path, sheet = "Standard sentences")
  sentences    <- setNames(sentences_df$Sentence, trimws(sentences_df$Key))

  missing_keys <- setdiff(ARBO_XL_SENTENCE_KEYS, names(sentences))

  if (length(missing_keys) > 0) {
    stop("Sheet 'Standard sentences' in ", basename(rules_path), " is missing the key(s): ",
         paste(missing_keys, collapse = ", "))
  }

  storm_spp <- read.xlsx(rules_path, sheet = "Storm-vulnerable species")$Species

  list(phrases = phrases, sentences = sentences, storm_spp = trimws(storm_spp))
}


#### Small text helpers ####

#' Split a comma-separated checklist cell into trimmed, de-duplicated terms.
split_arbo_xl_terms <- function(x){
  if (is.na(x)) return(character(0))
  terms <- trimws(unlist(strsplit(x, ",")))
  unique(terms[nzchar(terms)])
}

#' Capitalise the first letter and strip trailing full stops and spaces.
tidy_arbo_xl_sentence <- function(x){
  x <- sub("[.[:space:]]+$", "", trimws(x))
  paste0(toupper(substr(x, 1, 1)), substr(x, 2, nchar(x)))
}

#' Number sentences as "1. ...", "2. ..." with a full stop each, one per line.
number_arbo_xl_lines <- function(lines){
  lines <- tidy_arbo_xl_sentence(lines[!is.na(lines) & nzchar(trimws(lines))])
  if (length(lines) == 0) return(NA_character_)
  paste0(seq_along(lines), ". ", lines, ".", collapse = "\n")
}


#### Lean ####

#' Put 'Lean' or 'Bow' first and keep the rest in order, e.g. "10 degrees, East, Lean" ->
#' "Lean, 10 degrees, East".
#'
#' @param x Character vector of Lean cells.
#'
#' @return Character vector of reordered Lean cells.
format_arbo_xl_lean <- function(x){
  vapply(x, function(v){
    if (is.na(v)) return(NA_character_)
    parts <- trimws(unlist(strsplit(v, ",")))
    parts <- parts[nzchar(parts)]
    lead  <- tolower(parts) %in% c("lean", "bow")
    paste(c(parts[lead], parts[!lead]), collapse = ", ")
  }, character(1), USE.NAMES = FALSE)
}


#### Observations ####

## Checklist terms that are combined into one stem/bifurcation sentence instead of being looked up
ARBO_XL_BIFURCATION_TERMS <- c("co-dominant stems", "multiple stems", "u-shape bifurcation",
                               "v-shape bifurcation", "low bifurcation", "included bark")

#' Build the combined stem/bifurcation sentence(s) from a tree's checklist terms.
#'
#' e.g. Co-dominant stems + V-shape bifurcation + Included bark ->
#' "Tree has co-dominant stems with a V-shaped bifurcation and included bark".
#'
#' @param terms_lc Lower-cased checklist terms for one tree.
#'
#' @return Character vector of 0-2 sentences.
build_arbo_xl_bifurcation <- function(terms_lc){

  stem  <- if ("co-dominant stems" %in% terms_lc) "co-dominant stems"
           else if ("multiple stems" %in% terms_lc) "multiple stems"
  shape <- if ("u-shape bifurcation" %in% terms_lc) "U"
           else if ("v-shape bifurcation" %in% terms_lc) "V"
  low   <- "low bifurcation" %in% terms_lc
  bark  <- "included bark" %in% terms_lc

  bifurcation <- if (low || !is.null(shape)) {
    paste0("a ", if (low) "low", if (low && !is.null(shape)) " and ",
           if (!is.null(shape)) paste0(shape, "-shaped"), " bifurcation")
  }

  sentence <- if (!is.null(stem) && !is.null(bifurcation)) {
    paste0("Tree has ", stem, " with ", bifurcation)
  } else if (!is.null(stem)) {
    paste0("Tree has ", stem)
  } else if (!is.null(bifurcation)) {
    paste0("Tree has ", bifurcation)
  }

  if (!is.null(sentence) && identical(shape, "U")) {
    sentence <- paste0(sentence, ", indicating strong and stable union")
  } else if (!is.null(sentence) && identical(shape, "V")) {
    sentence <- paste0(sentence, if (bark) " and included bark" else ", no included bark was observed")
  }

  ## Included bark without a V-shape has nowhere to attach, so it gets its own sentence
  c(sentence, if (bark && !identical(shape, "V")) "Included bark was observed at the bifurcation")
}


#' Build the numbered Observations text for one tree.
#'
#' @param checklist  The tree's Observations cell (comma-separated checklist terms).
#' @param other_obs  The tree's Other observations cell (free text, split on ";").
#' @param rules      Output of read_arbo_xl_rules().
#'
#' @return A single string of numbered sentences.
build_arbo_xl_observations <- function(checklist, other_obs, rules){

  terms    <- split_arbo_xl_terms(checklist)
  terms_lc <- tolower(terms)

  ## 'No signs of decay' is implied by 'No significant defects' / 'No defects'
  if (any(terms_lc %in% c("no significant defects", "no defects"))) {
    keep     <- terms_lc != "no signs of decay"
    terms    <- terms[keep]
    terms_lc <- terms_lc[keep]
  }

  ## Terms sharing a sentence (e.g. 'No significant defects' and 'No defects') collapse into one
  ## line via distinct() below
  lookup  <-!terms_lc %in% ARBO_XL_BIFURCATION_TERMS
  matched <- match(terms_lc[lookup], rules$phrases$key)

  looked_up <- data.frame(
    sentence = ifelse(is.na(matched), terms[lookup], rules$phrases$sentence[matched]),
    order    = ifelse(is.na(matched), 90, rules$phrases$order[matched])
  ) %>%
    filter(!is.na(sentence))   # a blank Report sentence means "ignore this term"

  bifurcation <- build_arbo_xl_bifurcation(terms_lc)

  checklist_lines <- bind_rows(data.frame(sentence = bifurcation, order = rep(10, length(bifurcation))),
                               looked_up) %>%
    distinct(sentence, .keep_all = TRUE) %>%
    arrange(order) %>%
    pull(sentence)

  other_lines <- if (is.na(other_obs)) character(0) else trimws(unlist(strsplit(other_obs, ";")))

  numbered <- number_arbo_xl_lines(c(checklist_lines, other_lines))

  if (is.na(numbered)) number_arbo_xl_lines(rules$sentences[["no_observations"]]) else numbered
}


#' List checklist terms that are not in the phrase table (they are used as-is in the report).
#'
#' @param checklist Character vector of Observations cells.
#' @param rules     Output of read_arbo_xl_rules().
#'
#' @return A named integer vector: term -> number of trees.
find_unknown_arbo_xl_terms <- function(checklist, rules){
  terms <- unlist(lapply(checklist, split_arbo_xl_terms))
  known <- tolower(terms) %in% c(rules$phrases$key, ARBO_XL_BIFURCATION_TERMS)
  sort(table(terms[!known]), decreasing = TRUE)
}


#### Assessment ####

#' Build the numbered Assessment text for one tree; NA when no rule applies.
#'
#' @param checklist   The tree's Observations cell.
#' @param height      Height (m), numeric.
#' @param girth       Girth/ spread (m), numeric.
#' @param species     Species name.
#' @param additional  The tree's Additional assessment cell.
#' @param rules       Output of read_arbo_xl_rules().
build_arbo_xl_assessment <- function(checklist, height, girth, species, additional, rules){

  s        <- rules$sentences
  terms_lc <- tolower(split_arbo_xl_terms(checklist))

  small_tree <- if (!is.na(height) && height < 5) {
    s[["small_tree_lt5"]]
  } else if (!is.na(height) && height == 5 && !is.na(girth) && girth <= 0.3) {
    s[["small_tree_5m"]]
  }

  number_arbo_xl_lines(c(
    if ("included bark" %in% terms_lc) s[["included_bark"]],
    small_tree,
    if (!is.na(species) && tolower(species) %in% tolower(rules$storm_spp)) s[["storm_vulnerable"]],
    additional
  ))
}


#### Construction Impact and Recommendation ####

#' Fill the Construction Impact column: blank -> the standard 'not affected' sentence.
#'
#' @param impact Character vector from the datasheet's Construction Impact column (all NA when the
#'               column does not exist).
#' @param rules  Output of read_arbo_xl_rules().
build_arbo_xl_construction <- function(impact, rules){
  ifelse(is.na(impact), rules$sentences[["not_affected"]], impact)
}


#' Build the Recommendation column, in priority order: the datasheet's own Recommendation text;
#' 'Not on site/dead' species; affected by construction; low retention value; standard retain text.
#'
#' @param recommendation Character vector from an optional Recommendation column (or all NA).
#' @param species        Species names.
#' @param affected       Logical: TRUE when the tree has Construction Impact text.
#' @param retention      Character vector from the Retention Value column (or all NA).
#' @param rules          Output of read_arbo_xl_rules().
build_arbo_xl_recommendation <- function(recommendation, species, affected, retention, rules){
  s <- rules$sentences

  case_when(
    !is.na(recommendation)                   ~ recommendation,
    tolower(species) %in% "not on site/dead" ~ s[["no_recommendation"]],
    affected                                 ~ s[["removal"]],
    tolower(retention) %in% "low"            ~ s[["low_retention"]],
    .default                                 = s[["retain"]]
  )
}

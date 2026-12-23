## To be used only when videos in raw were accidentally deleted and have to be taken from the
## processed folder. Copies videos that are missing in raw out of their species folders. Videos
## that are still in raw are never touched, and the processed folder is not changed.


#### Main function ####
## processed_dir: processed Station_SampleDate folder
## raw_dir: raw folder of the same Station_SampleDate, or the folder it should be in if the whole
##          station folder was deleted (it is then created again)
## mode: "dry_run" -> preview the videos to restore only | "copy" -> copy them
## progress: optional function(i, n) called after each video, e.g. for a progress bar
processed_to_raw <- function(processed_dir, raw_dir, mode = c("dry_run", "copy"),
                             log_fn = message, progress = NULL){

  mode          <- match.arg(mode)
  processed_dir <- sub("[/\\\\]+$", "", processed_dir)
  raw_dir       <- sub("[/\\\\]+$", "", raw_dir)
  station       <- basename(processed_dir)

  if (!dir.exists(processed_dir)) stop("Folder not found: ", processed_dir)
  if (!grepl(STATION_DIR_PATTERN, station)) {
    stop(station, " is not named like Station_YYYYMMDD. Please select the processed ",
         "Station_SampleDate folder.")
  }

  if (basename(raw_dir) != station) {
    if (grepl(STATION_DIR_PATTERN, basename(raw_dir))) {
      stop("The processed folder is ", station, " but the raw folder is ", basename(raw_dir),
           ". Please select the same Station_SampleDate for both.")
    }
    raw_dir <- file.path(raw_dir, station)
  }
  if (!dir.exists(dirname(raw_dir))) stop("Folder not found: ", dirname(raw_dir))
  if (normalizePath(raw_dir, mustWork = F) == normalizePath(processed_dir)) {
    stop("The processed and raw folders are the same folder.")
  }

  rel_paths <- list.files(processed_dir, pattern = "\\.(avi|mp4|mov|jpg)$", ignore.case = T,
                          recursive = T)
  if (length(rel_paths) == 0) stop("No videos/images found in ", station, ".")


  #### Working out where each video belongs in raw ####
  ## Only the species folder directly above each video is left out, so that camera folders (e.g.
  ## 100RECNX) are kept. This is also how Step 1 matches processed videos to raw ones.
  vids <- data.frame(ProcessedFile = rel_paths) %>%
    mutate(SpeciesDir = dirname(ProcessedFile),
           RawFile = ifelse(dirname(SpeciesDir) == ".", basename(ProcessedFile),
                            file.path(dirname(SpeciesDir), basename(ProcessedFile))),
           Size = file.size(file.path(processed_dir, ProcessedFile)),
           Modified = file.mtime(file.path(processed_dir, ProcessedFile)),
           Status = ifelse(file.exists(file.path(raw_dir, RawFile)), "Already in raw", "Preview"))

  ## Videos with several species are in several species folders, but are needed only once. The
  ## earliest modified date is kept, as copying can only have made it later.
  vids <- vids %>%
    arrange(tolower(RawFile), Modified) %>%
    group_by(RawKey = tolower(RawFile)) %>%
    mutate(SizeDiffers = Status == "Preview" & n_distinct(Size) > 1,
           Status = ifelse(Status == "Preview" & row_number() > 1, "Duplicate", Status)) %>%
    ungroup()

  clashes <- unique(vids$RawFile[vids$SizeDiffers])
  if (length(clashes) > 0) {
    stop("Different videos share these names across species folders, so it is unclear which one ",
         "belongs in raw. Nothing was changed:\n",
         paste(head(clashes, 10), collapse = "\n"),
         if (length(clashes) > 10) paste0("\n...and ", length(clashes) - 10, " more") else "")
  }

  vids    <- as.data.frame(select(vids, ProcessedFile, RawFile, Status))
  to_copy <- which(vids$Status == "Preview")

  log_fn(paste0("Found ", n_distinct(tolower(vids$RawFile)), " different videos/images in ",
                "processed, of which ", length(to_copy), " are missing in raw."))
  log_fn(paste("Raw folder:", raw_dir,
               if (!dir.exists(raw_dir)) "(does not exist, to be created)" else ""))

  has_remarks <- grepl(" ", basename(vids$RawFile[to_copy]))
  if (any(has_remarks)) {
    log_fn(paste0("WARNING: ", sum(has_remarks), " of the missing videos have spaces in their ",
                  "names (e.g. ", basename(vids$RawFile[to_copy][has_remarks][1]), "). If these ",
                  "are remarks, run Step 0.2 first, or the videos will not match their raw names."))
  }

  if (length(to_copy) == 0) {
    log_fn("Nothing to restore.")
    return(vids)
  }

  if (mode == "dry_run") {
    log_fn(paste0("Preview only — ", length(to_copy), " videos would be copied to raw. ",
                  "Nothing was changed."))
    return(vids)
  }


  #### Copying videos ####
  log_fn("Copying videos to raw. This might take a while...")

  for (i in seq_along(to_copy)) {
    k    <- to_copy[i]
    from <- file.path(processed_dir, vids$ProcessedFile[k])
    to   <- file.path(raw_dir, vids$RawFile[k])

    dir.create(dirname(to), showWarnings = F, recursive = T)
    ok <- file.copy(from, to, overwrite = F, copy.date = T)

    ## Step 1 takes each video's date and time from its modified date, so it must survive
    vids$Status[k] <- if (!ok) {
      "Failed"
    } else if (!isTRUE(file.size(to) == file.size(from))) {
      "Failed: size differs"
    } else if (!isTRUE(abs(as.numeric(difftime(file.mtime(to), file.mtime(from),
                                               units = "secs"))) <= 2)) {
      "Failed: modified date changed"
    } else {
      "Copied"
    }

    if (!is.null(progress)) progress(i, length(to_copy))
  }

  failed <- vids %>% filter(grepl("^Failed", Status))
  if (nrow(failed) > 0) {
    stop(nrow(failed), " of ", length(to_copy), " videos failed to copy:\n",
         paste0(head(failed$RawFile, 10), " (", head(failed$Status, 10), ")", collapse = "\n"),
         if (nrow(failed) > 10) paste0("\n...and ", nrow(failed) - 10, " more") else "",
         "\nPlease delete any of these that are now in raw, then run this again.")
  }

  log_fn(paste0(length(to_copy), " videos were copied to raw successfully."))
  log_fn(paste("Please check that their modified dates are the recording dates, as Step 1 takes",
               "the date and time from them."))

  return(vids)
}

## To be used only when remarks are in the video file names, and have to be moved to the species
## folder names, e.g. "Sus scrofa 2/RCNX0001 with piglets.AVI" becomes
## "Sus scrofa 2 with piglets/RCNX0001.AVI". Everything after the first space in a video's name
## is taken as its remarks.


#### Main function ####
## dir_path: processed folder, of one Station_SampleDate or of many
## mode: "dry_run" -> preview the new names only | "move" -> rename and move the videos
## progress: optional function(i, n) called after each video, e.g. for a progress bar
fix_video_names <- function(dir_path, mode = c("dry_run", "move"),
                            log_fn = message, progress = NULL){

  mode     <- match.arg(mode)
  dir_path <- sub("[/\\\\]+$", "", dir_path)

  if (!dir.exists(dir_path)) stop("Folder not found: ", dir_path)

  rel_paths <- list.files(dir_path, pattern = "\\.(avi|mp4|mov|jpg)$", ignore.case = T,
                          recursive = T)
  if (length(rel_paths) == 0) stop("No videos/images found in ", basename(dir_path), ".")

  vids <- data.frame(OriginalFile = rel_paths) %>%
    mutate(Vid = trimws(tools::file_path_sans_ext(basename(OriginalFile))),
           Ext = tools::file_ext(OriginalFile)) %>%
    separate(col = Vid, into = c("VidTo", "Remarks"), sep = " +",
             extra = "merge", fill = "right") %>%
    filter(!is.na(Remarks))

  if (nrow(vids) == 0) {
    log_fn(paste0("None of the ", length(rel_paths), " videos/images have remarks in their ",
                  "names. Nothing to fix."))
    return(data.frame(OriginalFile = character(0), NewFile = character(0),
                      Status = character(0)))
  }


  #### Skipping videos that cannot be moved safely ####
  ## Videos directly in a Station_SampleDate folder have no species folder to take the remarks,
  ## and moving videos that were ID-ed in Timelapse would break the paths kept in its .ddb
  full_paths <- file.path(normalizePath(dir_path, winslash = "/"), vids$OriginalFile)
  no_species <- vapply(locate_in_station(full_paths),
                       function(x) !is.na(x$station) && length(x$subdirs) == 0, logical(1))

  ddb_paths <- list.files(dir_path, pattern = "\\.ddb$", ignore.case = T, recursive = T)
  ddb_dirs  <- unique(dirname(ddb_paths[!grepl("Backups", ddb_paths)]))
  in_timelapse <- vapply(vids$OriginalFile, function(p) {
    any(ddb_dirs == "." | startsWith(p, paste0(ddb_dirs, "/")))
  }, logical(1), USE.NAMES = F)

  vids <- vids %>%
    mutate(NewFile = paste0(dirname(OriginalFile), " ", Remarks, "/", VidTo, ".", Ext),
           Status = case_when(in_timelapse ~ "Skipped: ID-ed in Timelapse",
                              no_species | dirname(OriginalFile) == "." ~
                                "Skipped: not in a species folder",
                              .default = "Preview"),
           NewFile = ifelse(Status == "Preview", NewFile, NA)) %>%
    select(OriginalFile, NewFile, Status)

  to_move   <- which(vids$Status == "Preview")
  n_skipped <- nrow(vids) - length(to_move)

  log_fn(paste0("Found ", nrow(vids), " of ", length(rel_paths),
                " videos/images with remarks in their names."))
  if (n_skipped > 0) {
    log_fn(paste0("WARNING: ", n_skipped, " of these will be skipped, as they are not in a ",
                  "species folder or were ID-ed in Timelapse. See the Status column."))
  }


  #### Checking that no video would be overwritten ####
  new_files <- vids$NewFile[to_move]
  new_lower <- tolower(new_files)
  clashes   <- new_files[file.exists(file.path(dir_path, new_files)) |
                           new_lower %in% new_lower[duplicated(new_lower)]]
  if (length(clashes) > 0) {
    stop("These videos would overwrite another video of the same name, so nothing was changed:\n",
         paste(head(unique(clashes), 10), collapse = "\n"),
         if (length(unique(clashes)) > 10) paste0("\n...and ", length(unique(clashes)) - 10,
                                                  " more") else "")
  }

  if (mode == "dry_run") {
    log_fn(paste0("Preview only — ", length(to_move), " videos would be renamed and moved. ",
                  "Nothing was changed."))
    return(vids)
  }


  #### Renaming and moving videos ####
  for (i in seq_along(to_move)) {
    k  <- to_move[i]
    to <- file.path(dir_path, vids$NewFile[k])

    dir.create(dirname(to), showWarnings = F)
    ok <- suppressWarnings(file.rename(file.path(dir_path, vids$OriginalFile[k]), to))
    vids$Status[k] <- if (ok) "Moved" else "Failed"

    if (!is.null(progress)) progress(i, length(to_move))
  }

  failed <- vids %>% filter(Status == "Failed")
  if (nrow(failed) > 0) {
    stop(nrow(failed), " of ", length(to_move), " videos could not be moved (the rest were):\n",
         paste(head(failed$OriginalFile, 10), collapse = "\n"),
         if (nrow(failed) > 10) paste0("\n...and ", nrow(failed) - 10, " more") else "",
         "\nPlease check that they are not open elsewhere, then run this again.")
  }

  log_fn(paste0(length(to_move), " videos were renamed and moved successfully."))

  return(vids)
}

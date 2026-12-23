#### Installing and loading required packages ####
rm(list = ls())

## Set the working directory to the folder containing this script
setwd("C:/Users/Joejyn/OneDrive/Camphora/Data_analysis/CamphoraToolkitHub_Git/")

source("apps/CameraTrapProcessing/modules/utils.R")
source("apps/CameraTrapProcessing/CT_Step0.1_MergeVids.R")
source("apps/CameraTrapProcessing/CT_Step0.2_FixVideoNames.R")
source("apps/CameraTrapProcessing/CT_Step0.3_ProcessedToRaw.R")
source("apps/CameraTrapProcessing/CT_Step1_ExtractExif.R")
source("apps/CameraTrapProcessing/CT_Step1.1_OffsetDateTime.R")
source("apps/CameraTrapProcessing/CT_Step2_MergeExifs.R")
source("apps/CameraTrapProcessing/CT_Step3_IndpDets.R")
source("apps/AbioticMonitoring/water_report.R")
source("apps/AbioticMonitoring/noise_report.R")
source("apps/LightR/modules/utils.R")
source("apps/LightR/process_light.R")
source("apps/ImpactAssessment/modules/utils.R")
source("apps/ImpactAssessment/impact_assessment.R")
source("apps/ArboReport/modules/utils.R")
source("apps/ArboReport/generate_report.R")
source("apps/ArboReport/resize_photos.R")
source("apps/StreamInspection/stream_report.R")
source("apps/BatRecordingProcessing/modules/util.r")
source("apps/BatRecordingProcessing/modules/dup_rows.r")
source("apps/BatRecordingProcessing/modules/match_gps.r")
source("apps/BatRecordingProcessing/modules/sort_bat_data.r")
source("apps/BatRecordingProcessing/Step1_process_meta.R")
source("apps/BatRecordingProcessing/Step2_combine_meta.R")
source("apps/BatRecordingProcessing/subsample.R")
source("apps/BatRecordingProcessing/recover_meta.R")
source("apps/FloraPhotoFiling/modules/utils.R")
source("apps/FloraPhotoFiling/sort_photos.R")
source("apps/FloraPhotoFiling/resort_tag_dirs.R")
source("apps/ArboReport_Excel/modules/utils.R")     # needs FloraPhotoFiling/modules/utils.R above
source("apps/ArboReport_Excel/modules/report_rules.R")
source("apps/ArboReport_Excel/modules/flora_lookup.R")
source("apps/ArboReport_Excel/sort_photos.R")
source("apps/ArboReport_Excel/generate_report.R")
source("apps/CAGPhotoRenaming/rename_photos.R")

install_load_packages(c(
  "shiny", "shinyFiles", "fs", "bslib", "bsicons",
  "tidyverse", "openxlsx", "tools",
  "exifr", "zip", "batch", "vegan", "RSQLite", "parallel", "camtrapR",
  "rlang", "knitr", "rmarkdown", "magick", "pbapply"
))


#### Fixed Variables ####
SPECIES_DB_PATH     <- "apps/CameraTrapProcessing/data/Species_Database.xlsx"
IA_MATRIX_PATH      <- "apps/ImpactAssessment/data/ConsequenceSignificanceMatrix.xlsx"
ARBO_RMD_PATH       <- "apps/ArboReport/modules/arboreport_full.Rmd"
ARBO_XL_RULES_PATH  <- "apps/ArboReport_Excel/data/ArboExcel_Rules.xlsx"
BAT_SPECIES_DB_PATH <- "apps/BatRecordingProcessing/data/Species_Database_Bats.csv"


#### CT Step 0.1: Merge Videos ####
## Raw Station_SampleDate folder whose videos are split across camera folders (e.g. 100RECNX)
## Uncomment and fill in path before running
# ct_station_dir <- "G:/Shared drives/01_Current_Projects_A-D/CR203 EMMP_Obayashi/02_Camera_Trapping/Camera_Trap_Data/01 Raw/24 - October 2026/20261007/CT Swiss_20261007/"

ct_merge_mode <- "dry_run"   # "dry_run" -> preview only | "copy" -> keep originals | "move" -> remove originals

merge_ct_videos(
  station_dir = ct_station_dir,
  mode        = ct_merge_mode
)


#### CT Step 0.2: Fix Video Names ####
## Processed folder with remarks in the video names instead of the species folder names
## Uncomment and fill in path before running
# ct_fix_dir <- "G:/Shared drives/.../02 Processed/24 - October 2026/20261007/"

ct_fix_mode <- "dry_run"   # "dry_run" -> preview only | "move" -> rename and move the videos

fix_video_names(
  dir_path = ct_fix_dir,
  mode     = ct_fix_mode
)


#### CT Step 0.3: Processed to Raw ####
## Processed and raw folders of the same Station_SampleDate, when raw videos were deleted

ct_restore_processed <- "G:/Shared drives/01_Current_Projects_A-D/CR202 EMMP_Obayashi/02_Camera_Trapping/Camera_Trap_Data/02 Processed/Eng Neo Forest Monitoring/42 - October 2026/20261020/CT23_20261020/"
ct_restore_raw       <- "G:/Shared drives/01_Current_Projects_A-D/CR202 EMMP_Obayashi/02_Camera_Trapping/Camera_Trap_Data/01 Raw/Eng Neo Forest Monitoring/42 - October 2026/20261020/CT23_20261020/"

ct_restore_mode <- "copy"   # "dry_run" -> preview only | "copy" -> copy missing videos to raw

processed_to_raw(
  processed_dir = ct_restore_processed,
  raw_dir       = ct_restore_raw,
  mode          = ct_restore_mode
)


#### CT Step 1: EXIF Extraction ####
path_processed <- "G:/Shared drives/01_Current_Projects_A-D/CR202 EMMP_Obayashi/02_Camera_Trapping/Camera_Trap_Data/02 Processed/Eng Neo Forest Monitoring/42 - October 2026/"
path_raw       <- "G:/Shared drives/01_Current_Projects_A-D/CR202 EMMP_Obayashi/02_Camera_Trapping/Camera_Trap_Data/01 Raw/Eng Neo Forest Monitoring/42 - October 2026/"

extract_exif(
  path_processed        = path_processed,
  path_raw              = path_raw,
  path_species_database = SPECIES_DB_PATH
)


#### CT Step 1.1: Offset DateTime ####
exif_path <- "G:/Shared drives/01_Current_Projects_A-D/CR202 EMMP_Obayashi/02_Camera_Trapping/Camera_Trap_Data/02 Processed/Eng Neo Forest Monitoring/41 - September 2026/20260904/CT23_20260904/CT23_20260904_exif.csv"

## Either a number of hours (e.g. -12) or the correct DateTime of the anchor video
offset <- "2026-08-07 09:05:00"

## Optional: name of the first video with a wrong clock. Videos before it are left
## untouched, and it becomes the anchor. NA corrects the whole exif from the first video.
from_video <- NA   # e.g. "IMG_0008.AVI" or NA

offset_datetime(
  exif_path  = exif_path,
  offset     = offset,
  from_video = from_video
)


#### CT Step 2: Merge EXIFs ####
## Uncomment and fill in path before running
path_exif_folder <- "C:/Users/joejyn/OneDrive/Camphora/Projects/CR202_Obayashi/EngNeo/Data/CT"

merging_exifs(
  path_exif_folder      = path_exif_folder,
  path_species_database = SPECIES_DB_PATH,
  input_combined        = NA   # set to a file path string if using a manually edited combined CSV
)


#### CT Step 3: Independent Detections ####
## Uncomment and fill in path before running
input_ct_file <- "C:/Users/joejyn/OneDrive/Camphora/Projects/CR202_Obayashi/EngNeo/Data/CT/combined_exif_all.csv"

indp_dets(
  input_ct_file         = input_ct_file,
  path_species_database = SPECIES_DB_PATH,
  indp_interval         = 3600,      # seconds; default 1 hour
  rm_stations           = NA         # e.g. c("S01", "S02") to exclude stations
)


#### Abiotic: Water Monitoring ####
path_input <- "Kor Measurement File Export - 090726 173306.csv"
time_threshold <- 2                   # minutes
date_format    <- "%d/%m/%Y %H:%M:%S" # EXO2: "%d/%m/%Y %H:%M:%S"; Hanna: "%d/%m/%Y %I:%M:%S %p"

in_situ(path_input, time_threshold, date_format)


#### Abiotic: Noise Monitoring ####
## Uncomment and fill in paths before running
path_noise       <- "G:/Shared drives/01_Current_Projects_S-Z/Seletar East EIA_JTC/03_Data/Noise/01_Raw/SE_N2.csv"
path_calibration <- "G:/Shared drives/01_Current_Projects_S-Z/Seletar East EIA_JTC/03_Data/Noise/01_Raw/SE_N2_Calibration.csv"

location      <- "Seletar East"
monitoring_pt <- "N2"

noise_report(location, monitoring_pt, path_noise, path_calibration)


#### Abiotic: Light Monitoring ####
## Uncomment and fill in paths before running
# light_baseline_dir   <- "G:/Shared drives/01_Current_Projects_S-Z/WCP EMMP ext infra/11_Light monitoring/Data/Baseline/"
# light_monitoring_dir <- "G:/Shared drives/01_Current_Projects_S-Z/WCP EMMP ext infra/11_Light monitoring/Data/202607 Monitoring 01/"

## Night window, 24-hour time. Always crosses midnight, so time_from must be later than time_to
light_time_from  <- 18
light_time_to    <- 7
light_excl_dates <- NULL   # e.g. c("2026-06-14", "2026-06-15") to drop baseline nights

light_result <- run_light_report(
  path_baseline   = light_baseline_dir,
  path_monitoring = light_monitoring_dir,
  output_dir      = "apps/LightR/results",
  time_from       = light_time_from,
  time_to         = light_time_to,
  excl_dates      = light_excl_dates
)

## Plots are returned rather than printed, so app.R can render them — print to inspect locally
print(light_result$plots$baseline_daily)
print(light_result$plots$monitoring_daily)


#### Fauna Impact Assessment ####
## Uncomment and fill in paths before running
# path_species_list   <- "Z:/path/to/species_list.xlsx"
# path_fauna_database <- "Z:/path/to/Combined_Fauna_Database.xlsx"

output_path <- paste0(tools::file_path_sans_ext(path_species_list), "_output.xlsx")

run_impact_assessment(
  species_list_path   = path_species_list,
  fauna_database_path = path_fauna_database,
  matrix_path          = IA_MATRIX_PATH,
  output_path          = output_path
)


#### Arbo Report: Resize Photos ####
## Uncomment and fill in paths before running
# arbo_photo_dir          <- "Z:/path/to/original/photos"
# arbo_resized_photos_dir <- "Z:/path/to/resized/photos"

resize_arbo_photos(
  photo_dir          = arbo_photo_dir,
  resized_photos_dir = arbo_resized_photos_dir,
  photo_size          = 400
)


#### Arbo Report: Generate Report ####
path_biodata <- "C:/Users/Joejyn/Downloads/PBI_Arbo_Site2and3.csv"

## [Optional] Set to NULL to generate the report without photos
arbo_resized_photos_dir <- "G:/Shared drives/01_Current_Projects_E-R/Punggol Barat EMMP_Obayashi/07_Photos/Flora_and_Arboriculture/Site 2 & 3/"
arbo_photo_prefix <- "Punggol Barat_Photos"

run_arbo_report(
  path_biodata        = path_biodata,
  rmd_path             = ARBO_RMD_PATH,
  output_dir           = "apps/ArboReport/results",
  resized_photos_dir   = arbo_resized_photos_dir,
  photo_prefix         = arbo_photo_prefix,
  report_size          = 100,      # trees per report
  select_ids           = NULL,     # e.g. c("12", "15", "20A") to select specific trees
  incl_crown_spread    = FALSE,
  sort_site            = FALSE,
  date_format          = "%d/%m/%y"
)


#### Arbo Report (Excel): Sort Photos ####
## UNDER CONSTRUCTION. Uncomment and fill in paths before running
arboxl_datasheet_path <- "C:/Users/joejyn/Downloads/Arbo_report_phase_1A_JO.xlsx"
arboxl_photos_dir     <- "G:/Shared drives/01_Current_Projects_S-Z/Seletar East Arbo/06_Photos"
arboxl_output_dir     <- "G:/Shared drives/01_Current_Projects_S-Z/Seletar East Arbo/08_Reports"

## Prefix of the raw photo folders, e.g. "Seletar East_Photos" for "Seletar East_Photos_2026-05-25_SK"
arboxl_photo_prefix <- "Seletar_East_Photos"

sort_arbo_xl_photos(
  datasheet_path = arboxl_datasheet_path,
  photos_dir     = arboxl_photos_dir,
  photo_prefix   = arboxl_photo_prefix,
  output_dir     = arboxl_output_dir,
  sheet_name     = NULL,     # NULL = first sheet; "Arbo" for the master datasheet
  phase          = NULL,     # e.g. "1A" to file only that phase's trees (needs a Phase column)
  remove_stale   = TRUE
)


#### Arbo Report (Excel): Generate Report ####
## UNDER CONSTRUCTION. Run with the same phase and output folder as Sort Photos above, so the Photo
## Link column opens ArboReportPhotos/<Tree ID>. Uncomment and fill in paths before running
# arboxl_master_path <- "G:/Shared drives/01_Current_Projects_S-Z/Seletar East Arbo/02_Data/Main Data Files/Seletar_Master data_v36_SK.xlsx"
# arboxl_flora_db    <- "G:/Shared drives/11_Office_Database/In-house Databases/Flora Database/Camphora_FloraDatabase_20241025_JO.xlsx"

generate_arbo_xl_report(
  datasheet_path = arboxl_master_path,
  phase          = "1A",     # value of the Phase column in the Arbo tab
  output_dir     = arboxl_output_dir,
  rules_path     = ARBO_XL_RULES_PATH,
  flora_db_path  = NULL,     # or arboxl_flora_db, to fill blank Family/Origin/Status/Habit
  sheet_name     = "Arbo"
)


#### Stream Inspection Report ####
## Uncomment and fill in paths before running
si_path_fauna  <- "G:/Shared drives/01_Current_Projects_A-D/CR202 EMMP_Obayashi/03_Data/Monthly fauna surveys/Eng Neo/CR202 Fauna Monitoring Data_20260814_VL.xlsx"
si_photos_dir  <- "G:/Shared drives/01_Current_Projects_A-D/CR202 EMMP_Obayashi/07_Photos/Stream Inspection/Eng Neo"

## Inspection date(s), YYYY-MM-DD. Single: "2025-11-25"; multiple: c("2025-11-25", "2025-11-26")
si_dates <- c("2026-08-05")

stream_report(
  path_fauna_data = si_path_fauna,
  path_photos_dir = si_photos_dir,
  inspection_date = si_dates,
  output_dir      = "apps/StreamInspection/results"
)


#### Bat Recording: Step 1 Process Meta ####
## Uncomment and fill in paths before running
bat_meta_file <- "G:/Shared drives/01_Current_Projects_A-D/CR203 EMMP_Obayashi/10_Bat_Recordings/02_Processed/20261019/meta.csv"
bat_gps_file  <- NA   # set to NA to skip GPS matching
bat_wav_dir   <- "G:/Shared drives/01_Current_Projects_A-D/CR203 EMMP_Obayashi/10_Bat_Recordings/01_Raw/20261019/wav_files/"  # set to NA to skip sorting

process_bat_meta(
  meta_file         = bat_meta_file,
  species_db_path   = BAT_SPECIES_DB_PATH,
  delimiter         = "_",
  wav_folder        = bat_wav_dir,
  handheld_gps_file = bat_gps_file,
  output_dir        = dirname(bat_meta_file)
)


#### Bat Recording: Step 2 Combine Meta ####
## Uncomment and fill in path before running
bat_meta_folder <- "C:/Users/Joejyn/OneDrive/Camphora/Projects/CR202_Obayashi/EngNeo/Data/Bat Recordings/"

combine_bat_meta(
  meta_folder = bat_meta_folder,
  output_dir  = bat_meta_folder
)


#### Bat Recording: Sub-sample Files ####
## Uncomment and fill in path before running
# bat_raw_dir <- "Z:/path/to/raw/wav_folder"

## Keep 5 minutes out of every 30-minute block
bat_subsample_mins <- c(0, 1, 2, 3, 4, 30, 31, 32, 33, 34)

subsample_bat_files(
  path_raw       = bat_raw_dir,
  subsample_mins = bat_subsample_mins
)


#### Bat Recording: Recover Meta ####
## Uncomment and fill in paths before running
# bat_proc_dir <- "C:/TempDataForSpeed/20240930/Processed/Bat4_20240930/"
# bat_raw_dir2 <- "C:/TempDataForSpeed/20240930/Raw/Bat4_20240930/"

recover_bat_meta(
  path_processed = bat_proc_dir,
  path_raw       = bat_raw_dir2,
  output_dir     = bat_proc_dir
)


#### Flora Photo Filing: Sort Photos ####
flora_datasheet_path <- "G:/Shared drives/01_Current_Projects_A-D/BTNR_NParks/02_Data/Flora_and_Arboriculture/Main data files/BTNR_Master data_v195_JO.xlsx"
flora_photos_dir     <- "G:/Shared drives/01_Current_Projects_A-D/BTNR_NParks/06_Photos/Flora_and_Arboriculture"
flora_sorted_dir     <- "G:/Shared drives/01_Current_Projects_A-D/BTNR_NParks/08_Reports/02 Interim Reports/Batch 5.1_02/"

flora_status_to_sort <- c("Batch 5.1")

sort_flora_photos(
  datasheet_path = flora_datasheet_path,
  photos_dir     = flora_photos_dir,
  sorted_dir     = flora_sorted_dir,
  status_to_sort = flora_status_to_sort,
  sheet_name     = "Tree Tagging"
)


#### Flora Photo Filing: Re-sort Tag Folders ####
## Uncomment and fill in paths before running
# flora_resort_src_dir  <- "Z:/path/to/Flora_and_Arboriculture_Batch2.1"
# flora_resort_dest_dir <- "Z:/path/to/Flora_and_Arboriculture_Batch2.1_Updated"

resort_flora_tag_dirs(
  sorted_dir  = flora_resort_src_dir,
  updated_dir = flora_resort_dest_dir
)


#### CAG Photo Renaming ####
## Uncomment and fill in paths before running
# cag_excel_path <- "C:/Users/joejyn/Downloads/CAG 14.xlsx"
# cag_photo_dir  <- "C:/Users/joejyn/Downloads/OneDrive_2026-07-23/Picture 2026 07 08/"

cag_sheet <- "T1 20260708"
cag_mode  <- "dry_run"   # "dry_run" -> preview only | "copy" -> safe | "rename" -> in place
cag_prefix <- ""         # optional, e.g. "T1" -> (T1)P342_01.jpeg

rename_photos_from_excel(
  excel_path = cag_excel_path,
  sheet      = cag_sheet,
  photo_dir  = cag_photo_dir,
  mode       = cag_mode,
  id_col     = "Tree ID",
  photo_col  = "Photo",
  prefix     = cag_prefix
)

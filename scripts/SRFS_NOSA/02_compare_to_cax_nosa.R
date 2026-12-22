# ------------------------
# Author(s): Mike Ackerman
# Purpose: Compare SRFS records prepped for submittal to CAX NOSA with existing
#   NPT records in CAX NOSA. Identify changes, review, and prepare a new, reviewable submission.
# 
# Created Date: December 22, 2026
#   Last Modified: 
#
# Notes: 

# clear environment
rm(list = ls())

# load necessary packages
library(tidyverse)
library(here)
library(rCAX)
library(writexl)

# load internal functions
source(here("R", "nosa_des_spec.R"))

# first run in preview mode (FALSE). Set TRUE after reviewing proposed changes
export_submission = TRUE

# allow export when existing CAX records are absent from the prepared dataset; set TRUE only after reviewing those records; no DELETE records are generated
allow_existing_only = FALSE

#------------------------
# select prepared records
prep_files = list.files(
  here("output", "SRFS_NOSA", "prepared"),
  pattern = "^prepared_nosa_[0-9]{8}_[0-9]{4}\\.rds$",
  full.names = TRUE
)

# default to most recently prepared; specify another, if needed
prepared_file = tail(sort(prep_files), 1) ; rm(prep_files)
prepared_nosa = readRDS(prepared_file)
desired       = as_tibble(prepared_nosa$records)

# some quick checks/QCs
message("Prepared batch: ", basename(prepared_file))
message("Source files: ", paste(prepared_nosa$source_files, collapse = " | "))

#---------------------------------------------------------------------------
# retrieve current NPT CAX NOSA records (not just from SnakeRiverFishStatus)
retrieved_dttm = Sys.time()
cax_limit = 10000
npt_cax_nosa = rcax_hli(
  hli       = "NOSA",
  flist     = list(submitagency = "NPT"),
  qlist     = list(limit = cax_limit),
  tabletype = "base"
)

# quick check of CAX NOSA return
stopifnot(is.data.frame(npt_cax_nosa),
          nrow(npt_cax_nosa) > 0,
          nrow(npt_cax_nosa) < cax_limit,
          all(npt_cax_nosa$submitagency == "NPT"))

# use the DES field names and retain only records belonging to SRFS methods/time-series
des_fields = nosa_des_spec$field
ts_tbl     = read_csv(here("data", "lookups", "srfs_nosa_timeseries.csv"), show_col_types = FALSE)

current = npt_cax_nosa %>%
  select(all_of(tolower(des_fields))) %>%
  set_names(des_fields) %>%
  filter(MetaComments %in% ts_tbl$MetaComments | TimeSeriesID %in% ts_tbl$TimeSeriesID)

# normalize the CAX API response to DES data types; no need to coerce desired records again
numeric_fields = nosa_des_spec$field[nosa_des_spec$rtype %in% c("dbl", "int", "num")]
for (field in numeric_fields) {
  
  raw   = na_if(str_trim(as.character(current[[field]])), "")
  value = suppressWarnings(as.numeric(raw))
  
  if (any(!is.na(raw) & !is.finite(value))) {
    stop("Unexpected numeric value in CAX field: ", field)
  }
  current[[field]] = value
}

current = current %>%
  mutate(across(all_of(setdiff(des_fields, numeric_fields)), as.character))

#--------------
# match records

# a TimeSeriesID and SpawningYear identify a record; CompilerRecordID combines that pair; validate both current and desired records against the NPT TimeSeriesIDs
series_key = c("CommonName", "CommonPopName", "MethodNumber", "MetaComments", "PopID", "TimeSeriesID")
stopifnot(!anyNA(ts_tbl[series_key]),
          !anyDuplicated(ts_tbl$TimeSeriesID),
          !anyDuplicated(ts_tbl[setdiff(series_key, c("PopID", "TimeSeriesID"))]))

lookup_qc = bind_rows(select(desired, all_of(series_key)),
                      select(current, all_of(series_key))) %>%
  distinct(across(all_of(series_key))) %>%
  anti_join(ts_tbl, by = series_key)

if (nrow(lookup_qc) > 0) {
  print(lookup_qc, n = Inf)
  stop("Review unexpected TimeSeriesID assignments.")
}

for (df in list(desired, current)) {
  stopifnot(!anyNA(df[c("TimeSeriesID", "SpawningYear", "CompilerRecordID")]),
            all(df$CompilerRecordID == paste0(df$TimeSeriesID, "-", df$SpawningYear)),
            !anyDuplicated(df$CompilerRecordID))
}

stopifnot(nrow(current) > 0, !anyNA(current$ID),
          all(str_trim(current$ID) != ""), !anyDuplicated(current$ID))

# align current rows with desired rows; NA indicates a new record.
current_row   = match(desired$CompilerRecordID, current$CompilerRecordID)
existing_only = anti_join(current, desired, by = "CompilerRecordID")

#---------------------------------------------
# identify changes between current and desired
compare_fields = setdiff(prepared_nosa$managed_fields,
                         c(series_key, "CompilerRecordID", "SpawningYear", "ID", "SubmitAgency", "UpdDate", "DataEntry"))

normalize_value = function(x, field) {
  if (is.numeric(x)) {
    if (field %in% c("EscapementLong", "EscapementLat")) return(round(x, 4))
    if (str_detect(field, "^Age[0-9]")) return(round(x, 3))
    if (field %in% c("NOSAIJAlpha", "AgePropAlpha")) return(round(x, 8))
    return(x)
  }
  na_if(str_trim(str_replace_all(as.character(x), "\\r\\n?", "\n")), "")
}

# keep one row per changed field, for easy review of old and new values.
field_changes = map_dfr(compare_fields, function(field) {
  new     = desired[[field]]
  old     = current[[field]][current_row]
  x       = normalize_value(new, field)
  y       = normalize_value(old, field)
  same    = (is.na(x) & is.na(y)) | (!is.na(x) & !is.na(y) & x == y)
  changed = !is.na(current_row) & !same
  
  tibble(CompilerRecordID = desired$CompilerRecordID[changed],
         field            = field,
         cax_value        = as.character(old[changed]),
         desired_value    = as.character(new[changed]))
})

record_status = desired %>%
  select(CompilerRecordID, CommonName, CommonPopName, SpawningYear, MetaComments) %>%
  mutate(StatusMA = case_when(
    is.na(current_row)                                   ~ "NEW",
    CompilerRecordID %in% field_changes$CompilerRecordID ~ "UPDATE",
    TRUE                                                 ~ "UNCHANGED"
  ))

change_summary = count(record_status, CommonName, MetaComments, StatusMA)
field_summary  = count(field_changes, field, sort = TRUE)
print(change_summary, n = Inf)
print(field_summary,  n = Inf)
message("Existing records absent from desired data: ", nrow(existing_only))

#------------------------
# prepare submission rows

# preserve the original CAX ID and optional fields not managed by script 01 when updating a record
# new records have a blank CAX ID
submit_row          = record_status$StatusMA %in% c("NEW", "UPDATE")
submission          = desired[submit_row, ]
submission$StatusMA = record_status$StatusMA[submit_row]
old_row             = current_row[submit_row]
is_update           = submission$StatusMA == "UPDATE"

keep_current = setdiff(des_fields,
                       c(prepared_nosa$managed_fields, "UpdDate", "DataEntry"))

for (field in keep_current) {
  submission[[field]][is_update] = current[[field]][old_row[is_update]]
}

submission = submission %>%
  mutate(ID = coalesce(current$ID[old_row], ""),
         UpdDate = format(retrieved_dttm, "%Y/%m/%d 00:00:00", tz = "America/Denver")) %>%
  select(StatusMA, all_of(des_fields), any_of(c("ContactAgy", "HLI", "DataEntryNote")))

# check the actual outgoing table, since it now has preserved CAX values
submission_qc = qc_against_des_spec(submission, nosa_des_spec)
print(submission_qc, n = Inf)
stopifnot(nrow(submission_qc) == 0,
          all(submission$ID[submission$StatusMA == "NEW"] == ""),
          all(submission$ID[submission$StatusMA == "UPDATE"] != ""))

# ------------------------------------
# export and archive only after review

# no files are written in preview mode; CAX-only records require an explicit review; they are never included as DELETE records.
if (export_submission && nrow(submission) > 0) {
  if (nrow(existing_only) > 0 && !allow_existing_only) {
    stop("Review existing-only records before exporting.")
  }
  
  out_dir = here("output", "SRFS_NOSA", "submissions", format(retrieved_dttm, "%Y%m%d_%H%M", tz = "America/Denver"))
  if (dir.exists(out_dir)) stop("Submission directory already exists.")
  dir.create(out_dir, recursive = TRUE)
  
  # one RDS for provenance, before-state, and verification in Script 03.
  saveRDS(list(prepared_file  = basename(prepared_file),
               source_files   = prepared_nosa$source_files,
               retrieved_dttm = retrieved_dttm,
               cax_before     = npt_cax_nosa,
               field_changes  = field_changes,
               existing_only  = existing_only,
               submission     = submission),
          file.path(out_dir, "comparison_nosa.rds"))
  
  write_xlsx(submission, file.path(out_dir, "candidate_nosa_submission.xlsx"))
  message("Proposed submission saved: ", out_dir)
}

#------------------------------------------------------------------------------------------
# write submissions to the Access database; only occurs when export_submission is also TRUE
write_access = TRUE

if (write_access) {
  
  library(RODBC)
  
  # identify Access database used for CAX submissions
  access_db = here("data", "access", "20260317 NPT StreamNet API interface DES version 2024.1.accdb")
  stopifnot(file.exists(access_db))
  
  # create a backup before replacing the NOSA table
  backup_db = sub("\\.accdb$", "_backup.accdb", access_db)
  stopifnot(file.copy(access_db, backup_db,  overwrite = FALSE))
  
  # connect to Access database
  channel = odbcConnectAccess2007(access_db)
  
  tryCatch({
    
    # replace NOSA table with records requiring submission
    sqlDrop(channel, "NOSA", errors = FALSE)
    sqlSave(
      channel,
      submission,
      tablename = "NOSA",
      rownames = FALSE
    )
    
    # verify records were written
    access_nosa = sqlFetch(channel, "NOSA")
    
    stopifnot(
      is.data.frame(access_nosa),
      nrow(access_nosa) == nrow(submission),
      setequal(access_nosa$CompilerRecordID,
               submission$CompilerRecordID)
    )
    message("Candidate NOSA submission written to Access.")
    
  }, finally = {
    close(channel)
  })
  
}

# NOTE: After writing the NOSA table to Access, review the following field properties in Design View:
#
# ID: Indexed = Yes (No Duplicates)
# CompilerRecordID:
#   Required = Yes
#   Indexed = Yes (No Duplicates)

# END SCRIPT
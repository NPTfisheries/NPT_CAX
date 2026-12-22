# ------------------------
# Author(s): Mike Ackerman
# Purpose: Verify successful submission of SRFS NOSA records to CAX
#   and archive the resulting CAX records.
#
# Created Date: December 22, 2026
# Last Modified:
#
# Notes: Run after records have been successfully submitted to CAX
#   and are available through the CAX API.

# clear environment
rm(list = ls())

# load necessary packages
library(tidyverse)
library(here)
library(rCAX)

# load internal functions
source(here("R", "nosa_des_spec.R"))

#--------------------
# identify submission

# directory where submissions are stored
submission_dirs = list.dirs(
  here("output", "SRFS_NOSA", "submissions"),
  full.names = TRUE,
  recursive = FALSE
)

submission_dirs = submission_dirs[file.exists(file.path(submission_dirs, "comparison_nosa.rds"))]
stopifnot(length(submission_dirs) > 0)

# grab latest submission
submission_dir = tail(sort(submission_dirs), 1)
comparison = readRDS(file.path(submission_dir, "comparison_nosa.rds"))

# latest submission records
submitted = comparison$submission

# retrieve prepared batch to identify fields managed by our workflow
prepared_nosa = readRDS(here("output", "SRFS_NOSA", "prepared", comparison$prepared_file))

message("Verifying submission: ", basename(submission_dir))
message("Source files: ", paste(comparison$source_files, collapse = " | "))

#----------------------------------
# retrieve current CAX NOSA records
verified_dttm = Sys.time()
cax_limit     = 10000
npt_cax_nosa = rcax_hli(
  hli       = "NOSA",
  flist     = list(submitagency = "NPT"),
  qlist     = list(limit = cax_limit),
  tabletype = "base"
)

# confirm successful and complete retrieval
stopifnot(
  is.data.frame(npt_cax_nosa),
  nrow(npt_cax_nosa) > 0,
  nrow(npt_cax_nosa) < cax_limit,
  all(npt_cax_nosa$submitagency == "NPT")
)

# use DES field names and retain submitted records
des_fields = nosa_des_spec$field
current = npt_cax_nosa %>%
  select(all_of(tolower(des_fields))) %>%
  set_names(des_fields) %>%
  semi_join(submitted, by = "CompilerRecordID")

#--------------------------
# verify record identifiers

# confirm that all submitted records exist in CAX
stopifnot(
  !anyDuplicated(current$CompilerRecordID),
  !anyDuplicated(submitted$CompilerRecordID)
)

missing_records = submitted %>%
  anti_join(current, by = "CompilerRecordID") %>%
  select(StatusMA, CommonName, CommonPopName,
         SpawningYear, TimeSeriesID, CompilerRecordID)

# align current records with submitted records
current_row = match(submitted$CompilerRecordID, current$CompilerRecordID)

# verify that updated records retained their original CAX IDs and that new records were assigned IDs
id_qc = submitted %>%
  transmute(
    StatusMA,
    CompilerRecordID,
    submitted_id = as.character(ID),
    current_id   = as.character(current$ID[current_row])
  ) %>%
  filter(
    is.na(current_id) | current_id == "" | (StatusMA == "UPDATE" & submitted_id != current_id)
  )

#------------------------
# verify submitted values

# compare fields populated by our workflow; exclude fields assigned or potentially modified by CAX
compare_fields = setdiff(prepared_nosa$managed_fields, c("ID", "UpdDate", "DataEntry"))
stopifnot(all(compare_fields %in% names(current)), all(compare_fields %in% names(submitted)))

# identify numeric DES fields
numeric_fields = nosa_des_spec$field[nosa_des_spec$rtype %in% c("dbl", "int", "num")]

# normalize values using the same precision as Script 02
normalize_value = function(x, field) {
  
  x = na_if(str_trim(as.character(x)), "")
  
  if (field %in% numeric_fields) {
    
    value = suppressWarnings(as.numeric(x))
    
    if (any(!is.na(x) & !is.finite(value))) {
      stop("Unexpected numeric value in field: ", field)
    }
    
    if (field %in% c("EscapementLong", "EscapementLat"))
      return(round(value, 4))
    
    if (str_detect(field, "^Age[0-9]"))
      return(round(value, 3))
    
    if (field %in% c("NOSAIJAlpha", "AgePropAlpha"))
      return(round(value, 8))
    
    return(value)
  }
  
  str_trim(str_replace_all(x, "\\r\\n?", "\n"))
}

# identify discrepancies between submitted and current values
field_qc = map_dfr(compare_fields, function(.field) {
  
  expected = normalize_value(submitted[[.field]], .field)
  observed = normalize_value(current[[.field]][current_row], .field)
  
  same    = (is.na(expected) & is.na(observed)) | (!is.na(expected) & !is.na(observed) & expected == observed)
  changed = !is.na(current_row) & !same
  
  tibble(
    CompilerRecordID = submitted$CompilerRecordID[changed],
    field = .field,
    submitted_value = as.character(
      submitted[[.field]][changed]
    ),
    cax_value = as.character(
      current[[.field]][current_row[changed]]
    )
  )
})

#-----------------------
# summarize verification
verification_summary = tibble(
  n_submitted                  = nrow(submitted),
  n_matched                    = sum(!is.na(current_row)),
  n_missing                    = nrow(missing_records),
  n_id_errors                  = nrow(id_qc),
  n_field_discrepancies        = nrow(field_qc),
  n_records_with_discrepancies =  n_distinct(field_qc$CompilerRecordID)
)

print(verification_summary, width = Inf)
print(missing_records,      n = Inf)
print(id_qc,                n = Inf)
print(count(field_qc, field, sort = TRUE), n = Inf)

# stop if verification fails
if (nrow(missing_records) > 0 ||  nrow(id_qc) > 0 || nrow(field_qc) > 0) {
  stop("Submission verification incomplete. Review QC results.")
}

#----------------------------
# archive verified submission

# retain one post-submission snapshot alongside the candidate submission and pre-submission CAX snapshot
verification_file = file.path(submission_dir, "verification_nosa.rds")
if (file.exists(verification_file)) {
  stop("A verification file already exists for this submission.")
}

saveRDS(
  list(
    verified_dttm        = verified_dttm,
    verification_summary = verification_summary,
    cax_after            = npt_cax_nosa
  ),
  verification_file
)

message("Submission successfully verified and archived: ", verification_file)

# END SCRIPT
# ------------------------
# Author(s): Mike Ackerman
# Purpose: Prepare SnakeRiverFishStatus (SRFS) escapement records (sp/sum Chinook & steelhead) for submission
#   to Coordinated Assessments (CAX; https://www.streamnet.org/home/data-maps/fish-hlis/) natural-origin
#   spawner abundance (NOSA) tables.
# 
# Created Date: December 18, 2026
#   Last Modified: 
#
# Notes: 

# clear environment
rm(list = ls())

# load necessary packages
library(tidyverse)
library(here)
library(readxl)
library(PITcleanr)
library(rCAX)

# load internal functions
source(here("R", "waterbody_lookup.R"))
source(here("R", "nosa_des_spec.R"))

# specify the latest "syntheses" results from SRFS
srfs_results_files = c(
  here("data", "SRFS", "LGR_Chinook_all_summaries_2026-12-16.xlsx"),
  here("data", "SRFS", "LGR_Steelhead_all_summaries_2026-12-16.xlsx")
)
stopifnot(all(file.exists(srfs_results_files)))

# read in population escapement and age proportion tabs from above files
pop_esc_df = map_dfr(srfs_results_files, ~ read_excel(.x, sheet = "Pop_Tot_Esc"))
age_p_df   = map_dfr(srfs_results_files, ~ read_excel(.x, sheet = "Pop_Age_Props"))

# read in existing NPT time-series (ts) IDs used in CAX
# IMPORTANT: these should never change in CAX and are assigned to each unique combination of species, population, and method
ts_tbl = read_csv(here("data", "lookups", "srfs_nosa_timeseries.csv"), show_col_types = FALSE)
ts_key = c("CommonName", "CommonPopName", "MethodNumber", "MetaComments")
stopifnot(
  !anyNA(ts_tbl[c(ts_key, "PopID", "TimeSeriesID")]),
  !anyDuplicated(ts_tbl[ts_key]),
  !anyDuplicated(ts_tbl$TimeSeriesID)
)

# retrieve PTAGIS site coordinates and CAX population reference metadata. These are read-only queries, not CAX NOSA record retrieval or writes.
site_ll = PITcleanr::queryInterrogationMeta() %>%
  select(site_code = siteCode, latitude, longitude) %>%
  bind_rows(PITcleanr::queryMRRMeta() %>% 
              select(site_code = siteCode, latitude, longitude)) %>%
  filter(!is.na(latitude) & !is.na(longitude)) %>%
  transmute(site_code,
            # CAX data exchange standards specify 4 decimals
            EscapementLong = round(longitude, 4),
            EscapementLat  = round(latitude, 4)) %>%
  distinct()

# retrieve Populations table from CAX
pop_df = rcax_table_query(tablename = "Populations")

# clean up pop_df
sr_pop_df = pop_df %>%
  filter(str_detect(esudps, "Snake River"),
         str_detect(commonname, "Chinook|Steelhead"),
         !is.na(trt_pop_id),
         trt_pop_id != "",
         (popstatus != "Extirpated" | trt_pop_id == "SNASO")) %>%
  select(
    CommonName      = commonname,
    CommonPopName   = trt_pop_id,
    Run             = run,
    RecoveryDomain  = recoverydomain,
    ESUDPS         = esudps,
    MajorPopGroup   = majorpopgroup,
    PopID           = id
  ) %>%
  distinct() %>%
  arrange(CommonName, MajorPopGroup, CommonPopName)

# prep age_p_df to join to abundance results and formatted for CAX
age_p_for_cax = age_p_df %>%
  select(species, spawn_yr, popid, param, median, lower95ci, upper95ci) %>%
  mutate(
    param = str_remove(param, "^p_"),
    param = str_replace(param, "age_", "Age")
  ) %>%
  pivot_longer(
    cols = c(median, lower95ci, upper95ci),
    names_to  = "stat",
    values_to = "value"
  ) %>%
  mutate(
    stat = recode(stat,
                  median    = "Prop",
                  lower95ci = "PropLowerLimit",
                  upper95ci = "PropUpperLimit")
  ) %>%
  pivot_wider(
    names_from  = c(param, stat),
    values_from = value,
    names_glue  = "{param}{stat}"
  )

# create full set of expected age columns
expected_age_cols = c(
  as.vector(outer(
    paste0("Age", 2:10),
    c("Prop", "PropLowerLimit", "PropUpperLimit"),
    paste0
  )),
  paste0(
    "Age11Plus",
    c("Prop", "PropLowerLimit", "PropUpperLimit")
  )
)

# add any missing age columns as NA_real_
missing_age_cols = setdiff(expected_age_cols, names(age_p_for_cax))
if (length(missing_age_cols) > 0) { age_p_for_cax[missing_age_cols] = NA_real_ }

# fill missing age fields with 0 when any age info exists; round all age fields to 3 decimals; setAgePropAlpha = 0.05
age_p_for_cax = age_p_for_cax %>%
  mutate(has_age_info = if_any(all_of(expected_age_cols), ~ !is.na(.x))) %>%
  mutate(
    across(all_of(expected_age_cols), ~ if_else(has_age_info & is.na(.x), 0.000, .x)),
    across(all_of(expected_age_cols), ~ round(.x, 3)),
    AgePropAlpha = if_else(has_age_info, 0.05, NA_real_)
  ) %>%
  select(-has_age_info)

# existing 95% threshold for assigning PopFit
threshold = 0.95

srfs_base = pop_esc_df %>%
  # join prepped age proportions
  left_join(age_p_for_cax, by = c("species", "spawn_yr", "popid"), relationship = "many-to-one") %>%
  # rename some columns to match CAX
  rename(CommonName    = species,
         SpawningYear  = spawn_yr,
         CommonPopName = popid,
         Comments      = notes) %>%
  # trim unused columns
  select(-mpg, -incl_sites, -n_tags, -mean, -mode, -sd, -cv, -p_qrf_se) %>%
  # CRSFC-s & SCUMA: use SC1 instead of SC3 for historical continuity
  filter(!CommonPopName %in% c("CRSFC-s", "SCUMA")) %>%
  mutate(
    CommonPopName = case_when(
      CommonPopName == "CRLMA-s/CRSFC-s" ~ "CRSFC-s",
      CommonPopName == "SCLAW/SCUMA"     ~ "SCUMA",
      TRUE                              ~ CommonPopName
    )
  ) %>%
  # retain historical reporting conventions for these populations
  mutate(
    coverage_override = CommonPopName %in% c("SNASO", "CRSFC-s", "SCUMA"),
    p_qrf             = if_else(coverage_override, 1, p_qrf),
    median_exp        = if_else(coverage_override, median, median_exp),
    lower95ci_exp     = if_else(coverage_override, lower95ci, lower95ci_exp),
    upper95ci_exp     = if_else(coverage_override, upper95ci, upper95ci_exp)
  ) %>%
  # exclude Tucannon and estimates representing multiple populations
  filter(!str_detect(CommonPopName, "/"),
         !str_detect(CommonPopName, "SNTUC"))

stopifnot(!anyNA(srfs_base$p_qrf), all(between(srfs_base$p_qrf, 0, 1)))

srfs_prep_4_cax = srfs_base %>%
  # attach population metadata from sr_pop_df
  mutate(CommonName = recode(CommonName, "Chinook" = "Chinook Salmon")) %>%
  # add lat/lon based on the first site in pop_sites
  mutate(site_code = str_trim(str_extract(pop_sites, "^[^,]+"))) %>%
  left_join(site_ll, by = "site_code", relationship = "many-to-one") %>%
  select(-site_code) %>%
  # set PopFit for median, lower95ci, and upper95ci based on proportion of habitat monitored; expanded ests will be added below
  mutate(PopFit       = if_else(p_qrf >= threshold, "Same", "Portion"),
         MetaComments = "STADEM and DABOM") %>%
  {
    df = .
    bind_rows(
      df,
      df %>%
        filter(
          p_qrf > 0,
          p_qrf < threshold,
          PopFit == "Portion",
          !is.na(median_exp),
          !is.na(lower95ci_exp),
          !is.na(upper95ci_exp)
        ) %>%
        mutate(
          median       = median_exp,
          lower95ci    = lower95ci_exp,
          upper95ci    = upper95ci_exp,
          PopFit       = "Same",
          MetaComments = "STADEM, DABOM, and QRF"
        )
    )
  } %>%
  # expanded ests no longer needed
  select(-contains("_exp")) %>%
  # assign MethodNumber
  mutate(MethodNumber = case_when(
    MetaComments == "STADEM and DABOM"       ~ 2,
    MetaComments == "STADEM, DABOM, and QRF" ~ 3,
    TRUE ~ NA_integer_
  )) %>%
  # round estimates and rename, add alpha
  mutate(across(c(median, lower95ci, upper95ci), round)) %>%
  rename(NOSAIJ           = median,
         NOSAIJLowerLimit = lower95ci,
         NOSAIJUpperLimit = upper95ci) %>%
  mutate(NOSAIJAlpha      = 0.05) %>%
  # mark all estimates as "Escapement" i.e., spawning mortality & harvest not accounted for
  mutate(EstimateType = "Escapement") %>%
  # assign EscapementTiming by species
  mutate(EscapementTiming = case_when(
    CommonName == "Chinook Salmon" ~ "Jun-Oct",
    CommonName == "Steelhead"      ~ "Feb-Jun",
    TRUE                           ~ NA_character_
  )) %>%
  # add PopFitNotes
  mutate(
    site_note = paste0(
      "Estimate reflects PTAGIS site(s): ", pop_sites, ", monitoring ", round(p_qrf * 100, 1), "% of available habitat."),
    qrf_note = case_when(
      CommonPopName == "SNASO"                 ~ "Full monitoring assumed; QRF coverage unavailable.",
      CommonPopName %in% c("CRSFC-s", "SCUMA") ~ "Unexpanded SC1 estimate retained for time-series continuity.",
      TRUE                                     ~ "Habitat coverage estimated using the redd QRF dataset (See et al. 2021)."
    ),
    exp_note = paste0("Estimate reflects full population (100% available habitat) by expanding the 'Portion' estimate by ", round(1 / p_qrf, 2),
      ". The 'Portion' estimate reflects PTAGIS site(s): ", pop_sites, " monitoring ", round(p_qrf * 100, 1), "% of available habitat."),
    PopFitNotes = case_when(
      MetaComments == "STADEM and DABOM" & PopFit == "Same"       ~ paste0(site_note, " PopFit = 'Same' (>= ", threshold * 100, "%). ", qrf_note),
      MetaComments == "STADEM and DABOM" & PopFit == "Portion"    ~ paste0(site_note, " PopFit = 'Portion' (< ", threshold * 100, "%). ", qrf_note),
      MetaComments == "STADEM, DABOM, and QRF" & PopFit == "Same" ~ exp_note,
      TRUE ~ NA_character_
    )
  ) %>%
  select(-site_note, -qrf_note, -exp_note) %>%
  # as default, set BestValue to be "Yes" for "Same" estimates
  mutate(BestValue = if_else(PopFit == "Same", "Yes", "No")) %>%
  # add protocol fields
  mutate(
    ProtMethName = case_when(
      MetaComments == "STADEM and DABOM"       ~ "PIT tag Based Escapement Estimation Above Lower Granite Dam v1.0",
      MetaComments == "STADEM, DABOM, and QRF" ~ "Ackerman et al. (In Prep)",
      TRUE ~ NA_character_
    ),
    ProtMethURL = case_when(
      MetaComments == "STADEM and DABOM"       ~ "https://www.monitoringresources.org/Document/Protocol/Details/2187",
      MetaComments == "STADEM, DABOM, and QRF" ~ "https://github.com/NPTfisheries/SnakeRiverPopAbundPaper",
      TRUE ~ NA_character_
    ),
    ProtMethDocumentation = paste0("See, K.E., R.N. Kinzer, and M.W. Ackerman. 2021. State-Space Model to Estimate Salmon Escapement Using Multiple Data Sources. North American Journal of Fisheries Management; ",
                                   "Waterhouse, L., J. White, K. See, A. Murdoch, and B.X. Semmens. 2020. A Bayesian Nested Patch Occupancy Model to Estimate Steelhead Movement and Abundance. Ecological Applications; ",
                                   "Kinzer, R., R. Orme, M. Campbell, J. Hargrove, and K. See. 2020. Report to NOAA Fisheries for 5-year ESA Status Review: Snake River Basin Steelhead and Chinook Salmon Population Abundance, Life History, and Diversity Metrics Calculated from In-Stream PIT-Tag Observations (SY2010-SY2019). In-stream PIT-tag Detection Systems Workgroup. 118 pp.; ",
                                   "Ackerman et al. (In Prep).")
  ) %>%
  # assign WaterBody based on pop_sites (unexpanded) or CommonPopName (expanded)
  left_join(waterbody_sites_lu, by = "pop_sites", relationship = "many-to-one") %>%
  left_join(waterbody_pop_lu, by = "CommonPopName", relationship = "many-to-one") %>%
  mutate(
    WaterBody = case_when(
      MetaComments == "STADEM and DABOM"       ~ WaterBody_site,
      MetaComments == "STADEM, DABOM, and QRF" ~ WaterBody_pop,
      TRUE                                     ~ NA_character_
    )
  ) %>%
  select(-WaterBody_site, -WaterBody_pop) %>%
  # additional metadata
  mutate(ContactPersonFirst = "Mike",
         ContactPersonLast  = "Ackerman",
         ContactPhone       = "208-634-5290",
         ContactEmail       = "mikea@nezperce.org",
         ContactAgency      = "Nez Perce Tribe",
         ContactAgy         = "NPT",
         SubmitAgency       = "NPT",
         HLI                = "NOSA",
         NullRecord         = "No",
         DataStatus         = "Reviewed",
         IndicatorLocation  = "npt-cdms.nezperce.org",
         MetricLocation     = "npt-cdms.nezperce.org",
         MeasureLocation    = "npt-cdms.nezperce.org",
         OtherDataSources   = "IDFG, ODFW, WDFW, Biomark, QCI, SBT, CTUIR",
         Publish            = "Yes",
         # set UpdDate in Script 02 only for records submitted.
         DataEntry          = "Mike Ackerman",
         DataEntryNote      = "Information compiled using results stored in the SnakeRiverFishStatus and code in the NPT_CAX GitHub repositories.")

srfs_prep_4_cax2 = srfs_prep_4_cax %>%
  # in any case where the "Portion" estimate is 0, I don't want to report the expanded estimate.
  group_by(CommonName, CommonPopName, SpawningYear) %>%
  mutate(portion0 = any(PopFit == "Portion" & NOSAIJ == 0, na.rm = TRUE)) %>%
  filter(!(portion0 & PopFit == "Same")) %>% # if group Portion estimate is 0, remove the Same record
  mutate(BestValue = if_else(PopFit == "Portion" & NOSAIJ == 0, "Yes", BestValue)) %>% # and mark the Portion estimate as BestValue
  select(-portion0) %>%
  ungroup() %>%
  # add a comment for SF Clearwater populations using SC1 estimate
  mutate(
    Comments = if_else(
      CommonPopName %in% c("CRSFC-s", "SCUMA") & pop_sites == "SC1",
      paste0(
        "Estimate reflects escapement past SC1 which occurs downstream of the population boundary. ",
        coalesce(Comments, "")
      ),
      Comments
    )
  )

# match persistent TimeSeriesIDs to records after applying all reporting rules; PopFit can change over time, it is NOT part of the time-series key
missing_ts = srfs_prep_4_cax2 %>%
  distinct(across(all_of(ts_key))) %>%
  anti_join(ts_tbl, by = ts_key)

if (nrow(missing_ts) > 0) {
  print(missing_ts, n = Inf)
  stop("New time series require reviewed TimeSeriesID assignments.")
}

srfs_prep_4_cax2 = srfs_prep_4_cax2 %>%
  left_join(ts_tbl, 
            by = ts_key, 
            relationship = "many-to-one") %>%
  left_join(sr_pop_df,
            by = c("CommonName", "CommonPopName", "PopID"),
            relationship = "many-to-one") %>%
  mutate(CompilerRecordID = paste0(TimeSeriesID, "-", SpawningYear)) %>%
  arrange(CommonName, CommonPopName, SpawningYear, MethodNumber)

# QC required metadata and numerical estimates before preparing an output
record_key = c(ts_key, "SpawningYear")
stopifnot(!anyDuplicated(srfs_prep_4_cax2[record_key]),
          !anyDuplicated(srfs_prep_4_cax2$CompilerRecordID))

qc_required = srfs_prep_4_cax2 %>%
  filter(if_any(c(PopID, TimeSeriesID, Run, ESUDPS, RecoveryDomain,
                  MajorPopGroup, WaterBody, PopFit, EscapementLong,
                  EscapementLat, NOSAIJ, NOSAIJLowerLimit, NOSAIJUpperLimit),
                ~ is.na(.x) | as.character(.x) == "") |
           NOSAIJLowerLimit < 0 |
           NOSAIJ < NOSAIJLowerLimit | NOSAIJ > NOSAIJUpperLimit) %>%
  select(all_of(record_key), PopID, TimeSeriesID, Run, ESUDPS, WaterBody,
         PopFit, EscapementLong, EscapementLat, NOSAIJ, NOSAIJLowerLimit,
         NOSAIJUpperLimit)

# report age-proportion departures from one
age_p_cols = c(paste0("Age", 2:10, "Prop"), "Age11PlusProp")
age_p_qc = srfs_prep_4_cax2 %>%
  mutate(has_age_info = if_any(all_of(age_p_cols), ~ !is.na(.x)),
         age_p_sum = rowSums(across(all_of(age_p_cols)), na.rm = TRUE)) %>%
  filter(has_age_info, !between(age_p_sum, 0.99, 1.01)) %>%
  select(all_of(record_key), all_of(age_p_cols), age_p_sum)

# re-order & add missing columns
srfs_to_cax = apply_cax_des_col_order(srfs_prep_4_cax2, nosa_des_spec) %>%
  select(all_of(nosa_des_spec$field), ContactAgy, HLI, DataEntryNote)

# and QC against CAX Data Exchange Standards
qc_report = qc_against_des_spec(srfs_to_cax, nosa_des_spec)

record_counts = srfs_to_cax %>%
  count(CommonName, MetaComments, PopFit, BestValue)

print(record_counts, n = Inf)
print(qc_required,   n = Inf)
print(qc_report,     n = Inf)
print(age_p_qc,      n = Inf)

# stop if required-field or DES QC checks fail
if (nrow(qc_required) > 0 || nrow(qc_report) > 0) {
  stop("Resolve required-field and DES QC issues before proceeding.")
}

# compile prepared NOSA records and supporting information
prepared_nosa = list(
  source_files  = basename(srfs_results_files),
  prepared_dttm = Sys.time(),
  records       = srfs_to_cax,
  qc = list(
    record_counts      = record_counts,
    required_fields    = qc_required,
    des_fields         = qc_report,
    age_proportions    = age_p_qc
  )
)

# save prepared records for Script 02
out_dir   = here("output", "SRFS_NOSA", "prepared")
timestamp = format(Sys.time(), "%Y%m%d_%H%M")
saveRDS(
  prepared_nosa,
  file.path(out_dir, paste0("prepared_nosa_", timestamp, ".rds"))
)

# END SCRIPT

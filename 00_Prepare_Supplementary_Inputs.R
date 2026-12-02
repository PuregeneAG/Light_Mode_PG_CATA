# Prepare analysis inputs exclusively from the publication supplementary tables.
# Source workbooks are read only. No private participant key is required.
args <- commandArgs(trailingOnly = FALSE)
script <- sub('^--file=', '', grep('^--file=', args, value = TRUE)[1])
code_dir <- dirname(normalizePath(script, mustWork = TRUE))
user_args <- commandArgs(trailingOnly = TRUE)
supp_dir <- if (length(user_args)) normalizePath(user_args[1], mustWork = TRUE) else
  file.path(code_dir, 'SUPPLEMENTARY_DATA')
required <- c('readxl', 'dplyr', 'writexl')
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop('Install required packages: ', paste(missing, collapse = ', '))
suppressPackageStartupMessages(library(dplyr))

read_supp <- function(n, sheet) readxl::read_excel(
  file.path(supp_dir, paste0('Supplementary_Table_S', n, '.xlsx')),
  sheet = sheet, .name_repair = 'minimal', trim_ws = FALSE)
save_input <- function(x, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  writexl::write_xlsx(x, path)
}
check_ids <- function(x, label) {
  if (!'Participant_ID' %in% names(x)) stop(label, ': Participant_ID missing')
  ids <- trimws(as.character(x$Participant_ID))
  if (anyNA(ids) || any(!nzchar(ids)) || anyDuplicated(ids))
    stop(label, ': missing or duplicated participant IDs')
  x$Participant_ID <- ids
  x
}
validation <- file.path(code_dir, '01_PHASE1_VALIDATION')
t1 <- check_ids(read_supp(3, 'T1_Raw'), 'T1')
t2 <- check_ids(read_supp(3, 'T2_Raw'), 'T2')
stopifnot(nrow(t1) == 10L, nrow(t2) == 10L,
          setequal(t1$Participant_ID, t2$Participant_ID))
save_input(t1, file.path(validation, '01_RAW_DATA', 'Raw_Data_T1.xlsx'))
save_input(t2, file.path(validation, '01_RAW_DATA', 'Raw_Data_T2.xlsx'))
mapping1 <- read_supp(2, 'Phase1') %>%
  transmute(LM_Code = as.character(`LM Code`), GID = as.character(GID)) %>%
  filter(grepl('^[0-9]+$', LM_Code), !is.na(GID))
stopifnot(nrow(mapping1) == 12L, !anyDuplicated(mapping1$LM_Code))
save_input(mapping1, file.path(validation, '02_LM_TO_GID_MAPPING', 'LM_to_GID_Master_Mapping.xlsx'))
dir.create(file.path(validation, '04_PROCESSED_DATA'), showWarnings = FALSE)

deployment <- file.path(code_dir, '02_BREEDING_POPULATION_DEPLOYMENT')
mapping2 <- read_supp(4, 'Master_LM_GID_Mapping') %>%
  select(Session, LM_Code, GID, Harvest_Batch) %>%
  filter(grepl('^Day[0-9]+_(AM|PM)$', Session), !is.na(LM_Code), !is.na(GID)) %>%
  mutate(across(everything(), as.character))
stopifnot(nrow(mapping2) == 86L, n_distinct(mapping2$GID) == 50L,
          !anyDuplicated(mapping2$LM_Code))
save_input(mapping2, file.path(deployment, '00_SHARED_INPUTS', 'LM_Code_to_GID_Mapping.xlsx'))
sessions <- sort(unique(mapping2$Session))
stopifnot(length(sessions) == 9L)
for (session in sessions) {
  raw <- check_ids(read_supp(5, session), session)
  questions <- grep('Select all parental', names(raw), value = TRUE)
  codes <- sub('.*LM_([0-9]+).*', '\\1', questions)
  stopifnot(setequal(codes, mapping2$LM_Code[mapping2$Session == session]))
  save_input(raw, file.path(deployment, '01_SESSION_INPUTS', session,
                           paste0('PG_Collection_Aroma_', session, '.xlsx')))
}
message('Prepared 2 validation sessions and 9 deployment sessions from S2-S5. Source tables unchanged.')

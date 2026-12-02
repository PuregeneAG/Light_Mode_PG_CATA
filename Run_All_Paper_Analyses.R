# Run from Terminal: Rscript --vanilla /path/to/Light_Mode_Code_Package/Run_All_Paper_Analyses.R
# Optional first argument: directory containing Supplementary_Table_S2.xlsx through S5.xlsx.
# Inputs and outputs are generated locally; nothing is uploaded.
file_arg <- grep('^--file=', commandArgs(FALSE), value = TRUE)
if (!length(file_arg)) stop('Run with Rscript, as described in README.md.')
code_dir <- dirname(normalizePath(sub('^--file=', '', file_arg[1])))
logs <- file.path(code_dir, 'RUN_LOGS')
dir.create(logs, showWarnings = FALSE)
required <- c('readxl','dplyr','tidyr','stringr','ggplot2','forcats','ggtext',
              'writexl','patchwork','purrr','lme4','broom.mixed','scales',
              'rstudioapi','tidyverse','vegan','FactoMineR','factoextra','ggrepel')
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop('Install missing R packages before running: ', paste(missing, collapse=', '))
run <- function(relative, extra = character(), label = tools::file_path_sans_ext(basename(relative))) {
  message('Running ', label)
  status <- system2(file.path(R.home('bin'), 'Rscript'),
                    c('--vanilla', shQuote(file.path(code_dir, relative)), shQuote(extra)),
                    stdout=file.path(logs, paste0(label,'.log')),
                    stderr=file.path(logs, paste0(label,'.log')))
  if (status != 0L) stop(label, ' failed. See RUN_LOGS/',label,'.log')
}
run('00_Prepare_Supplementary_Inputs.R', commandArgs(TRUE))
run('01_PHASE1_VALIDATION/01_SESSION_PROCESSING/T1_Session_Dec_2025_9_Cat.R')
run('01_PHASE1_VALIDATION/01_SESSION_PROCESSING/T2_Session_Jan_2026_9_Cat.R')
stats <- sort(list.files(file.path(code_dir,'01_PHASE1_VALIDATION/02_STATISTICAL_ANALYSIS'),
                         pattern='\\.R$', full.names=FALSE))
for (s in stats) run(file.path('01_PHASE1_VALIDATION/02_STATISTICAL_ANALYSIS',s))
sessions <- sort(list.dirs(file.path(code_dir,'02_BREEDING_POPULATION_DEPLOYMENT/01_SESSION_INPUTS'),
                          recursive=FALSE, full.names=TRUE))
for (s in sessions) run('02_BREEDING_POPULATION_DEPLOYMENT/01_SESSION_PROCESSING/Light_Mode_PG_CATA_Session_Analysis_9_Categories.R',
                       s, paste0('Deployment_',basename(s)))
run('02_BREEDING_POPULATION_DEPLOYMENT/02_COMBINE_SESSIONS/03_Combine_Session_Percentage_Outputs.R')
run('02_BREEDING_POPULATION_DEPLOYMENT/03_POPULATION_ANALYSIS/01_Heatmap.R')
run('02_BREEDING_POPULATION_DEPLOYMENT/03_POPULATION_ANALYSIS/02_Correspondence_Analysis.R')
run('02_BREEDING_POPULATION_DEPLOYMENT/04_ANCHOR_REPRODUCIBILITY/Anchor_Analysis.R')
run('Collect_Paper_Outputs.R')
write.csv(data.frame(Package=required, Version=vapply(required,function(x) as.character(packageVersion(x)),character(1))),
          file.path(logs,'Verification_Package_Versions.csv'), row.names=FALSE)
writeLines(c('Verification environment (not a reconstruction of historical versions).',
             capture.output(sessionInfo())),file.path(logs,'Verification_sessionInfo.txt'))
message('All analyses completed. Published source files and supplied publication figures were not overwritten.')

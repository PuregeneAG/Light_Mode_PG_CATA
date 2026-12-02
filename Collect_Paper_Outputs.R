# Assemble newly calculated outputs for review without overwriting the supplied package.
file_arg <- grep('^--file=', commandArgs(FALSE), value=TRUE)
code_dir <- dirname(normalizePath(sub('^--file=', '', file_arg[1])))
target <- file.path(code_dir, 'REPRODUCED_OUTPUTS')
figs <- file.path(target,'FIGURES'); tabs <- file.path(target,'TABLES')
dir.create(figs, recursive=TRUE, showWarnings=FALSE)
dir.create(tabs, recursive=TRUE, showWarnings=FALSE)
stats <- file.path(code_dir,'01_PHASE1_VALIDATION/02_STATISTICAL_ANALYSIS/OUTPUTS')
dep <- file.path(code_dir,'02_BREEDING_POPULATION_DEPLOYMENT')
paths <- c(
  Figure_02=file.path(stats,'01_BRAY_CURTIS/Fig3_BrayCurtis_StructuralSimilarity_T1_vs_T2_clean.pdf'),
  Figure_03=file.path(stats,'03_JACCARD_ENTROPY/Figure_03_Within_Panelist_Jaccard_by_Sample.pdf'),
  Figure_04=file.path(stats,'04_MIXED_MODEL_FOREST_PLOT/Figure_06_ForestPlot_MixedModel_OR.pdf'),
  Figure_05=file.path(dep,'03_POPULATION_ANALYSIS/OUTPUTS/HEATMAP/PG_Aroma_Heatmap_AllDays_LM_only.pdf'),
  Figure_06=file.path(dep,'03_POPULATION_ANALYSIS/OUTPUTS/CORRESPONDENCE_ANALYSIS/Figure_07_CA_LightMode_Aroma_Fingerprints_9Cat.pdf'),
  Figure_07=file.path(dep,'04_ANCHOR_REPRODUCIBILITY/OUTPUTS/Supp_Anchor_Fingerprint_Heatmap_FIXED.pdf'),
  Supplementary_Figure_S3=file.path(stats,'06_CONSENSUS_STABILITY/Supplementary_Figure_S3_Consensus_Stability.pdf'),
  Supplementary_Figure_S4=file.path(stats,'02_CATEGORY_CHANGES/Fig4_DeltaProportion_Heatmap_T2_minus_T1_clean.pdf'),
  Supplementary_Figure_S5=file.path(stats,'03_JACCARD_ENTROPY/Supplementary_Figure_S5_Panelist_Consistency.pdf'),
  Supplementary_Figure_S6=file.path(dep,'04_ANCHOR_REPRODUCIBILITY/OUTPUTS/Supp_Anchor_Fingerprint_LinePlot_FIXED.pdf'),
  Supplementary_Figure_S7=file.path(dep,'04_ANCHOR_REPRODUCIBILITY/OUTPUTS/Supp_Anchor_BrayCurtis_Similarity_FIXED.pdf'))
stopifnot(all(file.exists(paths)))
stopifnot(all(file.copy(paths,file.path(figs,paste0(names(paths),'.pdf')),overwrite=TRUE)))
stopifnot(file.copy(file.path(stats,'03_JACCARD_ENTROPY/Table2_WithinSession_Entropy_Jaccard.xlsx'),file.path(tabs,'Table2_Reproduced.xlsx'),overwrite=TRUE))
stopifnot(file.copy(file.path(stats,'05_MIXED_MODEL_TABLE/Table3_Category_Timepoint_Effects.xlsx'),file.path(tabs,'Table3_Reproduced.xlsx'),overwrite=TRUE))
s6 <- s7 <- s8 <- list()
for (time in c('T1','T2')) {
  folder <- file.path(code_dir,'01_PHASE1_VALIDATION/04_PROCESSED_DATA',paste0(time,'_OUTPUTS'))
  s6[[time]] <- readxl::read_excel(file.path(folder,'Max_Aroma_Summary.xlsx'))
  s7[[paste0(time,'_Percent_Long')]] <- readxl::read_excel(file.path(folder,'Aroma_Category_Percentages.xlsx'),sheet='Category_Percent_Long')
  for (type in c('CATA','Ammonia')) {
    x <- readxl::read_excel(file.path(folder,'Panelist_Raw_Votes.xlsx'),sheet=paste0(type,'_votes'))
    x <- x[,c('PanelistID','LM',if(type=='CATA') 'Category' else 'IsYes')]
    names(x)[1] <- 'Participant_ID'
    s8[[paste0(time,'_',type,'_Votes')]] <- x
  }
}
writexl::write_xlsx(s6,file.path(tabs,'Supplementary_Table_S6_Reproduced.xlsx'))
writexl::write_xlsx(s7,file.path(tabs,'Supplementary_Table_S7_Reproduced.xlsx'))
writexl::write_xlsx(s8,file.path(tabs,'Supplementary_Table_S8_Reproduced.xlsx'))
stopifnot(file.copy(file.path(dep,'04_ANCHOR_REPRODUCIBILITY/OUTPUTS/Anchor_Analysis_v2_FIXED_Supplementary_Tables.xlsx'),
          file.path(tabs,'Supplementary_Table_S9_Reproduced.xlsx'),overwrite=TRUE))
message('Collected 11 statistical figures, Tables 2-3 and S6-S9 into REPRODUCED_OUTPUTS.')
message('Table 1, Tables S1-S5 and Figures 1/S1/S2 are source/reference material, not statistical outputs.')

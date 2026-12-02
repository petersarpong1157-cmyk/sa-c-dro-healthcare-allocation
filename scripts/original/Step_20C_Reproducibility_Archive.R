local({
library(data.table)
p <- normalizePath(file.path(Sys.getenv('USERPROFILE'),'OneDrive','Desktop','US_Healthcare_AI_Research'),winslash='/',mustWork=TRUE)
md5 <- function(x) unname(tools::md5sum(x))
a <- file.path(p,'05_Data_Audit','Final_Methodological_Audit')
t <- file.path(p,'12_Tables','GADCO_Final')
m <- fread(file.path(t,'Publication_Output_Manifest.csv'))
stopifnot(nrow(m)==20L,!anyDuplicated(m$path))
# Resolve only the expected publication folders, not arbitrary manifest paths.
f <- file.path(p,ifelse(grepl('^F[0-9]',basename(m$path)),'11_Figures','12_Tables'),'GADCO_Final',basename(m$path))
stopifnot(all(file.exists(f)),identical(md5(f),m$md5),sum(grepl('\\.pdf$',f))==6L,sum(grepl('\\.png$',f))==6L,sum(grepl('\\.csv$',f))==8L)
cat('20 PUBLICATION ARTIFACTS: PASS\n')
am <- fread(file.path(a,'Final_Audit_Provenance.csv')); af <- file.path(a,am$filename)
stopifnot(nrow(am)==9L,all(file.exists(af)),identical(md5(af),am$md5))
cat('9 AUDIT OUTPUTS: PASS\n')
# Frozen inputs for the final metric audit; local inventory only.
source_names <- c('Frozen_Observed_Decision_Node_Evaluation.parquet','GADCO_Node_Plans.parquet','GADCO_Cross_Scenario_Evaluation.parquet','GADCO_Equity_Protocol.rds','Allocation_ZCTA_Nodes.parquet','Allocation_Demand_Interval_Scenarios.parquet','Independent_Test_Interval_Evaluation.parquet','US_AI_ZCTA_2025_Approved_Target_Register.parquet','Observed_Paired_Service_Gains.csv')
h <- c('d91b3bd9abce1ee8dd199d39d1991df8','4ecaf0ffe5cabfc30fdd753ba242fd99','b5c6af2078e1592d776e30d50dab9ab5','f940ae73316e5d7c94e04ca8a472c36a','389372e8b831288d792534ab0ac8ef08','e0b3da05f361e972ba84a3ecfc113adb','f2c59d342907c3bff6beeaf005a655b6','f176f7939fae076e475b75506069943c','24f27078df7ccedc052595a8e7c4ffd9')
opt <- file.path(p,'09_Spatial_Optimization')
sf <- c(file.path(opt,'Stage6_Frozen_Decision_Evaluation',source_names[1]),file.path(opt,'Stage5_GADCO_Equity',source_names[2:4]),file.path(opt,'Stage1_Decision_Inputs',source_names[5:6]),file.path(p,'08_Conformal_Prediction','Stage4_Independent_Test',source_names[7]),file.path(p,'02_Processed_Data',source_names[8]),file.path(p,'05_Data_Audit','AI_Optimization_Audit','Stage6_Frozen_Decision_Evaluation',source_names[9]))
stopifnot(all(file.exists(sf)),identical(md5(sf),h))
cat('9 FROZEN AUDIT INPUTS: PASS\n')
root <- file.path(p,'15_Reproducibility_Archive');dir.create(root,recursive=TRUE,showWarnings=FALSE)
out <- file.path(root,paste0('GADCO_Local_Archive_',format(Sys.time(),'%Y%m%d_%H%M%S')))
stopifnot(!file.exists(out));dir.create(out)
rel <- function(x) substring(normalizePath(x,winslash='/',mustWork=TRUE),nchar(p)+2L)
copy_checked <- function(src,dst){dir.create(dirname(dst),recursive=TRUE,showWarnings=FALSE);stopifnot(file.copy(src,dst,overwrite=FALSE),identical(md5(src),md5(dst)))}
# Preserve project-relative folder structure so the audit inputs can be relocated together.
allf <- unique(c(f,af,sf,file.path(a,'Final_Audit_Provenance.csv'),file.path(a,'R_Session_Info.txt'),file.path(t,'Publication_Output_Manifest.csv')))
stopifnot(all(file.exists(allf)))
for(x in allf) copy_checked(x,file.path(out,'frozen_project',rel(x)))
# Collect exact known successful script names, without guessing which duplicate is correct.
script_names <- c('Step_17D_Adaptive_Conformal_FIXED.R','Step_17E_Independent_Spatial_Test.R','Step_18A_Spatial_Allocation_Inputs.R','Step_18B_Deterministic_Allocation.R','Step_18C_Robust_Spatial_Allocation.R','Step_18D_Distributionally_Robust_Allocation.R','Step_19A_GADCO_Equity_Allocation_FIXED.R','Step_19B_Frozen_Decision_Evaluation.R','Step_20A_Final_Methodological_Audit.R','Step_20B_Publication_Figures_Tables.R','Step_20C_Reproducibility_Archive.R')
roots <- c(file.path(p,'03_R_Scripts'),file.path(Sys.getenv('USERPROFILE'),'Downloads'))
files <- unique(unlist(lapply(roots,function(d) if(dir.exists(d)) list.files(d,pattern='\\.[Rr]$',recursive=TRUE,full.names=TRUE) else character())))
reg <- rbindlist(lapply(script_names,function(n){hits <- files[basename(files)==n];if(!length(hits)) return(data.table(filename=n,status='MISSING',copies=0L,md5=NA_character_));hh <- md5(hits);if(length(unique(hh))!=1L)return(data.table(filename=n,status='CONFLICTING_COPIES',copies=length(hits),md5=NA_character_));copy_checked(hits[1],file.path(out,'scripts',n));data.table(filename=n,status='COPIED',copies=length(hits),md5=hh[1])}))
fwrite(reg,file.path(out,'Script_Inventory.csv'));print(reg)
# Earlier pipeline scripts are inventoried, not automatically included (may contain credentials).
project_scripts <- files[startsWith(normalizePath(files,winslash='/',mustWork=TRUE),paste0(p,'/03_R_Scripts/'))]
fwrite(data.table(path=if(length(project_scripts))rel(project_scripts) else character(),md5=md5(project_scripts)),file.path(out,'Earlier_Project_Script_Inventory.csv'))
capture.output(sessionInfo(),file=file.path(out,'Archive_R_Session_Info.txt'))
writeLines(c('GADCO LOCAL FROZEN-RESULTS ARCHIVE','PRIVATE WORKING COPY: review before public release.','Includes verified final figures, tables, audit outputs, nine frozen audit inputs and available named scripts.','No raw source data or complete upstream pipeline is included. No API keys or environment files intentionally collected.','Review all copied scripts, data and metadata for credentials, personal paths and redistribution rights before sharing.','Original scripts retain local Windows paths; adjust project root in a separate working copy before rerunning.','Publication and audit manifests preserve original provenance; use Archive_Manifest.csv for relocated file checks.','No model refitting, reoptimization, or independent end-to-end reproduction performed.','Observed utilization is not unmet clinical need; scenario probabilities are illustrative.','Missing or conflicting scripts are listed in Script_Inventory.csv.','Do not describe this archive as an independently executable full replication package.'),file.path(out,'README.txt'))
ff <- list.files(out,recursive=TRUE,full.names=TRUE,all.files=TRUE,no..=TRUE);ff <- ff[!dir.exists(ff)]
manifest <- data.table(relative_path=substring(normalizePath(ff,winslash='/',mustWork=TRUE),nchar(normalizePath(out,winslash='/',mustWork=TRUE))+2L),bytes=file.info(ff)$size,md5=md5(ff))
fwrite(manifest,file.path(out,'Archive_Manifest.csv'))
stopifnot(identical(md5(file.path(out,manifest$relative_path)),manifest$md5),identical(md5(f),m$md5),identical(md5(af),am$md5),identical(md5(sf),h))
cat('\nSTEP 20C LOCAL ARCHIVE COMPLETE\nPUBLICATION AND AUDIT INTEGRITY: PASS\nARCHIVE COPY INTEGRITY: PASS\nFILES VERIFIED:',nrow(manifest),'\nSCRIPTS COPIED:',sum(reg$status=='COPIED'),'/',nrow(reg),'\nSCRIPT GAPS:',sum(reg$status!='COPIED'),'\nNO END-TO-END INDEPENDENT RERUN\nARCHIVE DIRECTORY:',out,'\n')
})

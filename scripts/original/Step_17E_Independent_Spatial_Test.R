local({
library(data.table)
library(arrow)
p <- file.path(Sys.getenv('USERPROFILE'),'OneDrive','Desktop','US_Healthcare_AI_Research')
s <- file.path(p,'08_Conformal_Prediction','Stage3_Adaptive_Conformal')
o <- file.path(p,'08_Conformal_Prediction','Stage4_Independent_Test')
a <- file.path(p,'05_Data_Audit','AI_Conformal_Audit','Stage4_Independent_Test')
for(d in c(o,a)) dir.create(d,recursive=TRUE,showWarnings=FALSE)
f <- c(file.path(s,c('Adaptive_LOSO_Diagnostics.parquet','Adaptive_Outcome_Free_Test_Intervals.parquet','Combined_Adaptive_Outcome_Free_Test_Intervals.parquet','Frozen_Adaptive_Conformal_Bundle.rds')),file.path(p,'02_Processed_Data',c('US_AI_ZCTA_2025_Approved_Target_Register.parquet','US_AI_ZCTA_Frozen_Spatial_Partitions.parquet','US_AI_ZCTA_Spatial_Experiment_Index.parquet')))
h <- c('524d90fbb36f7fc265419b975ec03520','cee67e87e33be2c86a5087f704124be2','f45377f0f32a3b4560c5164d311c56d1','546986b2f1e4a4d46b9c38f69ed32b76','f176f7939fae076e475b75506069943c','30e4072e5dfb236fa8b4c3e8996af0dc','088a589b6bc4a034abe415d553d031fd')
md5 <- function(x) unname(tools::md5sum(x))
stopifnot(all(file.exists(f)))
source_audit <- data.table(filename=basename(f),expected=h,actual=md5(f))
print(source_audit); stopifnot(identical(md5(f),h))
fwrite(source_audit,file.path(a,'Source_Integrity.csv'))
cat('FROZEN SOURCE INTEGRITY: PASS\n')
D <- as.data.table(read_parquet(f[3])); SP <- as.data.table(read_parquet(f[6])); I <- as.data.table(read_parquet(f[7]))
ids <- I[partition=='TEST' & eligible_model_outcome==TRUE,ZCTA]
g <- c('model','method','nominal_level')
stopifnot(length(ids)==4366L,!anyDuplicated(ids),!anyDuplicated(SP$ZCTA),!anyDuplicated(I$ZCTA),nrow(D)==235764L, setequal(D$ZCTA,ids),all(D$partition=='TEST'),!any(D$test_outcome_evaluated),!anyDuplicated(D[,c('ZCTA',g),with=FALSE]),all(is.finite(D$prediction_lower)),all(is.finite(D$prediction_upper)),all(D$prediction_lower>=0),all(D$prediction_upper>=D$prediction_lower))
counts <- D[,.N,by=g]; stopifnot(nrow(counts)==54L,all(counts$N==4366L),setequal(D$nominal_level,c(.8,.9,.95)))
stopifnot(all(SP$partition[match(ids,SP$ZCTA)]=='TEST'))
# Freeze evaluation protocol before reading outcomes. No model selection or refitting.
protocol <- list(primary_level=.9,primary_metrics=c('containment','worst_score'),secondary_levels=c(.8,.95),reference_model='QRF_ENDPOINT',reference_method='CQR_SUPPRESSION_AWARE',all_methods=counts,source_hashes=h,selection_on_test=FALSE,coverage_tolerance=1e-8)
if(file.exists(file.path(a,'Frozen_Test_Evaluation_Protocol.rds'))) {
 old <- readRDS(file.path(a,'Frozen_Test_Evaluation_Protocol.rds')); stopifnot(identical(old$source_hashes,h),identical(old$primary_level,.9),identical(old$primary_metrics,protocol$primary_metrics))
} else saveRDS(protocol,file.path(a,'Frozen_Test_Evaluation_Protocol.rds'))
cat('54 FROZEN SPECIFICATIONS VERIFIED; OPENING TEST OUTCOMES\n')
Y <- as.data.table(read_parquet(f[5])); stopifnot(!anyDuplicated(Y$ZCTA)); Y <- Y[match(ids,Y$ZCTA)]
stopifnot(identical(Y$ZCTA,ids),all(Y$outcome_available),sum(Y$exact_outcome)==2217L,sum(Y$interval_outcome)==2149L,all(xor(Y$exact_outcome,Y$interval_outcome)),all(is.finite(Y$target_lower_per_1000)),all(is.finite(Y$target_upper_per_1000)),all(Y$target_lower_per_1000>=0),all(Y$target_upper_per_1000>=Y$target_lower_per_1000),all(is.finite(Y$reference_population)),all(Y$reference_population>0),all(Y$target_lower_per_1000[Y$exact_outcome]==Y$target_exact_per_1000[Y$exact_outcome]),all(Y$target_upper_per_1000[Y$exact_outcome]==Y$target_exact_per_1000[Y$exact_outcome]),all(is.na(Y$target_exact_per_1000[Y$interval_outcome])))
ix <- match(D$ZCTA,Y$ZCTA); stopifnot(!anyNA(ix))
D[,`:=`(target_lower=Y$target_lower_per_1000[ix],target_upper=Y$target_upper_per_1000[ix],exact_outcome=Y$exact_outcome[ix],reference_population=Y$reference_population[ix],states=SP$states[match(ZCTA,SP$ZCTA)],test_outcome_evaluated=TRUE)]
stopifnot(!anyNA(D$states),setequal(unique(unlist(strsplit(D$states,';',fixed=TRUE))),c('06','10','12','15','32','40','50','55')))
D[,`:=`(width=prediction_upper-prediction_lower,containment=prediction_lower<=target_lower+1e-8 & prediction_upper>=target_upper-1e-8,intersection=prediction_lower<=target_upper+1e-8 & prediction_upper>=target_lower-1e-8)]
D[,`:=`(best_score=width+2/(1-nominal_level)*pmax(prediction_lower-target_upper,target_lower-prediction_upper,0),worst_score=width+2/(1-nominal_level)*pmax(prediction_lower-target_lower,target_upper-prediction_upper,0))]
stopifnot(all(D$best_score<=D$worst_score+1e-8),all(!D$containment|D$intersection),all(D[exact_outcome==TRUE,containment==intersection]),all(D[exact_outcome==TRUE,abs(best_score-worst_score)<1e-8]))
D[,pop_group:=cut(reference_population,c(0,100,1000,10000,Inf),labels=c('P1','P2','P3','P4'),include.lowest=TRUE)]
metrics <- function(z,groups) z[,.(n=.N,exact_n=sum(exact_outcome),containment=mean(containment),possible_coverage=mean(intersection),exact_coverage=if(any(exact_outcome)) mean(containment[exact_outcome]) else NA_real_,mean_width=mean(width),median_width=as.numeric(median(width)),population_weighted_width=weighted.mean(width,reference_population),population_weighted_containment=weighted.mean(containment,reference_population),best_score=mean(best_score),worst_score=mean(worst_score),population_weighted_score=weighted.mean(worst_score,reference_population)),by=groups]
M <- metrics(D,g); M[,coverage_gap:=containment-nominal_level]
G <- metrics(D,c(g,'pop_group')); H <- metrics(D,c(g,'states')); E <- metrics(D,c(g,'exact_outcome'))
J <- H[!grepl(';',states,fixed=TRUE),.(jurisdictions=.N,state_balanced_coverage=mean(containment),worst_state_coverage=min(containment),state_balanced_score=mean(worst_score)),by=g]
stopifnot(nrow(M)==54L,all(M$n==4366L),all(J$jurisdictions==8L))
# Paired differences in worst-case scores are descriptive; also compute sharp bounds
# on actual interval-score gains over the same latent target, at each piecewise-linear knot.
R <- D[model=='QRF_ENDPOINT' & method=='CQR_SUPPRESSION_AWARE',.(ZCTA,nominal_level,ref_lo=prediction_lower,ref_hi=prediction_upper,ref_score=worst_score,ref_contain=containment)]
P <- merge(D,R,by=c('ZCTA','nominal_level'),sort=FALSE); stopifnot(nrow(P)==nrow(D))
clip <- function(x,l,u) pmin(pmax(x,l),u)
knots <- with(P,cbind(target_lower,target_upper,clip(prediction_lower,target_lower,target_upper),clip(prediction_upper,target_lower,target_upper),clip(ref_lo,target_lower,target_upper),clip(ref_hi,target_lower,target_upper)))
score <- function(y,l,u,lev) u-l+2/(1-lev)*pmax(l-y,y-u,0)
gains <- vapply(seq_len(ncol(knots)),function(j) with(P,score(knots[,j],ref_lo,ref_hi,nominal_level)-score(knots[,j],prediction_lower,prediction_upper,nominal_level)),numeric(nrow(P)))
P[,`:=`(gain_lower=apply(gains,1,min),gain_upper=apply(gains,1,max))]
K <- P[,.(n=.N,mean_gain_lower=mean(gain_lower),mean_gain_upper=mean(gain_upper),worst_score_gain=mean(ref_score-worst_score),containment_gain=mean(as.numeric(containment)-as.numeric(ref_contain)),population_weighted_gain_lower=weighted.mean(gain_lower,reference_population),population_weighted_gain_upper=weighted.mean(gain_upper,reference_population)),by=g]
stopifnot(all(K$mean_gain_lower<=K$mean_gain_upper+1e-8),all(abs(K[model=='QRF_ENDPOINT' & method=='CQR_SUPPRESSION_AWARE',mean_gain_lower])<1e-8))
setorder(M,nominal_level,worst_score)
cat('\n90% INDEPENDENT TEST LEADERBOARD\n'); print(M[nominal_level==.9,.(model,method,n,containment,possible_coverage,exact_coverage,mean_width,worst_score,population_weighted_score)],nrows=30)
cat('\n90% STATE BALANCED RESULTS\n'); print(J[nominal_level==.9],nrows=30)
cat('\n90% PAIRED COMPARISONS AGAINST GLOBAL ENDPOINT CQR\n'); print(K[nominal_level==.9],nrows=30)
cat('\n90% ENDPOINT CQR POPULATION RESULTS\n'); print(G[nominal_level==.9 & model=='QRF_ENDPOINT'],nrows=40)
cat('\n90% ENDPOINT CQR STATE RESULTS\n'); print(H[nominal_level==.9 & model=='QRF_ENDPOINT'],nrows=60)
# Export complete evaluation and preserve all methods, not only the best test result.
tables <- list(Test_Interval_Metrics=M,Test_Population_Metrics=G,Test_State_Metrics=H,Test_Outcome_Subgroup_Metrics=E,Test_State_Balanced_Metrics=J,Test_Paired_Score_Gain_Bounds=K)
for(nm in names(tables)) fwrite(tables[[nm]],file.path(a,paste0(nm,'.csv')))
out <- file.path(o,'Independent_Test_Interval_Evaluation.parquet'); write_parquet(D,out)
chk <- as.data.table(read_parquet(out)); stopifnot(identical(names(chk),names(D)),nrow(chk)==nrow(D))
for(nm in names(D)) stopifnot(isTRUE(all.equal(chk[[nm]],D[[nm]],tolerance=0,check.attributes=FALSE)))
stopifnot(identical(md5(f),h))
final <- data.table(test_zctas=length(ids),exact_outcomes=sum(Y$exact_outcome),interval_outcomes=sum(Y$interval_outcome),specifications=nrow(M),evaluation_rows=nrow(D),source_integrity='PASS',output_validation='PASS',test_outcomes_evaluated=TRUE,models_refitted=FALSE,test_based_tuning=FALSE,exchangeability_verified=FALSE)
fwrite(final,file.path(a,'Final_Independent_Test_Summary.csv')); capture.output(sessionInfo(),file=file.path(a,'R_Session_Info.txt'))
paths <- c(out,file.path(a,paste0(names(tables),'.csv')),file.path(a,'Frozen_Test_Evaluation_Protocol.rds'))
prov <- data.table(filename=basename(paths),md5=md5(paths)); fwrite(prov,file.path(a,'Test_Output_Provenance.csv'))
print(final); print(prov)
cat('\nINDEPENDENT SPATIAL TEST EVALUATION COMPLETE\nNO MODEL REFITTING OR TEST-BASED TUNING\nNO FORMAL SPATIAL COVERAGE GUARANTEE CLAIMED\n')
})

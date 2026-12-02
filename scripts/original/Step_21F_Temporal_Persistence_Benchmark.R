local({
  library(data.table)
  library(arrow)
  root <- file.path(Sys.getenv('USERPROFILE'),'OneDrive','Desktop','US_Healthcare_AI_Research')
  p <- file.path(root,'02_Processed_Data')
  f <- c(file.path(p,c('US_AI_UDS_Temporal_Target_Register.parquet','US_AI_ZCTA_2025_Approved_Target_Register.parquet','US_AI_ZCTA_Spatial_Experiment_Index.parquet','US_AI_ZCTA_Frozen_Spatial_Partitions.parquet')),file.path(root,'08_Conformal_Prediction','Stage4_Independent_Test','Independent_Test_Interval_Evaluation.parquet'))
  expected <- c('a0bc5e4105e38bf6b548385b714d1c42','f176f7939fae076e475b75506069943c','088a589b6bc4a034abe415d553d031fd','30e4072e5dfb236fa8b4c3e8996af0dc','f2c59d342907c3bff6beeaf005a655b6')
  stopifnot(all(file.exists(f)))
  actual <- unname(tools::md5sum(f)); print(data.table(file=basename(f),expected,actual)); stopifnot(identical(actual,expected))
  cat('FROZEN SOURCE INTEGRITY: PASS\n')
  T <- as.data.table(read_parquet(f[1])); Y <- as.data.table(read_parquet(f[2])); I <- as.data.table(read_parquet(f[3])); S <- as.data.table(read_parquet(f[4])); E <- as.data.table(read_parquet(f[5]))
  for (d in list(T,Y,I,S)) stopifnot(!anyDuplicated(d$ZCTA))
  stopifnot(all(c('available_2024','available_2025','exact_2024','exact_2025','lower_2024','upper_2024','lower_2025','upper_2025','common_population_denominator') %in% names(T)))
  D <- merge(I[eligible_model_outcome==TRUE & partition %in% c('CALIBRATION','TEST'),.(ZCTA,partition)],Y[,.(ZCTA,reference_population,target_lower_per_1000,target_upper_per_1000,exact_outcome)],by='ZCTA')
  D <- merge(D,T[,.(ZCTA,available_2024,available_2025,exact_2024,exact_2025,lower_2024,upper_2024,lower_2025,upper_2025,common_population_denominator)],by='ZCTA')
  D <- merge(D,S[,.(ZCTA,states)],by='ZCTA')
  stopifnot(nrow(D[partition=='TEST'])==4366L,nrow(D[partition=='CALIBRATION'])==4126L,all(D$available_2025),all(D$exact_2025==D$exact_outcome))
  # Verify temporal units against the approved 2025 target; never silently rescale.
  close <- function(a,b) all(is.finite(a)&is.finite(b)&abs(a-b)<=1e-7*pmax(1,abs(b)))
  stopifnot(close(D$lower_2025,D$target_lower_per_1000),close(D$upper_2025,D$target_upper_per_1000))
  # Common denominator is checked if stored as a numeric population or logical flag.
  if(is.logical(D$common_population_denominator)) stopifnot(all(D$common_population_denominator)) else if(is.numeric(D$common_population_denominator)) stopifnot(close(D$common_population_denominator,D$reference_population)) else stop('Unexpected denominator schema; inspect source before proceeding.')
  A <- D[,.(eligible=.N,matched=sum(available_2024==TRUE),both_exact=sum(available_2024==TRUE & exact_2024==TRUE & exact_2025==TRUE,na.rm=TRUE)),by=partition]
  print(A)
  D <- D[available_2024==TRUE]; stopifnot(all(is.finite(D$lower_2024)),all(is.finite(D$upper_2024)),all(D$lower_2024>=0),all(D$upper_2024>=D$lower_2024),all(D$lower_2024[D$exact_2024]==D$upper_2024[D$exact_2024]))
  C <- D[partition=='CALIBRATION']; B <- D[partition=='TEST']; stopifnot(nrow(C)>0,nrow(B)>0)
  # Nonnegative expansion score: containment of the entire next-year interval.
  C[,score:=pmax(lower_2024-lower_2025,upper_2025-upper_2024,0)]
  levels <- c(.8,.9,.95)
  Q <- rbindlist(lapply(levels,function(lev){k<-ceiling((nrow(C)+1)*lev); stopifnot(k<=nrow(C)); data.table(nominal_level=lev,n_cal=nrow(C),rank=k,expansion=sort(C$score)[k])}))
  print(Q)
  P <- rbindlist(lapply(seq_len(nrow(Q)),function(j){q<-Q$expansion[j]; lev<-Q$nominal_level[j]; rbind(B[,.(ZCTA,nominal_level=lev,method='HISTORICAL_INTERVAL_RAW',prediction_lower=lower_2024,prediction_upper=upper_2024)],B[,.(ZCTA,nominal_level=lev,method='HISTORICAL_INTERVAL_CALIBRATED',prediction_lower=pmax(0,lower_2024-q),prediction_upper=upper_2024+q)])}))
  AI <- E[model=='QRF_ENDPOINT' & method %in% c('CQR_SUPPRESSION_AWARE','POPULATION_CQR') & ZCTA %in% B$ZCTA,.(ZCTA,nominal_level,method,prediction_lower,prediction_upper)]
  stopifnot(nrow(AI)==6L*nrow(B))
  V <- merge(rbind(P,AI),B[,.(ZCTA,states,reference_population,exact_2024,exact_2025,lower_2024,lower_2025,upper_2025)],by='ZCTA')
  stopifnot(nrow(V)==12L*nrow(B),!anyDuplicated(V[,.(ZCTA,nominal_level,method)]))
  V[,`:=`(width=prediction_upper-prediction_lower,containment=prediction_lower<=lower_2025+1e-8 & prediction_upper>=upper_2025-1e-8,possible=prediction_lower<=upper_2025+1e-8 & prediction_upper>=lower_2025-1e-8)]
  V[,worst_score:=width+2/(1-nominal_level)*pmax(prediction_lower-lower_2025,upper_2025-prediction_upper,0)]
  V[,best_score:=width+2/(1-nominal_level)*pmax(prediction_lower-upper_2025,lower_2025-prediction_upper,0)]
  metrics <- function(d,grp) d[,.(n=.N,containment=mean(containment),possible_coverage=mean(possible),mean_width=mean(width),mean_worst_score=mean(worst_score),mean_best_score=mean(best_score),population_weighted_worst_score=weighted.mean(worst_score,reference_population)),by=grp]
  M <- metrics(V,c('nominal_level','method')); G <- metrics(V,c('nominal_level','method','exact_2024','exact_2025')); H <- metrics(V,c('nominal_level','method','states'))
  # Exact persistence point error; AI interval midrange is a derived point comparator, not a fitted conditional mean.
  X <- B[exact_2024 & exact_2025]; stopifnot(nrow(X)>0)
  Z <- AI[nominal_level==.9 & ZCTA %in% X$ZCTA,.(ZCTA,method,prediction=(prediction_lower+prediction_upper)/2)]
  Z <- rbind(Z,X[,.(ZCTA,method='EXACT_HISTORICAL_POINT',prediction=lower_2024)])
  Z <- merge(Z,X[,.(ZCTA,truth=lower_2025,reference_population)],by='ZCTA')
  PM <- Z[,.(n=.N,MAE=mean(abs(prediction-truth)),RMSE=sqrt(mean((prediction-truth)^2)),weighted_MAE=weighted.mean(abs(prediction-truth),reference_population)),by=method]
  # Paired worst-score differences on identical cases; descriptive, not statistical inference.
  R <- V[method=='HISTORICAL_INTERVAL_CALIBRATED',.(ZCTA,nominal_level,persistence_score=worst_score)]
  J <- merge(V,R,by=c('ZCTA','nominal_level')); J[,gain:=persistence_score-worst_score]
  K <- J[,.(n=.N,mean_AI_gain=mean(gain),weighted_gain=weighted.mean(gain,reference_population)),by=.(nominal_level,method)]
  stopifnot(all(is.finite(V$worst_score)),all(V$best_score<=V$worst_score+1e-8),all(V$width>=0),all(V$containment<=V$possible))
  o <- file.path(root,'05_Data_Audit','AI_Temporal_Persistence_Benchmark'); dir.create(o,recursive=TRUE,showWarnings=FALSE)
  out <- list(Matched_Sample=A,Calibration_Thresholds=Q,Interval_Metrics=M,Reporting_Subgroup_Metrics=G,State_Metrics=H,Exact_Point_Metrics=PM,Paired_Worst_Score_Gains=K)
  for(nm in names(out)) fwrite(out[[nm]],file.path(o,paste0(nm,'.csv')))
  write_parquet(V,file.path(o,'Matched_Test_Evaluation.parquet'))
  saveRDS(list(source_hashes=actual,levels=levels,thresholds=Q,score='nonnegative endpoint expansion',retrospective=TRUE,additional_information='2024 reported utilization',test_tuning=FALSE),file.path(o,'Persistence_Protocol.rds'))
  paths <- c(file.path(o,paste0(names(out),'.csv')),file.path(o,c('Matched_Test_Evaluation.parquet','Persistence_Protocol.rds')))
  fwrite(data.table(filename=basename(paths),md5=unname(tools::md5sum(paths))),file.path(o,'Output_Manifest.csv'))
  cat('\nMATCHED 90% INTERVAL COMPARISON\n'); print(M[nominal_level==.9]); cat('\nEXACT POINT COMPARISON\n'); print(PM); cat('\nPAIRED WORST SCORE GAINS (positive favors alternative)\n'); print(K[nominal_level==.9]); cat('\nSTEP 21F TEMPORAL PERSISTENCE BENCHMARK COMPLETE\nSOURCE INTEGRITY: PASS\nNO EXISTING AI REFITTING OR ALLOCATION REOPTIMIZATION\nRETROSPECTIVE ADDITIONAL-INFORMATION BENCHMARK\nOUTPUT:',o,'\n')
})

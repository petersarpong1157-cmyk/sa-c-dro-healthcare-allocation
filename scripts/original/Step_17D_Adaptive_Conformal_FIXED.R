local({
library(data.table)
library(arrow)
p <- file.path(Sys.getenv('USERPROFILE'),'OneDrive','Desktop','US_Healthcare_AI_Research')
s <- file.path(p,'08_Conformal_Prediction','Stage2_Conformalized_Quantile_Regression')
o <- file.path(p,'08_Conformal_Prediction','Stage3_Adaptive_Conformal')
a <- file.path(p,'05_Data_Audit','AI_Conformal_Audit','Stage3_Adaptive_Conformal')
for(d in c(o,a)) dir.create(d,recursive=TRUE,showWarnings=FALSE)
f <- c(file.path(s,c('CQR_Calibration_Scores.parquet','CQR_Outcome_Free_Test_Intervals.parquet','Combined_Conformal_Outcome_Free_Test_Intervals.parquet')),file.path(p,'02_Processed_Data','US_AI_ZCTA_Approved_Predictor_Matrix.parquet'))
h <- c('1769fecf06cae8eaadf8b204b25a1058','6ec58d35caa555d3fc493171f34657f3','2c47daa3f5869dd9ed2581f9c0ee25f4','a8d2d0841a3aea9fd7a5249a563bcce2')
md5 <- function(x) unname(tools::md5sum(x))
stopifnot(all(file.exists(f)),identical(md5(f),h))
cat('SOURCE INTEGRITY: PASS\n')
C <- as.data.table(read_parquet(f[1]))
T <- as.data.table(read_parquet(f[2]))
B <- as.data.table(read_parquet(f[3]))
X <- as.data.table(read_parquet(f[4]))
C <- C[model=='QRF_ENDPOINT']
T <- T[model=='QRF_ENDPOINT' & method=='UNCALIBRATED']
stopifnot(nrow(C)==12378L,nrow(T)==13098L,nrow(B)==196470L,!anyDuplicated(X$ZCTA),!anyDuplicated(C[,.(ZCTA,nominal_level)]),!anyDuplicated(T[,.(ZCTA,nominal_level)]),length(intersect(C$ZCTA,T$ZCTA))==0L)
# Recover population from approved log predictor only after verifying its definition.
cp <- X$log_population[match(C$ZCTA,X$ZCTA)]
stopifnot(all(is.finite(cp)))
err <- c(LOG=max(abs(exp(cp)-C$reference_population)),LOG1P=max(abs(expm1(cp)-C$reference_population)))
stopifnot(min(err)<0.001)
inv <- if(names(which.min(err))=='LOG') exp else expm1
T[,reference_population:=round(inv(X$log_population[match(ZCTA,X$ZCTA)]))]
stopifnot(all(is.finite(T$reference_population)),all(T$reference_population>0))
# Density cut point uses calibration covariates only, one row per ZCTA.
C[,density:=X$log_population_density[match(ZCTA,X$ZCTA)]]
T[,density:=X$log_population_density[match(ZCTA,X$ZCTA)]]
# Missing density remains an explicit category; small cells use population fallback.
group <- function(z) as.character(cut(z,c(0,100,1000,10000,Inf),labels=c('P1','P2','P3','P4'),include.lowest=TRUE))
C[,pop_group:=group(reference_population)]; T[,pop_group:=group(reference_population)]
stopifnot(!anyNA(C$pop_group),!anyNA(T$pop_group))
levs <- c(.8,.9,.95)
methods <- c('GLOBAL_CQR','POPULATION_CQR','WIDTH_NORMALIZED_CQR','POP_DENSITY_NORMALIZED_CQR')
# Fixed numerical width floor, in reports per 1000. No target-dependent scale.
scale_width <- function(D) pmax(D$initial_upper-D$initial_lower,1)
qfun <- function(x,lev){stopifnot(length(x)>0,all(is.finite(x))); k<-ceiling((length(x)+1)*lev-1e-12); if(k>length(x)) Inf else sort(x,partial=k)[k]}
fit <- function(D,method,lev){
  stopifnot(nrow(D)>0)
  norm <- method %in% c('WIDTH_NORMALIZED_CQR','POP_DENSITY_NORMALIZED_CQR')
  d <- copy(D)
  d[,score:=maximum_admissible_score / if(norm) scale_width(d) else 1]
  den <- d$density[is.finite(d$density)]
  cutpoint <- if(length(den)) median(den) else 0
  d[,density_group:=fifelse(!is.finite(density),'MISSING',fifelse(density<=cutpoint,'LOW','HIGH'))]
  d[,cell:=paste(pop_group,density_group,sep=':')]
  pop <- d[,.(n=.N,q=qfun(score,lev)),by=pop_group]
  cell <- d[,.(n=.N,q=qfun(score,lev)),by=cell]
  list(method=method,level=lev,normalized=norm,density_cut=cutpoint,global=qfun(d$score,lev),pop=pop,cell=cell,min_n=100L)
}
apply_fit <- function(D,F){
  q <- rep(F$global,nrow(D)); origin <- rep('GLOBAL',nrow(D))
  if(F$method %in% c('POPULATION_CQR','POP_DENSITY_NORMALIZED_CQR')){
    ix<-match(D$pop_group,F$pop$pop_group); ok<-!is.na(ix)&F$pop$n[ix]>=F$min_n&is.finite(F$pop$q[ix]); q[ok]<-F$pop$q[ix[ok]]; origin[ok]<-'POPULATION'
  }
  if(F$method=='POP_DENSITY_NORMALIZED_CQR'){
    dg<-ifelse(!is.finite(D$density),'MISSING',ifelse(D$density<=F$density_cut,'LOW','HIGH'))
    ix<-match(paste(D$pop_group,dg,sep=':'),F$cell$cell); ok<-!is.na(ix)&F$cell$n[ix]>=F$min_n&is.finite(F$cell$q[ix]); q[ok]<-F$cell$q[ix[ok]]; origin[ok]<-'POP_DENSITY'
  }
  delta<-q*if(F$normalized) scale_width(D) else 1
  lo<-pmax(0,D$initial_lower-delta); hi<-D$initial_upper+delta
  bad<-lo>hi; center<-D$initial_lower+(D$initial_upper-D$initial_lower)/2
  lo[bad]<-center[bad]; hi[bad]<-center[bad]
  stopifnot(all(is.finite(lo)),all(is.finite(hi)),all(lo<=hi))
  data.table(ZCTA=D$ZCTA,model='QRF_ENDPOINT',method=F$method,nominal_level=F$level,prediction_lower=lo,prediction_upper=hi,threshold=q,threshold_source=origin,empty_repaired=bad)
}
nest <- function(D){setorder(D,method,ZCTA,nominal_level); D[,prediction_lower:=cummin(prediction_lower),by=.(method,ZCTA)]; D[,prediction_upper:=cummax(prediction_upper),by=.(method,ZCTA)]; D}
# Leave-one-state-out diagnostics: multi-state ZCTAs excluded from BOTH fitting and evaluation.
S <- C[!grepl(';',states,fixed=TRUE)]
states <- sort(unique(S$states)); stopifnot(length(states)==8L)
R <- list(); k<-0L
for(st in states){
  cat('HELD-OUT CALIBRATION STATE:',st,'\n')
  for(m in methods) for(lev in levs){
    tr<-S[states!=st & abs(nominal_level-lev)<1e-10]; va<-S[states==st & abs(nominal_level-lev)<1e-10]
    stopifnot(length(intersect(tr$ZCTA,va$ZCTA))==0L)
    z<-apply_fit(va,fit(tr,m,lev)); z[,`:=`(states=st,reference_population=va$reference_population,pop_group=va$pop_group,target_lower=va$target_lower,target_upper=va$target_upper,exact_outcome=va$exact_outcome)]
    k<-k+1L; R[[k]]<-z
  }
}
D<-nest(rbindlist(R)); stopifnot(nrow(D)==4125L*12L)
D[,`:=`(containment=prediction_lower<=target_lower+1e-8 & prediction_upper>=target_upper-1e-8,intersection=prediction_lower<=target_upper+1e-8 & prediction_upper>=target_lower-1e-8,width=prediction_upper-prediction_lower)]
D[,worst_score:=width+2/(1-nominal_level)*pmax(prediction_lower-target_lower,target_upper-prediction_upper,0)]
metrics<-function(D,g) D[,.(n=.N,containment=mean(containment),possible_coverage=mean(intersection),exact_coverage=if(any(exact_outcome)) mean(containment[exact_outcome]) else NA_real_,mean_width=mean(width),worst_score=mean(worst_score),population_weighted_score=weighted.mean(worst_score,reference_population)),by=g]
M<-metrics(D,c('method','nominal_level')); G<-metrics(D,c('method','nominal_level','pop_group')); H<-metrics(D,c('method','nominal_level','states'))
J<-H[,.(state_balanced_coverage=mean(containment),worst_state_coverage=min(containment),state_balanced_score=mean(worst_score)),by=.(method,nominal_level)]
cat('\n90% LEAVE-ONE-STATE-OUT RESULTS\n'); print(M[abs(nominal_level-.9)<1e-10]); print(J[abs(nominal_level-.9)<1e-10]); print(G[abs(nominal_level-.9)<1e-10]); print(H[abs(nominal_level-.9)<1e-10 & states=='02'])
# Freeze every method; do not choose using test outcomes.
fits<-list(); R<-list(); k<-0L
for(m in methods) for(lev in levs){
  tr<-C[abs(nominal_level-lev)<1e-10]; te<-T[abs(nominal_level-lev)<1e-10]
  F<-fit(tr,m,lev); k<-k+1L; fits[[paste(m,lev,sep=':')]]<-F; R[[k]]<-apply_fit(te,F)
}
A<-nest(rbindlist(R)); A[,`:=`(partition='TEST',test_outcome_evaluated=FALSE)]
# Global CQR is a reproduction control, not a duplicate new benchmark.
old<-B[model=='QRF_ENDPOINT' & method=='CQR_SUPPRESSION_AWARE']; new<-A[method=='GLOBAL_CQR']; setorder(old,ZCTA,nominal_level); setorder(new,ZCTA,nominal_level)
stopifnot(identical(old$ZCTA,new$ZCTA),identical(old$nominal_level,new$nominal_level),max(abs(old$prediction_lower-new$prediction_lower))<1e-8,max(abs(old$prediction_upper-new$prediction_upper))<1e-8)
cat('GLOBAL CQR REPRODUCTION: PASS\n')
fields<-c('ZCTA','partition','model','method','nominal_level','prediction_lower','prediction_upper','test_outcome_evaluated')
combined<-rbindlist(list(B[,fields,with=FALSE],A[method!='GLOBAL_CQR',fields,with=FALSE]))
stopifnot(nrow(A)==52392L,nrow(combined)==235764L,!anyDuplicated(combined[,.(ZCTA,model,method,nominal_level)]),all(combined$prediction_lower>=0),all(combined$prediction_upper>=combined$prediction_lower),!any(combined$test_outcome_evaluated))
paths<-file.path(o,c('Adaptive_LOSO_Diagnostics.parquet','Adaptive_Outcome_Free_Test_Intervals.parquet','Combined_Adaptive_Outcome_Free_Test_Intervals.parquet','Frozen_Adaptive_Conformal_Bundle.rds'))
for(i in 1:3){ obj<-list(D,A,combined)[[i]]; write_parquet(obj,paths[i]); chk<-as.data.table(read_parquet(paths[i])); stopifnot(identical(names(chk),names(obj)),nrow(chk)==nrow(obj)); for(nm in names(obj)) stopifnot(isTRUE(all.equal(chk[[nm]],obj[[nm]],tolerance=0,check.attributes=FALSE))) }
saveRDS(list(fits=fits,source_md5=h,methods=methods,levels=levs,test_outcomes_used=FALSE,exchangeability_verified=FALSE),paths[4])
# data.table internal self-reference pointers are not stable across RDS serialization.
# Verify all substantive parameters exactly, including every table column.
restored <- readRDS(paths[4])
stopifnot(identical(names(restored$fits), names(fits)),
          identical(restored$source_md5, h), identical(restored$methods, methods),
          identical(restored$levels, levs), identical(restored$test_outcomes_used, FALSE),
          identical(restored$exchangeability_verified, FALSE))
for (nm in names(fits)) {
  original <- fits[[nm]]; saved <- restored$fits[[nm]]
  stopifnot(identical(names(original), names(saved)))
  for (field in names(original)) {
    x <- original[[field]]; y <- saved[[field]]
    if (is.data.table(x)) {
      stopifnot(is.data.table(y), identical(dim(x), dim(y)), identical(names(x), names(y)))
      for (column in names(x)) stopifnot(identical(x[[column]], y[[column]]))
    } else stopifnot(identical(x, y))
  }
}
# Independently reapply every restored fit to outcome-free test features.
replayed <- nest(rbindlist(lapply(restored$fits, function(F) {
  apply_fit(T[abs(nominal_level-F$level)<1e-10], F)
})))
replayed[,`:=`(partition='TEST',test_outcome_evaluated=FALSE)]
stopifnot(identical(names(replayed), names(A)), nrow(replayed)==nrow(A))
for (nm in names(A)) stopifnot(identical(replayed[[nm]], A[[nm]]))
stopifnot(identical(md5(f),h))
cat('SAVED CALIBRATION PARAMETERS AND TEST PREDICTION REPRODUCTION: PASS\n')
for(nm in c('M','G','H','J')) fwrite(get(nm),file.path(a,paste0('Adaptive_LOSO_',nm,'.csv')))
fwrite(data.table(filename=basename(paths),md5=md5(paths)),file.path(a,'Adaptive_Output_Provenance.csv'))
cat('\nADAPTIVE CALIBRATION COMPLETE\nSOURCE INTEGRITY: PASS\nOUTPUT VALIDATION: PASS\nLOSO DIAGNOSTICS:',nrow(D),'\nCOMBINED TEST SPECIFICATIONS: 54\nOUTCOME-FREE TEST INTERVALS:',nrow(combined),'\nNO TEST OUTCOMES EVALUATED\nNO FORMAL SPATIAL COVERAGE GUARANTEE CLAIMED\n'); print(data.table(filename=basename(paths),md5=md5(paths)))
})

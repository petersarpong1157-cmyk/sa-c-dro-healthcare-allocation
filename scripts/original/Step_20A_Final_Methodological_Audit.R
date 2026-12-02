local({
library(data.table)
library(arrow)
p <- file.path(Sys.getenv('USERPROFILE'),'OneDrive','Desktop','US_Healthcare_AI_Research')
opt <- file.path(p,'09_Spatial_Optimization')
au <- file.path(p,'05_Data_Audit')
o <- file.path(au,'Final_Methodological_Audit')
dir.create(o,recursive=TRUE,showWarnings=FALSE)
f <- c(file.path(opt,'Stage6_Frozen_Decision_Evaluation','Frozen_Observed_Decision_Node_Evaluation.parquet'),
 file.path(opt,'Stage5_GADCO_Equity',c('GADCO_Node_Plans.parquet','GADCO_Cross_Scenario_Evaluation.parquet','GADCO_Equity_Protocol.rds')),
 file.path(opt,'Stage1_Decision_Inputs',c('Allocation_ZCTA_Nodes.parquet','Allocation_Demand_Interval_Scenarios.parquet')),
 file.path(p,'08_Conformal_Prediction','Stage4_Independent_Test','Independent_Test_Interval_Evaluation.parquet'),
 file.path(p,'02_Processed_Data','US_AI_ZCTA_2025_Approved_Target_Register.parquet'),
 file.path(au,'AI_Optimization_Audit','Stage6_Frozen_Decision_Evaluation','Observed_Paired_Service_Gains.csv'))
h <- c('d91b3bd9abce1ee8dd199d39d1991df8','4ecaf0ffe5cabfc30fdd753ba242fd99','b5c6af2078e1592d776e30d50dab9ab5','f940ae73316e5d7c94e04ca8a472c36a','389372e8b831288d792534ab0ac8ef08','e0b3da05f361e972ba84a3ecfc113adb','f2c59d342907c3bff6beeaf005a655b6','f176f7939fae076e475b75506069943c','24f27078df7ccedc052595a8e7c4ffd9')
md5 <- function(x) unname(tools::md5sum(x))
stopifnot(all(file.exists(f)))
source_audit <- data.table(filename=basename(f),expected=h,actual=md5(f))
print(source_audit);stopifnot(identical(md5(f),h))
cat('FROZEN SOURCE INTEGRITY: PASS\n')
read <- function(k) as.data.table(read_parquet(f[k]))
D <- read(1); Z <- read(2); C <- read(3); P <- readRDS(f[4]); N <- read(5); A <- read(6); T <- read(7); Y <- read(8); old <- fread(f[9])
n <- 4366L; B <- P$budget
stopifnot(nrow(D)==39L*n,nrow(Z)==39L*n,nrow(C)==1092L,nrow(T)==54L*n,nrow(N)==n,nrow(A)==18L*n,abs(B-1076349.1)<1,!anyDuplicated(D[,.(policy,ZCTA)]),!anyDuplicated(Z[,.(policy,ZCTA)]),!anyDuplicated(Y$ZCTA),!anyDuplicated(N$ZCTA),!anyDuplicated(T[,.(ZCTA,model,method,nominal_level)]))
ids <- N$ZCTA; Y <- Y[match(ids,Y$ZCTA)]
stopifnot(identical(Y$ZCTA,ids),sum(Y$exact_outcome)==2217L,sum(Y$interval_outcome)==2149L,all(Y$reference_population==N$reference_population))
L <- Y$target_lower_per_1000*Y$reference_population/1000; U <- Y$target_upper_per_1000*Y$reference_population/1000
stopifnot(all(is.finite(L)),all(is.finite(U)),all(L>=0),all(U>=L),sum(L)>0)
# Reconstruct every stored node-level metric from original outcomes and plans.
J <- merge(D,Z[,.(policy,ZCTA,stored_plan=planned_service,reference_midrange)],by=c('policy','ZCTA'))
i <- match(J$ZCTA,ids); stopifnot(nrow(J)==39L*n,!anyNA(i),all(J$exact_outcome==Y$exact_outcome[i]),all(J$reference_population==N$reference_population[i]),all(J$states==N$states[i]),max(abs(J$planned_service-J$stored_plan))<1e-7,max(abs(J$observed_lower-L[i]))<1e-7,max(abs(J$observed_upper-U[i]))<1e-7)
J[,`:=`(lo=pmin(stored_plan,L[i]),hi=pmin(stored_plan,U[i]))]
stopifnot(max(abs(J$lo-J$realized_service_lower))<1e-7,max(abs(J$hi-J$realized_service_upper))<1e-7,max(abs(J$shortfall_lower-pmax(L[i]-J$stored_plan,0)))<1e-7,max(abs(J$shortfall_upper-pmax(U[i]-J$stored_plan,0)))<1e-7,max(abs(J$unused_lower-pmax(J$stored_plan-U[i],0)))<1e-7,max(abs(J$unused_upper-pmax(J$stored_plan-L[i],0)))<1e-7)
cat('ALL NODE SERVICE AND SHORTFALL IDENTITIES: PASS\n')
# Exact extrema of aggregate usable-service fraction over Cartesian bounds.
# For r in [0,1], min_y [min(x,y)-r*y] occurs at an endpoint;
# max_y occurs at an endpoint or x clipped to [L,U]. Bisection finds the root.
ratio_bounds <- function(x,l,u){
 stopifnot(sum(l)>0,all(x>=-1e-7));x<-pmax(x,0);k<-pmin(pmax(x,l),u)
 root <- function(maximize){a<-0;b<-1;for(it in seq_len(55L)){r<-(a+b)/2;fl<-pmin(x,l)-r*l;fu<-pmin(x,u)-r*u;v<-if(maximize)sum(pmax(fl,fu,pmin(x,k)-r*k)) else sum(pmin(fl,fu));if(v>=0)a<-r else b<-r};(a+b)/2}
 c(root(FALSE),root(TRUE))
}
stopifnot(max(abs(ratio_bounds(c(1,3),c(2,4),c(2,4))-4/6))<1e-12)
sharp <- J[, {r<-ratio_bounds(stored_plan,observed_lower,observed_upper); .(sharp_fraction_lower=r[1],sharp_fraction_upper=r[2],conservative_lower=sum(lo)/sum(observed_upper),conservative_upper=min(1,sum(hi)/sum(observed_lower)))},by=policy]
stopifnot(all(sharp$sharp_fraction_lower>=sharp$conservative_lower-1e-10),all(sharp$sharp_fraction_upper<=sharp$conservative_upper+1e-10),all(sharp$sharp_fraction_lower<=sharp$sharp_fraction_upper+1e-10))
# Paired gain bounds, recomputed independently for all 117 comparisons.
refs <- c('DET_07','DRO_01_R050','ROB_01'); principal <- 'EQ_01_F08'
plans <- split(J[,.(ZCTA,stored_plan)],J$policy)
vec <- function(id){d<-plans[[id]];d$stored_plan[match(ids,d$ZCTA)]}
paired <- function(id,ref,keep){x<-vec(id)[keep];b<-vec(ref)[keep];l<-L[keep];u<-U[keep];dl<-pmin(x,l)-pmin(b,l);du<-pmin(x,u)-pmin(b,u);data.table(policy=id,reference=ref,n=length(keep),gain_lower=sum(pmin(dl,du)),gain_upper=sum(pmax(dl,du)))}
allpairs <- rbindlist(lapply(names(plans),function(id)rbindlist(lapply(refs,function(ref)paired(id,ref,seq_len(n))))))
K <- merge(allpairs,old,by=c('policy','reference'));stopifnot(nrow(K)==117L,max(abs(K$gain_lower-K$service_gain_lower))<1e-6,max(abs(K$gain_upper-K$service_gain_upper))<1e-6)
cat('117 PAIRED SERVICE GAINS REPRODUCED: PASS\n')
states <- c('06','10','12','15','32','40','50','55')
membership <- strsplit(as.character(N$states),';',fixed=TRUE)
stopifnot(setequal(unique(unlist(membership)),states))
# Delete each state, including any multi-state ZCTA touching that state.
# Fixed policies only: no re-solving and no rescaling budgets.
loso <- rbindlist(lapply(states,function(st){keep<-which(!vapply(membership,function(x)st%in%x,logical(1)));v<-rbindlist(lapply(refs,function(ref)paired(principal,ref,keep)));v[,excluded_state:=st];v}))
# State-level paired gains (single-state ZCTAs only); multi-state nodes retained nationally.
state_gain <- rbindlist(lapply(states,function(st){v<-rbindlist(lapply(refs,function(ref)paired(principal,ref,which(N$states==st))));v[,states:=st];v}))
# Recompute common seven scenario quota attainment directly from original scenario vectors.
R <- A[model=='QRF_ENDPOINT' & method=='CQR_SUPPRESSION_AWARE']; R<-R[match(ids,R$ZCTA)];stopifnot(identical(R$ZCTA,ids))
mid<-R$planning_midrange; pg<-cut(N$reference_population,c(0,100,1000,10000,Inf),labels=paste0('P',1:4),include.lowest=TRUE)
S<-cbind(LOWER=R$lower_report_equivalents,MIDRANGE=mid,UPPER=R$upper_report_equivalents)
for(g in levels(pg)){v<-mid;v[pg==g]<-R$upper_report_equivalents[pg==g];S<-cbind(S,v);colnames(S)[ncol(S)]<-paste0('UPPER_',g)}
Q<-sweep(S,2,colSums(S),'/')*B
sc<-rbindlist(lapply(names(plans),function(id){x<-vec(id);data.table(policy=id,scenario=colnames(S),quota_recomputed=colSums(pmin(Q,matrix(x,n,ncol(Q))))/B)}))
cc<-merge(sc,C[evaluation_method=='CQR_SUPPRESSION_AWARE'],by=c('policy','scenario'));stopifnot(nrow(cc)==273L,max(abs(cc$quota_recomputed-cc$quota_attainment))<1e-8)
frontier<-sc[,.(worst=min(quota_recomputed),mean=mean(quota_recomputed)),by=policy]
groups<-J[,.(fraction=sum(stored_plan)/sum(reference_midrange)),by=.(policy,population_group)]
eq<-groups[,.(minimum=min(fraction),maximum=max(fraction),gap=max(fraction)-min(fraction)),by=policy]
frontier<-merge(frontier,eq,by='policy')
cat('273 COMMON SCENARIO QUOTAS REPRODUCED: PASS\n')
# Recompute coverage and scores for all frozen intervals.
i<-match(T$ZCTA,ids);stopifnot(!anyNA(i),all(T$reference_population==N$reference_population[i]),max(abs(T$target_lower-Y$target_lower_per_1000[i]))<1e-8,max(abs(T$target_upper-Y$target_upper_per_1000[i]))<1e-8)
T[,`:=`(check_contain=prediction_lower<=target_lower+1e-8 & prediction_upper>=target_upper-1e-8,check_score=prediction_upper-prediction_lower+2/(1-nominal_level)*pmax(prediction_lower-target_lower,target_upper-prediction_upper,0))]
stopifnot(all(T$check_contain==T$containment),max(abs(T$check_score-T$worst_score))<1e-7)
conformal<-T[,.(n=.N,coverage=mean(check_contain),score=mean(check_score)),by=.(model,method,nominal_level)]
stopifnot(nrow(conformal)==54L,all(conformal$n==n))
# Sensitivity of the adaptive advantage to state deletion, fixed intervals only.
base<-T[model=='QRF_ENDPOINT' & method=='CQR_SUPPRESSION_AWARE' & nominal_level==.9,.(ZCTA,base_score=check_score)]
ad<-T[model=='QRF_ENDPOINT' & method%in%c('POPULATION_CQR','POP_DENSITY_NORMALIZED_CQR','WIDTH_NORMALIZED_CQR') & nominal_level==.9]
ad<-merge(ad,base,by='ZCTA');stopifnot(nrow(ad)==3L*n)
ad[,gain:=base_score-check_score]
conf_loso<-rbindlist(lapply(states,function(st){keep<-ids[!vapply(membership,function(x)st%in%x,logical(1))];v<-ad[ZCTA%in%keep,.(n=.N,mean_score_gain=mean(gain),coverage=mean(check_contain)),by=method];v[,excluded_state:=st];v}))
cat('54 CONFORMAL SPECIFICATIONS REPRODUCED: PASS\n')
cat('\nPRINCIPAL SHARP SERVICE FRACTION BOUNDS\n');print(sharp[policy%in%c(principal,refs)])
cat('\nSTATE DELETION SENSITIVITY: PAIRED SERVICE GAINS\n');print(loso,nrows=30)
cat('\nSTATE DELETION SENSITIVITY: CONFORMAL SCORE GAINS\n');print(conf_loso,nrows=30)
cat('\nGLOBAL EQUITY FRONTIER RECOMPUTED\n');print(frontier[policy%in%c('EQ_01_F00','EQ_01_F06','EQ_01_F08','EQ_01_F09')])
out<-list(Source_Integrity=source_audit,Sharp_Service_Fraction_Bounds=sharp,Reproduced_Paired_Service_Gains=allpairs,State_Deletion_Service_Gains=loso,Single_State_Service_Gains=state_gain,Reproduced_Common_Scenario_Quotas=sc,Reproduced_Equity_Frontier=frontier,Reproduced_Conformal_Metrics=conformal,State_Deletion_Conformal_Sensitivity=conf_loso)
paths<-file.path(o,paste0(names(out),'.csv'));for(k in seq_along(paths)){fwrite(out[[k]],paths[k]);stopifnot(nrow(fread(paths[k]))==nrow(out[[k]]))}
stopifnot(identical(md5(f),h));fwrite(data.table(filename=basename(paths),md5=md5(paths)),file.path(o,'Final_Audit_Provenance.csv'))
capture.output(sessionInfo(),file=file.path(o,'R_Session_Info.txt'))
cat('\nSTEP 20A FINAL METHODOLOGICAL AUDIT COMPLETE\nSOURCE INTEGRITY: PASS\nMETRIC REPRODUCTION: PASS\nSTATE DELETION SENSITIVITY COMPLETE\nNO REFITTING OR REOPTIMIZATION\nNO STATISTICAL SIGNIFICANCE OR CLINICAL EFFECTIVENESS CLAIMED\nTHIS IS NOT AN END-TO-END INDEPENDENT RERUN\n')
})

local({
library(data.table); library(arrow)
p <- file.path(Sys.getenv('USERPROFILE'),'OneDrive','Desktop','US_Healthcare_AI_Research')
s <- file.path(p,'09_Spatial_Optimization','Stage1_Decision_Inputs')
g <- file.path(p,'09_Spatial_Optimization','Stage5_GADCO_Equity')
o <- file.path(p,'09_Spatial_Optimization','Stage6_Frozen_Decision_Evaluation')
a <- file.path(p,'05_Data_Audit','AI_Optimization_Audit','Stage6_Frozen_Decision_Evaluation')
for(z in c(o,a)) dir.create(z,recursive=TRUE,showWarnings=FALSE)
md5 <- function(x) unname(tools::md5sum(x))
f <- c(file.path(g,c('GADCO_Node_Plans.parquet','GADCO_Spatial_Flows.parquet','GADCO_Equity_Protocol.rds','GADCO_Cross_Scenario_Evaluation.parquet')),file.path(s,c('Allocation_ZCTA_Nodes.parquet','Allocation_Candidate_Edges.parquet')),file.path(p,'02_Processed_Data',c('US_AI_ZCTA_2025_Approved_Target_Register.parquet','US_AI_ZCTA_Frozen_Spatial_Partitions.parquet','US_AI_ZCTA_Spatial_Experiment_Index.parquet')))
h <- c('4ecaf0ffe5cabfc30fdd753ba242fd99','f1fbdea0f586f2ba6228da0733952fdb','f940ae73316e5d7c94e04ca8a472c36a','b5c6af2078e1592d776e30d50dab9ab5','389372e8b831288d792534ab0ac8ef08','14a73a5e1b86816fee3bb9390527b2a9','f176f7939fae076e475b75506069943c','30e4072e5dfb236fa8b4c3e8996af0dc','088a589b6bc4a034abe415d553d031fd')
stopifnot(all(file.exists(f)),identical(md5(f),h));cat('SOURCE INTEGRITY: PASS\n')
Z <- as.data.table(read_parquet(f[1])); F <- as.data.table(read_parquet(f[2])); P <- readRDS(f[3]); C <- as.data.table(read_parquet(f[4])); N <- as.data.table(read_parquet(f[5])); E <- as.data.table(read_parquet(f[6])); SP <- as.data.table(read_parquet(f[8])); I <- as.data.table(read_parquet(f[9]))
setorder(N,node_index); n <- nrow(N); B <- P$budget; ids <- N$ZCTA
stopifnot(n==4366L,nrow(Z)==39L*n,nrow(C)==1092L,!anyDuplicated(Z[,.(policy,ZCTA)]),!anyDuplicated(ids),identical(as.integer(N$node_index),seq_len(n)),setequal(ids,I[partition=='TEST' & eligible_model_outcome==TRUE,ZCTA]),all(SP$partition[match(ids,SP$ZCTA)]=='TEST'),abs(B-1076349.1)<1)
# Freeze evaluation rules before accessing outcome values. No new solves or policy selection.
protocol <- list(source_md5=h,principal='EQ_01_F08',references=c('DET_07','DRO_01_R050','ROB_01'),budget=B,retrospective=TRUE,no_refitting=TRUE,observed_midpoints_imputed=FALSE,quota_bounds='SEPARABLE_CONSERVATIVE_NOT_SHARP',service_gain_bounds='SHARP_OVER_CARTESIAN_OUTCOME_BOUNDS')
pp <- file.path(o,'Frozen_Decision_Evaluation_Protocol.rds')
if(file.exists(pp)) stopifnot(isTRUE(all.equal(readRDS(pp),protocol,tolerance=0)))
saveRDS(protocol,pp)
agg <- function(v,idx){out<-numeric(n); z<-rowsum(v,idx,reorder=FALSE);out[as.integer(rownames(z))]<-as.numeric(z[,1]);out}
stopifnot(!anyDuplicated(F[,.(policy,demand_index,candidate_index)]),all(is.finite(F$planned_flow)),all(F$planned_flow>=0))
# Confirm every stored flow is on the original 50 km network.
edge <- E[distance_km<=50+1e-9,.(demand_index,candidate_index,distance_km)]
stopifnot(!anyDuplicated(edge[,.(demand_index,candidate_index)]))
ff <- merge(F,edge,by=c('demand_index','candidate_index'),all.x=TRUE,suffixes=c('','_source'))
stopifnot(nrow(ff)==nrow(F),all(is.finite(ff$distance_km_source)),all(abs(ff$distance_km-ff$distance_km_source)<1e-8))
rm(ff,edge,E)
plans <- list()
for(id in unique(Z$policy)){
 z<-Z[policy==id];z<-z[match(ids,z$ZCTA)];x<-F[policy==id]
 stopifnot(identical(z$ZCTA,ids),all(is.finite(z$planned_service)),all(z$planned_service>=-1e-7),max(abs(agg(x$planned_flow,x$demand_index)-z$planned_service))<1e-5,max(abs(agg(x$planned_flow,x$candidate_index)-z$used_capacity))<1e-5,all(z$used_capacity<=z$installed_capacity+1e-5),all(z$installed_capacity<=P$site_ceiling+1e-5),sum(z$installed_capacity)<=B+1e-4,all(z$planned_service<=z$reference_midrange+1e-5))
 plans[[id]]<-z$planned_service
}
cat('ALL 39 FROZEN PLANS AND FLOW CONSTRAINTS: PASS\n')
Y<-as.data.table(read_parquet(f[7]));stopifnot(!anyDuplicated(Y$ZCTA));Y<-Y[match(ids,Y$ZCTA)]
stopifnot(identical(Y$ZCTA,ids),all(Y$outcome_available),sum(Y$exact_outcome)==2217L,sum(Y$interval_outcome)==2149L,all(xor(Y$exact_outcome,Y$interval_outcome)),all(Y$reference_population==N$reference_population))
L<-Y$target_lower_per_1000*Y$reference_population/1000; U<-Y$target_upper_per_1000*Y$reference_population/1000
stopifnot(all(is.finite(L)),all(is.finite(U)),all(L>=0),all(U>=L),all(L[Y$exact_outcome]==U[Y$exact_outcome]),sum(L)>0)
# Quota bounds account for the uncertain denominator. Summing coordinate-wise
# extrema gives valid but generally non-sharp bounds on aggregate attainment.
qlo<-B*L/(L+sum(U)-U);qhi<-B*U/(U+sum(L)-L)
stopifnot(all(is.finite(qlo)),all(is.finite(qhi)),all(qlo<=qhi+1e-8))
D<-rbindlist(lapply(names(plans),function(id){v<-plans[[id]];data.table(policy=id,ZCTA=ids,states=N$states,reference_population=N$reference_population,population_group=cut(N$reference_population,c(0,100,1000,10000,Inf),labels=paste0('P',1:4),include.lowest=TRUE),exact_outcome=Y$exact_outcome,observed_lower=L,observed_upper=U,planned_service=v,realized_service_lower=pmin(v,L),realized_service_upper=pmin(v,U),shortfall_lower=pmax(L-v,0),shortfall_upper=pmax(U-v,0),unused_lower=pmax(v-U,0),unused_upper=pmax(v-L,0),quota_credit_lower=pmin(v,qlo),quota_credit_upper=pmin(v,qhi))}))
stopifnot(nrow(D)==39L*n,all(D$realized_service_lower<=D$realized_service_upper),all(D$shortfall_lower<=D$shortfall_upper))
summarize <- function(T,bycols) T[,.(n=.N,planned=sum(planned_service),observed_demand_lower=sum(observed_lower),observed_demand_upper=sum(observed_upper),served_lower=sum(realized_service_lower),served_upper=sum(realized_service_upper),shortfall_lower=sum(shortfall_lower),shortfall_upper=sum(shortfall_upper),unused_lower=sum(unused_lower),unused_upper=sum(unused_upper),service_fraction_lower=sum(realized_service_lower)/sum(observed_upper),service_fraction_upper=if(sum(observed_lower)>0) min(1,sum(realized_service_upper)/sum(observed_lower)) else 1),by=bycols]
M<-summarize(D,'policy');Q<-D[,.(quota_attainment_lower=sum(quota_credit_lower)/B,quota_attainment_upper=min(1,sum(quota_credit_upper)/B)),by=policy];M<-merge(M,Q,by='policy')
# Endpoint scenarios are not necessarily extrema of normalized service fractions.
EP<-D[,.(lower_endpoint_fraction=sum(realized_service_lower)/sum(observed_lower),upper_endpoint_fraction=sum(realized_service_upper)/sum(observed_upper)),by=policy];M<-merge(M,EP,by='policy')
G<-summarize(D,c('policy','population_group')); ST<-summarize(D,c('policy','states')); EX<-summarize(D,c('policy','exact_outcome'))
# Difference in usable service, min(v,y)-min(b,y), is monotone in y for
# each fixed pair of allocations; endpoints yield sharp Cartesian bounds.
refs<-protocol$references
pairs<-rbindlist(lapply(names(plans),function(id)rbindlist(lapply(refs,function(ref){v<-plans[[id]];b<-plans[[ref]];dl<-pmin(v,L)-pmin(b,L);du<-pmin(v,U)-pmin(b,U);data.table(policy=id,reference=ref,service_gain_lower=sum(pmin(dl,du)),service_gain_upper=sum(pmax(dl,du)),exact_subset_gain=sum(dl[Y$exact_outcome]))}))))
stopifnot(nrow(pairs)==117L,all(pairs$service_gain_lower<=pairs$service_gain_upper+1e-8),all(M$quota_attainment_lower<=M$quota_attainment_upper+1e-8))
cat('OBSERVED OUTCOME BOUNDS: PASS\n');cat('PRINCIPAL RETROSPECTIVE DECISION COMPARISON\n');print(M[policy%in%c(protocol$principal,refs)])
cat('PRINCIPAL PAIRED SERVICE GAINS\n');print(pairs[policy==protocol$principal])
cat('POPULATION GROUP EVALUATION\n');print(G[policy%in%c(protocol$principal,refs)],nrows=20)
path<-file.path(o,'Frozen_Observed_Decision_Node_Evaluation.parquet');write_parquet(D,path);R<-as.data.table(read_parquet(path));stopifnot(nrow(R)==nrow(D),identical(names(R),names(D)));for(nm in names(D))stopifnot(isTRUE(all.equal(R[[nm]],D[[nm]],tolerance=0,check.attributes=FALSE)))
cs<-list(Observed_Decision_Leaderboard=M,Observed_Population_Metrics=G,Observed_State_Metrics=ST,Observed_Reporting_Subgroup_Metrics=EX,Observed_Paired_Service_Gains=pairs);csv<-file.path(a,paste0(names(cs),'.csv'));for(k in seq_along(csv))fwrite(cs[[k]],csv[k]);stopifnot(identical(md5(f),h));out<-c(path,pp,csv);prov<-data.table(filename=basename(out),md5=md5(out));fwrite(prov,file.path(a,'Decision_Evaluation_Provenance.csv'));print(prov);capture.output(sessionInfo(),file=file.path(a,'R_Session_Info.txt'))
cat('STEP 19B FROZEN DECISION EVALUATION COMPLETE\n39 POLICIES EVALUATED\n170274 NODE RECORDS\n117 PAIRED COMPARISONS\nSOURCE INTEGRITY: PASS\nOUTPUT VALIDATION: PASS\nNO REOPTIMIZATION OR MIDPOINT IMPUTATION\nRETROSPECTIVE REPORTED UTILIZATION ONLY\n')
})

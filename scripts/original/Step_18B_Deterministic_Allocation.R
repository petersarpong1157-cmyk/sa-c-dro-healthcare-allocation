local({
library(data.table)
library(arrow)
library(slam)
library(Rglpk)
p <- file.path(Sys.getenv('USERPROFILE'),'OneDrive','Desktop','US_Healthcare_AI_Research')
src <- file.path(p,'09_Spatial_Optimization','Stage1_Decision_Inputs')
o <- file.path(p,'09_Spatial_Optimization','Stage2_Deterministic_Allocation')
a <- file.path(p,'05_Data_Audit','AI_Optimization_Audit','Stage2_Deterministic_Allocation')
for(d in c(o,a)) dir.create(d,recursive=TRUE,showWarnings=FALSE)
md5 <- function(x) unname(tools::md5sum(x))
f <- file.path(src,c('Allocation_ZCTA_Nodes.parquet','Allocation_Demand_Interval_Scenarios.parquet','Allocation_Candidate_Edges.parquet','Proposed_Allocation_Protocol.rds'))
h <- c('389372e8b831288d792534ab0ac8ef08','e0b3da05f361e972ba84a3ecfc113adb','14a73a5e1b86816fee3bb9390527b2a9','daee3a4835bc73d5f4ef8e6d46050084')
stopifnot(all(file.exists(f)),identical(md5(f),h))
cat('SOURCE INTEGRITY: PASS\n')
N <- as.data.table(read_parquet(f[1])); R <- as.data.table(read_parquet(f[2])); E <- as.data.table(read_parquet(f[3])); P <- readRDS(f[4])
setorder(N,node_index); n <- nrow(N)
stopifnot(n==4366L,identical(as.integer(N$node_index),seq_len(n)),!anyDuplicated(N$ZCTA),nrow(R)==78588L,nrow(E)==747232L,!anyDuplicated(E[,.(demand_index,candidate_index)]),all(E$demand_index%in%seq_len(n)),all(E$candidate_index%in%seq_len(n)),all(is.finite(E$distance_km)),all(E$distance_km>=0),all(E$distance_km<=100+1e-8),all(N$reference_population>0))
D <- R[model=='QRF_ENDPOINT' & method=='CQR_SUPPRESSION_AWARE']; D <- D[match(N$ZCTA,D$ZCTA)]
stopifnot(nrow(D)==n,identical(D$ZCTA,N$ZCTA),all(D$reference_population==N$reference_population),all(is.finite(D$planning_midrange)),all(D$lower_report_equivalents>=0),all(D$upper_report_equivalents>=D$lower_report_equivalents),all(abs(D$planning_midrange-(D$lower_report_equivalents+D$upper_report_equivalents)/2)<1e-8))
mid <- D$planning_midrange; lo <- D$lower_report_equivalents; hi <- D$upper_report_equivalents; pop <- N$reference_population
stopifnot(abs(.1*sum(mid)-1076349.1)<1)
# Frozen design: all sites hypothetical; no actual capacity or unmet need inferred.
# The flexible policy allocates continuous capacity, not binary facility openings.
# All policies share a ceiling of twice the equal-share budget per candidate.
# Objective rewards service up to a proportional target, plus total service,
# minus distance. All calculations use predicted midranges, not test outcomes.
protocol <- list(source_md5=h,reference_model='QRF_ENDPOINT',reference_method='CQR_SUPPRESSION_AWARE',nominal_level=.9,primary_radius=50,primary_fraction=.1,site_ceiling_multiplier=2,quota_reward=1,total_service_reward=.25,distance_penalty=.05,policy_names=c('EQUAL_CAPACITY','POPULATION_CAPACITY','FLEXIBLE_OPTIMIZED'),capacity_continuous=TRUE,actual_capacity=FALSE,actual_need=FALSE,test_outcome_values_used=FALSE,retrospective=TRUE,solver='Rglpk',solver_version=as.character(packageVersion('Rglpk')))
grid <- rbindlist(list(data.table(policy=c('EQUAL_CAPACITY','POPULATION_CAPACITY'),radius=50,fraction=.1),CJ(policy='FLEXIBLE_OPTIMIZED',radius=c(25,50,100),fraction=c(.05,.1,.2))))
grid[,scenario_id:=sprintf('DET_%02d',seq_len(.N))]
stopifnot(nrow(grid)==11L)
# Do not overwrite previous frozen design with different settings silently.
protocol_path <- file.path(o,'Deterministic_Allocation_Protocol.rds')
if(file.exists(protocol_path)) stopifnot(isTRUE(all.equal(readRDS(protocol_path),protocol,tolerance=0)))
saveRDS(protocol,protocol_path); fwrite(grid,file.path(a,'Frozen_Deterministic_Grid.csv'))
# Capped proportional allocation: find multiplier such that sum min(cap,k*p)=budget.
cap_proportional <- function(w,B,cap){
  l<-0; u<-max(cap/min(w),B/sum(w));
  for(k in seq_len(100)){ m<-(l+u)/2; if(sum(pmin(cap,m*w))<B) l<-m else u<-m }
  ans<-pmin(cap,((l+u)/2)*w)
  stopifnot(abs(sum(ans)-B)<1e-5*max(1,B),all(ans<=cap+1e-8)); ans
}
# Solve a small smoke-test with an analytically known optimum.
toy <- Rglpk_solve_LP(c(1,2),matrix(c(1,1),nrow=1),'<=' ,3,max=TRUE)
stopifnot(toy$status==0,abs(toy$objval-6)<1e-8)
cat('SOLVER SMOKE TEST: PASS\n')
# Sparse aggregation without relying on missing rows from rowsum.
aggregate_index <- function(v,idx,n){ out<-numeric(n); z<-rowsum(v,idx,reorder=FALSE); out[as.integer(rownames(z))]<-as.numeric(z[,1]); out }
solve_plan <- function(cfg){
  radius<-cfg$radius; B<-cfg$fraction*sum(mid); unit<-B/n; ceiling<-2*unit
  cap<-switch(cfg$policy,EQUAL_CAPACITY=rep(unit,n),POPULATION_CAPACITY=cap_proportional(pop,B,ceiling),FLEXIBLE_OPTIMIZED=rep(ceiling,n))
  Q<-E[distance_km<=radius+1e-9]; m<-nrow(Q); i<-as.integer(Q$demand_index); j<-as.integer(Q$candidate_index); k<-seq_len(m); t<-m+seq_len(n)
  quota<-cfg$fraction*mid
  # Variables: x_ij flows and t_i = service credited toward proportional quota.
  # Constraints: demand limit; site ceiling; total budget; t_i<=sum_j x_ij; t_i<=quota.
  A<-slam::simple_triplet_matrix(i=c(i,n+j,rep(2*n+1L,m),2*n+1L+i,2*n+1L+seq_len(n),3*n+1L+seq_len(n)),j=c(k,k,k,k,t,t),v=c(rep(1,3*m),rep(-1,m),rep(1,2*n)),nrow=4*n+1L,ncol=m+n)
  rhs<-c(mid/unit,cap/unit,B/unit,rep(0,n),quota/unit)
  obj<-c(.25-.05*Q$distance_km/radius,rep(1,n))
  res<-Rglpk_solve_LP(obj,A,rep('<=',length(rhs)),rhs,max=TRUE,control=list(presolve=TRUE,verbose=FALSE))
  stopifnot(res$status==0,length(res$solution)==m+n,all(is.finite(res$solution)),min(res$solution)>=-1e-6)
  flow<-pmax(res$solution[k],0)*unit; credit<-pmax(res$solution[t],0)*unit
  served<-aggregate_index(flow,i,n); used<-aggregate_index(flow,j,n)
  tol<-max(1e-5,unit*1e-5)
  stopifnot(all(served<=mid+tol),all(used<=cap+tol),sum(flow)<=B+tol,all(credit<=served+tol),all(credit<=quota+tol),max(abs(credit-pmin(served,quota)))<tol)
  reconstructed<-sum((.25-.05*Q$distance_km/radius)*flow)+sum(pmin(served,quota))
  stopifnot(abs(reconstructed-res$objval*unit)<max(1e-4,B*1e-7))
  installed<-if(cfg$policy=='FLEXIBLE_OPTIMIZED') used else cap
  stopifnot(sum(installed)<=B+tol,all(installed<=ceiling+tol),all(used<=installed+tol))
  nodes<-data.table(scenario_id=cfg$scenario_id,ZCTA=N$ZCTA,node_index=N$node_index,states=N$states,reference_population=pop,predicted_lower=lo,predicted_midrange=mid,predicted_upper=hi,proportional_quota=quota,planned_service=served,installed_capacity=installed,used_capacity=used,midrange_shortfall=pmax(mid-served,0),upper_scenario_shortfall=pmax(hi-served,0),lower_scenario_shortfall=pmax(lo-served,0))
  edges<-Q[flow>0,.(demand_index,candidate_index,distance_km)]; edges[,`:=`(scenario_id=cfg$scenario_id,planned_flow=flow[flow>0])]
  metrics<-data.table(scenario_id=cfg$scenario_id,policy=cfg$policy,radius_km=radius,budget_fraction=cfg$fraction,budget=B,site_ceiling=ceiling,solver_status=res$status,objective=reconstructed,planned_service=sum(served),capacity_installed=sum(installed),budget_utilization=sum(served)/B,midrange_service_fraction=sum(served)/sum(mid),lower_scenario_service_fraction=sum(pmin(lo,served))/sum(lo),upper_scenario_service_fraction=sum(pmin(hi,served))/sum(hi),quota_attainment=sum(pmin(served,quota))/sum(quota),zctas_with_positive_service=sum(served>tol),sites_with_positive_capacity=sum(installed>tol),mean_distance_km=if(sum(flow)>0) sum(flow*Q$distance_km)/sum(flow) else NA_real_,positive_flows=nrow(edges),feasibility='PASS')
  list(nodes=nodes,edges=edges,metrics=metrics)
}
plans<-vector('list',nrow(grid))
for(g in seq_len(nrow(grid))){ cfg<-grid[g]; cat('\nSOLVING',cfg$scenario_id,cfg$policy,'radius',cfg$radius,'budget',cfg$fraction,'\n'); flush.console(); plans[[g]]<-solve_plan(cfg); print(plans[[g]]$metrics); invisible(gc()) }
M<-rbindlist(lapply(plans,`[[`,'metrics')); Z<-rbindlist(lapply(plans,`[[`,'nodes')); F<-rbindlist(lapply(plans,`[[`,'edges'))
stopifnot(nrow(M)==11L,nrow(Z)==11L*n,!anyDuplicated(Z[,.(scenario_id,ZCTA)]),!anyDuplicated(F[,.(scenario_id,demand_index,candidate_index)]),all(M$feasibility=='PASS'))
# Flexible feasible set contains both fixed-capacity policies at the primary setting.
primary<-M[radius_km==50 & budget_fraction==.1]
stopifnot(nrow(primary)==3L,primary[policy=='FLEXIBLE_OPTIMIZED',objective]+1e-3>=max(primary$objective))
# Subgroup metrics use the same planning reference, never observed test labels.
Z[,population_group:=cut(reference_population,c(0,100,1000,10000,Inf),labels=c('P1','P2','P3','P4'),include.lowest=TRUE)]
summary_groups<-function(bycols) Z[,.(n=.N,midrange=sum(predicted_midrange),planned_service=sum(planned_service),midrange_service_fraction=if(sum(predicted_midrange)>0)sum(planned_service)/sum(predicted_midrange) else NA_real_,upper_shortfall=sum(upper_scenario_shortfall),quota_attainment=if(sum(proportional_quota)>0)sum(pmin(planned_service,proportional_quota))/sum(proportional_quota) else NA_real_,population_served_proxy=sum(planned_service)/sum(reference_population)*1000),by=bycols]
G<-summary_groups(c('scenario_id','population_group')); S<-summary_groups(c('scenario_id','states'))
cat('\nPRIMARY DETERMINISTIC BENCHMARKS\n'); print(primary)
cat('\nPRIMARY POPULATION GROUPS\n'); print(G[scenario_id%in%primary$scenario_id])
cat('\nFLEXIBLE RADIUS AND BUDGET SENSITIVITY\n'); print(M[policy=='FLEXIBLE_OPTIMIZED'])
objects<-list(Deterministic_Node_Plans=Z,Deterministic_Spatial_Flows=F)
paths<-file.path(o,paste0(names(objects),'.parquet'))
for(g in seq_along(paths)){ write_parquet(objects[[g]],paths[g]); C<-as.data.table(read_parquet(paths[g])); stopifnot(nrow(C)==nrow(objects[[g]]),identical(names(C),names(objects[[g]]))); for(nm in names(C)) stopifnot(isTRUE(all.equal(C[[nm]],objects[[g]][[nm]],tolerance=0,check.attributes=FALSE))) }
csvs<-file.path(a,c('Deterministic_Benchmark_Metrics.csv','Deterministic_Population_Metrics.csv','Deterministic_State_Metrics.csv'))
fwrite(M,csvs[1]); fwrite(G,csvs[2]); fwrite(S,csvs[3]); stopifnot(identical(md5(f),h))
paths<-c(paths,protocol_path,csvs); prov<-data.table(filename=basename(paths),md5=md5(paths)); fwrite(prov,file.path(a,'Deterministic_Output_Provenance.csv')); print(prov)
capture.output(sessionInfo(),file=file.path(a,'R_Session_Info.txt'))
cat('\nSTEP 18B DETERMINISTIC ALLOCATION COMPLETE\nOPTIMAL SOLVER STATUS: 11/11\nFLOW FEASIBILITY: PASS\nSOURCE INTEGRITY: PASS\nOUTPUT VALIDATION: PASS\nNO OBSERVED TEST OUTCOMES USED\nNO ACTUAL CLINICAL CAPACITY CLAIMED\nROBUST AND DISTRIBUTIONALLY ROBUST OPTIMIZATION NOT YET FITTED\n')
})

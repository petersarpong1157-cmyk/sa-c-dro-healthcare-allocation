local({
library(data.table); library(arrow); library(slam); library(Rglpk)
p <- file.path(Sys.getenv('USERPROFILE'),'OneDrive','Desktop','US_Healthcare_AI_Research')
s <- file.path(p,'09_Spatial_Optimization','Stage1_Decision_Inputs')
d <- file.path(p,'09_Spatial_Optimization','Stage2_Deterministic_Allocation')
rob <- file.path(p,'09_Spatial_Optimization','Stage3_Robust_Allocation')
dro <- file.path(p,'09_Spatial_Optimization','Stage4_Distributionally_Robust_Allocation')
o <- file.path(p,'09_Spatial_Optimization','Stage5_GADCO_Equity')
a <- file.path(p,'05_Data_Audit','AI_Optimization_Audit','Stage5_GADCO_Equity')
for(z in c(o,a)) dir.create(z,recursive=TRUE,showWarnings=FALSE)
md5 <- function(x) unname(tools::md5sum(x))
f <- c(file.path(s,c('Allocation_ZCTA_Nodes.parquet','Allocation_Demand_Interval_Scenarios.parquet','Allocation_Candidate_Edges.parquet','Proposed_Allocation_Protocol.rds')),file.path(d,c('Deterministic_Node_Plans.parquet','Deterministic_Spatial_Flows.parquet','Deterministic_Allocation_Protocol.rds')))
h <- c('389372e8b831288d792534ab0ac8ef08','e0b3da05f361e972ba84a3ecfc113adb','14a73a5e1b86816fee3bb9390527b2a9','daee3a4835bc73d5f4ef8e6d46050084','00c76941f839f123f5ea7cd6c470bac4','24c639936f16513984a6b0ac615d0f12','377d862c675c2acd2c9c6d81783b2e93')
stopifnot(all(file.exists(f)),identical(md5(f),h)); cat('SOURCE INTEGRITY: PASS\n')
N <- as.data.table(read_parquet(f[1])); R <- as.data.table(read_parquet(f[2])); E <- as.data.table(read_parquet(f[3])); DN <- as.data.table(read_parquet(f[5])); DF <- as.data.table(read_parquet(f[6])); P <- readRDS(f[7])
setorder(N,node_index); n <- nrow(N); stopifnot(n==4366L,identical(as.integer(N$node_index),seq_len(n)),!anyDuplicated(N$ZCTA),nrow(R)==78588L,nrow(E)==747232L,nrow(DN)==48026L,P$primary_radius==50,P$primary_fraction==.1,P$site_ceiling_multiplier==2)
methods <- c('CQR_SUPPRESSION_AWARE','POPULATION_CQR','POP_DENSITY_NORMALIZED_CQR','WIDTH_NORMALIZED_CQR')
getD <- function(nm){z <- R[model=='QRF_ENDPOINT' & method==nm]; stopifnot(nrow(z)==n,!anyDuplicated(z$ZCTA)); z <- z[match(N$ZCTA,z$ZCTA)]; stopifnot(identical(z$ZCTA,N$ZCTA),all(z$reference_population==N$reference_population),all(is.finite(z$upper_report_equivalents)),all(z$lower_report_equivalents>=0),all(z$upper_report_equivalents>=z$lower_report_equivalents)); z}
ref <- getD(methods[1]); mid <- ref$planning_midrange; B <- .1*sum(mid); unit <- B/n; cap <- 2*unit; radius <- 50
stopifnot(abs(B-1076349.1)<1,all(is.finite(mid)),all(mid>=0))
pg <- cut(N$reference_population,c(0,100,1000,10000,Inf),labels=paste0('P',1:4),include.lowest=TRUE)
# Finite scenario uncertainty set; not a jointly calibrated confidence region.
# All seven demand vectors are normalized to the SAME budget to isolate spatial composition.
make_scenarios <- function(z){
  L <- z$lower_report_equivalents; M <- z$planning_midrange; U <- z$upper_report_equivalents
  A <- cbind(LOWER=L,MIDRANGE=M,UPPER=U)
  for(g in levels(pg)){v <- M; v[pg==g] <- U[pg==g]; A <- cbind(A,v); colnames(A)[ncol(A)] <- paste0('UPPER_',g)}
  stopifnot(all(is.finite(A)),all(A>=0),all(colSums(A)>0)); A
}
S <- setNames(lapply(methods,function(nm)make_scenarios(getD(nm))),methods)
quota <- function(A) sweep(A,2,colSums(A),'/')*B
Qall <- lapply(S,quota); Qref <- Qall[[1]]; K <- ncol(Qref)
stopifnot(K==7L,all(vapply(Qall,function(q)max(abs(colSums(q)-B))<1e-6,logical(1))))
# Sparse LP: x edges, t_is scenario credits, z minimum total scenario credit.
# All policies have the same global midrange service ceiling and resource constraints.
G <- E[distance_km<=radius+1e-9]; m <- nrow(G); i <- as.integer(G$demand_index); j <- as.integer(G$candidate_index); e <- seq_len(m)
stopifnot(m==306780L,all(i%in%seq_len(n)),all(j%in%seq_len(n)))
agg <- function(v,idx){out <- numeric(n); zz <- rowsum(v,idx,reorder=FALSE); out[as.integer(rownames(zz))] <- as.numeric(zz[,1]); out}
solve_dro <- function(q,rho,floor){
  # First 2n+1 rows: demand, candidate, total budget. Next 2n+1 per scenario.
  base <- 2L*n+1L; zcol <- m+K*n+1L
  rr <- list(c(i,n+j,rep(base,m))); cc <- list(rep(e,3)); vv <- list(rep(1,3*m))
  rhs <- c(mid/unit,rep(cap/unit,n),B/unit)
  for(k in seq_len(K)){
    off <- base+(k-1L)*(2L*n+1L); t <- m+(k-1L)*n+seq_len(n)
    rr[[k+1L]] <- c(off+i,off+seq_len(n),off+n+seq_len(n),rep(off+2L*n+1L,n+1L))
    cc[[k+1L]] <- c(e,t,t,t,zcol)
    vv[[k+1L]] <- c(rep(-1,m),rep(1,2*n),rep(-1,n),1)
    rhs <- c(rhs,rep(0,n),q[,k]/unit,0)
  }
  # Group floors relative to common reference midrange.
  row0 <- length(rhs)
  rr[[K+2L]] <- row0+as.integer(pg[i]); cc[[K+2L]] <- e; vv[[K+2L]] <- rep(-1,m)
  group_demand <- as.numeric(tapply(mid,pg,sum))
  rhs <- c(rhs,-floor*group_demand/unit)
  A <- simple_triplet_matrix(i=unlist(rr),j=unlist(cc),v=unlist(vv),nrow=length(rhs),ncol=zcol)
  obj <- c(.25-.05*G$distance_km/radius,rep((1-rho)/K,K*n),rho)
  fit <- Rglpk_solve_LP(obj,A,rep('<=',length(rhs)),rhs,max=TRUE,control=list(presolve=TRUE,verbose=FALSE))
  stopifnot(fit$status==0,length(fit$solution)==zcol,all(is.finite(fit$solution)),min(fit$solution)>=-1e-6)
  x <- pmax(fit$solution[e],0)*unit; served <- agg(x,i); used <- agg(x,j); tol <- max(1e-5,unit*1e-5)
  credit <- vapply(seq_len(K),function(k)sum(pmin(served,q[,k])),numeric(1)); dist <- sum(x*G$distance_km)
  value <- (1-rho)*mean(credit)+rho*min(credit)+.25*sum(x)-.05*dist/radius
  reported <- fit$optimum
  if(is.null(reported)) reported <- fit$objval
  stopifnot(length(reported)==1L,is.finite(reported),all(served<=mid+tol),all(used<=cap+tol),sum(x)<=B+tol,
    abs(sum(obj*fit$solution)*unit-reported*unit)<max(.01,B*1e-7),
    abs(value-reported*unit)<max(.01,B*1e-7))
  if(rho>0) stopifnot(abs(min(credit)-fit$solution[zcol]*unit)<max(.01,B*1e-7))
  stopifnot(all(as.numeric(tapply(served,pg,sum))>=floor*group_demand-1e-3))
  list(served=served,used=used,installed=used,dist=dist,flows=G[x>0,.(demand_index,candidate_index,distance_km,planned_flow=x[x>0])],objective=value)

}

# Frozen prior policies; no observed outcome register is accessed.
df <- file.path(dro,c('DRO_Node_Plans.parquet','DRO_Spatial_Flows.parquet','DRO_Protocol.rds'))
dh <- c('27c7ce424dbf171f04ab3a0e3378dfe2','56d7d735f613b5be5deba90ae4776eb4','24d6ecc5a4288c2d562c789bd3c10ac2')
stopifnot(all(file.exists(df)),identical(md5(df),dh))
Z0 <- as.data.table(read_parquet(df[1])); F0 <- as.data.table(read_parquet(df[2])); oldp <- readRDS(df[3])
stopifnot(nrow(Z0)==23L*n, !anyDuplicated(Z0[,.(policy,ZCTA)]), abs(oldp$budget-B)<1e-6)
plans <- list(); register <- list()
for(id in unique(Z0$policy)){
 z <- Z0[policy==id]; z <- z[match(N$ZCTA,z$ZCTA)]; x <- F0[policy==id]
 stopifnot(identical(z$ZCTA,N$ZCTA), max(abs(agg(x$planned_flow,x$demand_index)-z$planned_service))<1e-5, max(abs(agg(x$planned_flow,x$candidate_index)-z$used_capacity))<1e-5)
 plans[[id]] <- list(served=z$planned_service,used=z$used_capacity,installed=z$installed_capacity,dist=sum(x$planned_flow*x$distance_km),flows=x[,.(demand_index,candidate_index,distance_km,planned_flow)])
}
# Exploratory protocol, fixed before new solves. 8% is the principal floor;
# 6% and 9% are sensitivities. 0% re-solves the existing balanced DRO.
floors <- c(0,.06,.08,.09); rho <- .5
protocol <- list(source_md5=h,dro_md5=dh,methods=methods,rho=rho,floors=floors,principal_floor=.08,budget=B,radius=radius,site_ceiling=cap,group_definition=levels(pg),floor_reference='COMMON_GLOBAL_MIDRANGE',observed_test_outcomes_used=FALSE,exploratory=TRUE)
pp <- file.path(o,'GADCO_Equity_Protocol.rds')
if(file.exists(pp)) stopifnot(isTRUE(all.equal(readRDS(pp),protocol,tolerance=0)))
saveRDS(protocol,pp)
obj <- function(v,q){cr<-apply(q,2,function(z)sum(pmin(v$served,z))); (1-rho)*mean(cr)+rho*min(cr)+.25*sum(v$served)-.05*v$dist/radius}
for(k in seq_along(methods)) for(fl in floors){
 id <- sprintf('EQ_%02d_F%02d',k,round(100*fl));cat('SOLVING',id,methods[k],fl,'\n');flush.console()
 v <- solve_dro(Qall[[k]],rho,fl)
 if(fl==0) stopifnot(abs(v$objective-obj(plans[[sprintf('DRO_%02d_R050',k)]],Qall[[k]]))<max(.1,B*1e-6))
 plans[[id]] <- v; register[[id]] <- data.table(policy=id,method=methods[k],rho=rho,service_floor=fl,objective=v$objective,solver_status=0L)
 cat('OPTIMAL; objective:',v$objective,'\n');invisible(gc())
}
reg <- rbindlist(register);stopifnot(nrow(reg)==16L,length(plans)==39L)
# Nested feasible sets imply nonincreasing optimized objective.
stopifnot(all(reg[order(service_floor),.(ok=all(diff(objective)<=max(.1,B*1e-6))),by=method]$ok))
score_plan <- function(id, A) {
  z <- plans[[id]]
  q <- quota(A)
  rbindlist(lapply(seq_len(ncol(A)), function(k) {
    data.table(
      policy = id,
      scenario = colnames(A)[k],
      quota_attainment = sum(pmin(z$served, q[, k])) / B,
      service_fraction = sum(pmin(z$served, A[, k])) / sum(A[, k]),
      unused_planned_service = sum(pmax(z$served - A[, k], 0)),
      shortfall = sum(pmax(A[, k] - z$served, 0))
    )
  }))
}
Cross <- rbindlist(lapply(methods,function(nm){z<-rbindlist(lapply(names(plans),score_plan,A=S[[nm]]));z[,evaluation_method:=nm];z}))
M <- Cross[evaluation_method==methods[1]]
summary <- M[,.(worst_quota_attainment=min(quota_attainment),mean_quota_attainment=mean(quota_attainment),midrange_quota_attainment=quota_attainment[scenario=='MIDRANGE'],worst_service_fraction=min(service_fraction)),by=policy]
summary[,`:=`(planned_service=vapply(policy,function(id)sum(plans[[id]]$served),numeric(1)),mean_distance_km=vapply(policy,function(id)plans[[id]]$dist/sum(plans[[id]]$served),numeric(1)),common_objective=vapply(policy,function(id)obj(plans[[id]],Qref),numeric(1)))]
Z <- rbindlist(lapply(names(plans),function(id){v<-plans[[id]];data.table(policy=id,ZCTA=N$ZCTA,node_index=N$node_index,states=N$states,reference_population=N$reference_population,population_group=pg,planned_service=v$served,installed_capacity=v$installed,used_capacity=v$used,reference_midrange=mid)}))
F <- rbindlist(lapply(names(plans),function(id){v<-copy(plans[[id]]$flows);v[,policy:=id];v}))
Group <- Z[,.(n=.N,planned_service=sum(planned_service),midrange_service_fraction=sum(planned_service)/sum(reference_midrange),quota_attainment=sum(pmin(planned_service,.1*reference_midrange))/(.1*sum(reference_midrange))),by=.(policy,population_group)]
Equity <- Group[,.(minimum_group_fraction=min(midrange_service_fraction),maximum_group_fraction=max(midrange_service_fraction),group_gap=max(midrange_service_fraction)-min(midrange_service_fraction)),by=policy]
summary <- merge(summary,Equity,by='policy'); summary <- merge(summary,reg[,.(policy,method,rho,service_floor)],by='policy',all.x=TRUE)
stopifnot(nrow(Z)==39L*n,nrow(Cross)==1092L,nrow(M)==273L,!anyDuplicated(Z[,.(policy,ZCTA)]),all(summary[!is.na(service_floor),minimum_group_fraction>=service_floor-1e-8]))
# Paired ablation: same uncertainty source, same rho, with/without floor.
abl <- rbindlist(lapply(seq_along(methods),function(k){b<-summary[policy==sprintf('DRO_%02d_R050',k)];z<-copy(summary[policy%in%sprintf('EQ_%02d_F%02d',k,round(100*floors))]);z[,`:=`(worst_gain=worst_quota_attainment-b$worst_quota_attainment,mean_gain=mean_quota_attainment-b$mean_quota_attainment,min_group_gain=minimum_group_fraction-b$minimum_group_fraction,common_objective_change=common_objective-b$common_objective)];z}))
cat('PRINCIPAL EQUITY CONSTRAINED COMPARISON\n');print(summary[policy%in%c('DET_07','ROB_01','DRO_01_R050',sprintf('EQ_%02d_F08',1:4))])
cat('GLOBAL EQUITY FRONTIER\n');print(summary[method==methods[1]])
cat('MATCHED EQUITY ABLATION\n');print(abl[,.(policy,service_floor,worst_gain,mean_gain,min_group_gain,common_objective_change)],nrows=20)
objects <- list(GADCO_Node_Plans=Z,GADCO_Spatial_Flows=F,GADCO_Cross_Scenario_Evaluation=Cross)
paths <- file.path(o,paste0(names(objects),'.parquet'))
for(k in seq_along(paths)){write_parquet(objects[[k]],paths[k]);C<-as.data.table(read_parquet(paths[k]));stopifnot(nrow(C)==nrow(objects[[k]]),identical(names(C),names(objects[[k]])));for(nm in names(C))stopifnot(isTRUE(all.equal(C[[nm]],objects[[k]][[nm]],tolerance=0,check.attributes=FALSE)))}
cs <- list(GADCO_Leaderboard=summary,GADCO_Population_Metrics=Group,GADCO_Equity_Ablation=abl,GADCO_Policy_Register=reg,GADCO_Common_Scenario_Metrics=M)
csv <- file.path(a,paste0(names(cs),'.csv'));for(k in seq_along(csv))fwrite(cs[[k]],csv[k])
stopifnot(identical(md5(f),h),identical(md5(df),dh),isTRUE(all.equal(readRDS(pp),protocol,tolerance=0)))
paths<-c(paths,pp,csv);prov<-data.table(filename=basename(paths),md5=md5(paths));fwrite(prov,file.path(a,'GADCO_Output_Provenance.csv'));print(prov);capture.output(sessionInfo(),file=file.path(a,'R_Session_Info.txt'))
cat('STEP 19A EQUITY-CONSTRAINED DRO COMPLETE\nOPTIMAL SOLUTIONS: 16/16\nZERO-FLOOR REPRODUCTION: PASS\nGROUP FLOOR AND OBJECTIVE VALIDATION: PASS\nSOURCE INTEGRITY: PASS\nOUTPUT VALIDATION: PASS\nNO OBSERVED TEST OUTCOMES USED IN SOLVES\nEXPLORATORY RETROSPECTIVE ALLOCATION\n')
})

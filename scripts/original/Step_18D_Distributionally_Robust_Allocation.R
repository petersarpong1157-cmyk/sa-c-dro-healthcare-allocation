local({
library(data.table); library(arrow); library(slam); library(Rglpk)
p <- file.path(Sys.getenv('USERPROFILE'),'OneDrive','Desktop','US_Healthcare_AI_Research')
s <- file.path(p,'09_Spatial_Optimization','Stage1_Decision_Inputs')
d <- file.path(p,'09_Spatial_Optimization','Stage2_Deterministic_Allocation')
rob <- file.path(p,'09_Spatial_Optimization','Stage3_Robust_Allocation')
o <- file.path(p,'09_Spatial_Optimization','Stage4_Distributionally_Robust_Allocation')
a <- file.path(p,'05_Data_Audit','AI_Optimization_Audit','Stage4_Distributionally_Robust_Allocation')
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
solve_dro <- function(q,rho){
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
  list(served=served,used=used,installed=used,dist=dist,flows=G[x>0,.(demand_index,candidate_index,distance_km,planned_flow=x[x>0])],objective=value)

}

# Freeze the ambiguity set before optimization; probabilities are illustrative.
rhos <- c(0,.5,.75,1)
protocol <- list(source_md5=h,methods=methods,rhos=rhos,nominal_probability=rep(1/K,K),scenario_names=colnames(Qref),budget=B,radius=radius,site_ceiling=cap,ambiguity='P=(1-rho)*uniform+rho*v, v in simplex',observed_test_outcomes_used=FALSE,joint_coverage_claimed=FALSE)
pp <- file.path(o,'DRO_Protocol.rds')
rf <- file.path(rob,c('Robust_Node_Plans.parquet','Robust_Spatial_Flows.parquet','Robust_Allocation_Protocol.rds'))
rh <- c('1906138d63e58e4d4e05ef036fed389f','b7fabbe75e5d50c8ad1b8e4d0733848c','6fdfe085fb736f46b2ae7b86d1967c18')
stopifnot(all(file.exists(rf)),identical(md5(rf),rh));protocol$robust_source_md5 <- rh
if(file.exists(pp))stopifnot(isTRUE(all.equal(readRDS(pp),protocol,tolerance=0)))
saveRDS(protocol,pp)
Z0 <- as.data.table(read_parquet(rf[1])); F0 <- as.data.table(read_parquet(rf[2]))
plans <- list(); register <- list()
for(id in unique(Z0$policy)){
 z <- Z0[policy==id];z <- z[match(N$ZCTA,z$ZCTA)]; x <- F0[policy==id]
 stopifnot(identical(z$ZCTA,N$ZCTA),max(abs(agg(x$planned_flow,x$demand_index)-z$planned_service))<1e-5, max(abs(agg(x$planned_flow,x$candidate_index)-z$used_capacity))<1e-5,all(z$installed_capacity<=cap+1e-3),sum(z$installed_capacity)<=B+.01)
 plans[[id]] <- list(served=z$planned_service,used=z$used_capacity,installed=z$installed_capacity,dist=sum(x$planned_flow*x$distance_km),flows=x[,.(demand_index,candidate_index,distance_km,planned_flow)])
}
# Check both solver-return naming conventions on a small LP.
tiny <- Rglpk_solve_LP(c(1,2),matrix(c(1,1),1), '<=', 1,max=TRUE)
tv <- if(is.null(tiny$optimum)) tiny$objval else tiny$optimum
stopifnot(tiny$status==0,length(tv)==1L,abs(tv-2)<1e-8)
cat('SOLVER OBJECTIVE VALIDATION: PASS\n')
# Re-solve rho=1 for each source to audit the previous robust endpoint.
for(k in seq_along(methods)) for(rho in rhos){
 id <- sprintf('DRO_%02d_R%03d',k,round(100*rho));cat('SOLVING',id,methods[k],rho,'\n');flush.console()
 v <- solve_dro(Qall[[k]],rho)
 if(rho==1){old <- plans[[sprintf('ROB_%02d',k)]]; cr <- apply(Qall[[k]],2,function(q)sum(pmin(old$served,q))); oldval <- min(cr)+.25*sum(old$served)-.05*old$dist/radius;stopifnot(abs(v$objective-oldval)<max(.1,B*1e-6))}
 plans[[id]] <- v;register[[id]] <- data.table(policy=id,method=methods[k],rho=rho,objective=v$objective,solver_status=0L)
 cat('OPTIMAL; objective:',v$objective,'\n');invisible(gc())
}
reg <- rbindlist(register);stopifnot(nrow(reg)==16L,length(plans)==23L)
score_plan <- function(id,A){z <- plans[[id]]; q <- quota(A); rbindlist(lapply(seq_len(ncol(A)),function(k)data.table(policy=id,scenario=colnames(A)[k],quota_attainment=sum(pmin(z$served,q[,k]))/B,service_fraction=sum(pmin(z$served,A[,k]))/sum(A[,k]),unused_planned_service=sum(pmax(z$served-A[,k],0)),shortfall=sum(pmax(A[,k]-z$served,0))))) }

Cross <- rbindlist(lapply(methods,function(nm){z<-rbindlist(lapply(names(plans),score_plan,A=S[[nm]])); z[,evaluation_method:=nm];z}))
M <- Cross[evaluation_method==methods[1]]
summary <- M[,.(worst_quota_attainment=min(quota_attainment),mean_quota_attainment=mean(quota_attainment),midrange_quota_attainment=quota_attainment[scenario=='MIDRANGE'],worst_service_fraction=min(service_fraction)),by=policy]
summary[,`:=`(planned_service=vapply(policy,function(id)sum(plans[[id]]$served),numeric(1)),mean_distance_km=vapply(policy,function(id)plans[[id]]$dist/sum(plans[[id]]$served),numeric(1)))]
frontier <- rbindlist(lapply(rhos,function(r){z<-copy(summary);z[,evaluation_rho:=r];z[,common_DRO_objective:=B*((1-r)*mean_quota_attainment+r*worst_quota_attainment)+.25*planned_service-.05*planned_service*mean_distance_km/radius];z}))
for(r in rhos){id<-sprintf('DRO_01_R%03d',round(100*r));v<-frontier[evaluation_rho==r];stopifnot(v[policy==id,common_DRO_objective]+.1>=max(v$common_DRO_objective))}
Z <- rbindlist(lapply(names(plans),function(id){v<-plans[[id]];data.table(policy=id,ZCTA=N$ZCTA,node_index=N$node_index,states=N$states,reference_population=N$reference_population,population_group=pg,planned_service=v$served,installed_capacity=v$installed,used_capacity=v$used,reference_midrange=mid)}))
F <- rbindlist(lapply(names(plans),function(id){v<-copy(plans[[id]]$flows);v[,policy:=id];v}))
Group <- Z[,.(n=.N,planned_service=sum(planned_service),midrange_service_fraction=sum(planned_service)/sum(reference_midrange),quota_attainment=sum(pmin(planned_service,.1*reference_midrange))/(.1*sum(reference_midrange))),by=.(policy,population_group)]
stopifnot(nrow(Z)==23L*n,nrow(Cross)==644L,nrow(M)==161L,!anyDuplicated(Z[,.(policy,ZCTA)]))
cat('\nCOMMON DRO LEADERBOARD\n');print(summary,nrows=30)
cat('\nGLOBAL SOURCE RISK FRONTIER\n');print(merge(reg[method==methods[1]],summary,by='policy'))
cat('\nPOPULATION GROUP DIAGNOSTICS\n');print(Group[policy%in%c('DET_07','ROB_01','DRO_01_R000','DRO_01_R050','DRO_01_R075','DRO_01_R100')],nrows=30)
objects <- list(DRO_Node_Plans=Z,DRO_Spatial_Flows=F,DRO_Cross_Scenario_Evaluation=Cross)
paths <- file.path(o,paste0(names(objects),'.parquet'))
for(k in seq_along(paths)){write_parquet(objects[[k]],paths[k]);C<-as.data.table(read_parquet(paths[k]));stopifnot(nrow(C)==nrow(objects[[k]]),identical(names(C),names(objects[[k]])));for(nm in names(C))stopifnot(isTRUE(all.equal(C[[nm]],objects[[k]][[nm]],tolerance=0,check.attributes=FALSE)))}
csv <- file.path(a,c('DRO_Common_Leaderboard.csv','DRO_Common_Scenario_Metrics.csv','DRO_Population_Metrics.csv','DRO_Policy_Register.csv','DRO_Common_Risk_Frontier.csv'))
fwrite(summary,csv[1]);fwrite(M,csv[2]);fwrite(Group,csv[3]);fwrite(reg,csv[4]);fwrite(frontier,csv[5]);stopifnot(identical(md5(f),h),identical(md5(rf),rh),isTRUE(all.equal(readRDS(pp),protocol,tolerance=0)))
paths<-c(paths,pp,csv);prov<-data.table(filename=basename(paths),md5=md5(paths));fwrite(prov,file.path(a,'DRO_Output_Provenance.csv'));print(prov);capture.output(sessionInfo(),file=file.path(a,'R_Session_Info.txt'))
cat('\nSTEP 18D DISTRIBUTIONALLY ROBUST ALLOCATION COMPLETE\nOPTIMAL SOLUTIONS: 16/16\nROBUST ENDPOINT REPRODUCTION: PASS\nOBJECTIVE REPRODUCTION: PASS\nCOMMON EVALUATION: 161 RECORDS\nCROSS-SCENARIO EVALUATION: 644 RECORDS\nSOURCE INTEGRITY: PASS\nOUTPUT VALIDATION: PASS\nNO OBSERVED TEST OUTCOMES USED\nNO EMPIRICALLY ESTIMATED SCENARIO PROBABILITIES OR JOINT COVERAGE CLAIMED\n')
})

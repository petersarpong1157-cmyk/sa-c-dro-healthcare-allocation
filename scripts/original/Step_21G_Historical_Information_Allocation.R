local({
library(data.table); library(arrow); library(slam); library(Rglpk)
root <- file.path(Sys.getenv('USERPROFILE'),'OneDrive','Desktop','US_Healthcare_AI_Research')
s <- file.path(root,'09_Spatial_Optimization','Stage1_Decision_Inputs')
a <- file.path(root,'05_Data_Audit','AI_Temporal_Persistence_Benchmark')
f <- c(file.path(s,c('Allocation_ZCTA_Nodes.parquet','Allocation_Demand_Interval_Scenarios.parquet','Allocation_Candidate_Edges.parquet')),file.path(root,'02_Processed_Data','US_AI_ZCTA_2025_Approved_Target_Register.parquet'),file.path(a,c('Matched_Test_Evaluation.parquet','Persistence_Protocol.rds')))
h <- c('389372e8b831288d792534ab0ac8ef08','e0b3da05f361e972ba84a3ecfc113adb','14a73a5e1b86816fee3bb9390527b2a9','f176f7939fae076e475b75506069943c')
md5 <- function(x) unname(tools::md5sum(x))
stopifnot(all(file.exists(f)),identical(md5(f[1:4]),h))
manifest <- fread(file.path(a,'Output_Manifest.csv'))
stopifnot(!anyDuplicated(manifest$filename),identical(md5(f[5:6]),manifest$md5[match(basename(f[5:6]),manifest$filename)]))
hashes <- md5(f)
P <- readRDS(f[6]); stopifnot(P$thresholds[nominal_level==.9,n_cal]==4043,abs(P$thresholds[nominal_level==.9,expansion]-29.25373)<1e-4)
cat('SOURCE INTEGRITY: PASS\n')
N0 <- as.data.table(read_parquet(f[1])); R <- as.data.table(read_parquet(f[2])); E <- as.data.table(read_parquet(f[3]))
# Read prediction columns only until plans are frozen.
V <- as.data.table(read_parquet(f[5],col_select=c('ZCTA','nominal_level','method','prediction_lower','prediction_upper','reference_population')))
V <- V[nominal_level==.9 & method %in% c('CQR_SUPPRESSION_AWARE','HISTORICAL_INTERVAL_CALIBRATED')]
stopifnot(nrow(V)==8546L,!anyDuplicated(V[,.(ZCTA,method)]))
N <- N0[ZCTA %in% V$ZCTA]; setorder(N,node_index); n <- nrow(N); stopifnot(n==4273L,!anyDuplicated(N$ZCTA))
old_index <- N$node_index; N[,node_index:=seq_len(.N)]
getD <- function(nm){d<-V[method==nm]; d<-d[match(N$ZCTA,d$ZCTA)]; stopifnot(identical(d$ZCTA,N$ZCTA),all(d$reference_population==N$reference_population),all(is.finite(d$prediction_lower)),all(is.finite(d$prediction_upper)),all(d$prediction_lower>=0),all(d$prediction_upper>=d$prediction_lower)); l<-d$prediction_lower*N$reference_population/1000; u<-d$prediction_upper*N$reference_population/1000; list(L=l,U=u,M=(l+u)/2)}
D <- list(AI=getD('CQR_SUPPRESSION_AWARE'),HIST=getD('HISTORICAL_INTERVAL_CALIBRATED'))
ref <- R[model=='QRF_ENDPOINT' & method=='CQR_SUPPRESSION_AWARE']; ref<-ref[match(N$ZCTA,ref$ZCTA)]
stopifnot(identical(ref$ZCTA,N$ZCTA),all(abs(ref$planning_midrange-D$AI$M)<1e-7*pmax(1,D$AI$M)))
# Common AI reference cap and group denominator, as in the original experiment.
# This isolates scenario-source effects; it may constrain historical policies.
mid <- D$AI$M; B <- .1*sum(mid); unit <- B/n; cap <- 2*unit; radius <- 50
pg <- cut(N$reference_population,c(0,100,1000,10000,Inf),labels=paste0('P',1:4),include.lowest=TRUE)
stopifnot(!anyNA(pg),all(table(pg)>0),all(tapply(mid,pg,sum)>0))
make_scenarios <- function(d){ A<-cbind(LOWER=d$L,MIDRANGE=d$M,UPPER=d$U); for(g in levels(pg)){v<-d$M; v[pg==g]<-d$U[pg==g]; A<-cbind(A,v); colnames(A)[ncol(A)]<-paste0('UPPER_',g)}; stopifnot(all(is.finite(A)),all(colSums(A)>0)); A }
S <- lapply(D,make_scenarios); Q <- lapply(S,function(A)sweep(A,2,colSums(A),'/')*B)
G <- E[distance_km<=radius+1e-9 & demand_index %in% old_index & candidate_index %in% old_index]
G[,`:=`(demand_index=match(demand_index,old_index),candidate_index=match(candidate_index,old_index))]
m<-nrow(G); i<-as.integer(G$demand_index); j<-as.integer(G$candidate_index); e<-seq_len(m)
stopifnot(!anyNA(i),!anyNA(j),all(seq_len(n)%in%i),all(seq_len(n)%in%j),!anyDuplicated(G[,.(demand_index,candidate_index)]))
agg <- function(v,idx){out<-numeric(n); zz<-rowsum(v,idx,reorder=FALSE);out[as.integer(rownames(zz))]<-as.numeric(zz[,1]);out}
o <- file.path(root,'09_Spatial_Optimization','Stage7_Historical_Information_Benchmark'); dir.create(o,recursive=TRUE,showWarnings=FALSE)
protocol <- list(source_hashes=hashes,n=n,edges=m,budget=B,site_ceiling=cap,radius=radius,rho=.5,floor=.08,reference='matched global AI midrange for budget, demand ceiling and equity denominator',scenario_weights='uniform nominal',exploratory=TRUE,prior_test_results_known=TRUE,observed_values_not_used_in_solves=TRUE)
pp<-file.path(o,'Benchmark_Protocol.rds'); if(file.exists(pp))stopifnot(isTRUE(all.equal(readRDS(pp),protocol,tolerance=0))); saveRDS(protocol,pp)
cat('MATCHED NETWORK:',n,'nodes;',m,'edges; budget',B,'; site ceiling',cap,'\n')
solve_dro <- function(q,rho,floor){
  K <- ncol(q)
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


plans<-list(); reg<-list()
for(src in names(Q)) for(kind in c('DET','DRO','EQ_DRO')){
 id<-paste(src,kind,sep='_'); q<-if(kind=='DET')Q[[src]][,'MIDRANGE',drop=FALSE] else Q[[src]]
 rho<-if(kind=='DET')0 else .5; fl<-if(kind=='EQ_DRO').08 else 0
 cat('SOLVING',id,'\n'); flush.console(); v<-solve_dro(q,rho,fl); plans[[id]]<-v
 reg[[id]]<-data.table(policy=id,source=src,method=kind,rho=rho,floor=fl,objective=v$objective,solver_status=0L)
 cat('OPTIMAL:',v$objective,'\n'); invisible(gc())
}
Reg<-rbindlist(reg); stopifnot(nrow(Reg)==6L)
for(src in names(Q))stopifnot(Reg[policy==paste0(src,'_EQ_DRO'),objective]<=Reg[policy==paste0(src,'_DRO'),objective]+max(.1,B*1e-6))
Z<-rbindlist(lapply(names(plans),function(id){v<-plans[[id]];data.table(policy=id,ZCTA=N$ZCTA,node_index=N$node_index,states=N$states,reference_population=N$reference_population,population_group=pg,planned_service=v$served,used_capacity=v$used,reference_midrange=mid)}))
F<-rbindlist(lapply(names(plans),function(id){v<-copy(plans[[id]]$flows);v[,policy:=id];v}))
stopifnot(nrow(Z)==6L*n,!anyDuplicated(Z[,.(policy,ZCTA)]))
write_parquet(Z,file.path(o,'Frozen_Node_Plans.parquet'));write_parquet(F,file.path(o,'Frozen_Spatial_Flows.parquet'));fwrite(Reg,file.path(o,'Policy_Register.csv'))
# Freeze output hashes before accessing target values.
freeze<-c(file.path(o,c('Frozen_Node_Plans.parquet','Frozen_Spatial_Flows.parquet','Policy_Register.csv')),pp); frozen_hash<-md5(freeze);saveRDS(frozen_hash,file.path(o,'Frozen_Plan_Hashes.rds'))
cat('SIX OPTIMAL PLANS FROZEN: PASS\n')
Cross<-rbindlist(lapply(names(plans),function(id)rbindlist(lapply(names(S),function(src){v<-plans[[id]]$served; A<-S[[src]]; q<-Q[[src]];data.table(policy=id,evaluation_source=src,scenario=colnames(A),quota_attainment=colSums(pmin(q,v))/B,service_fraction=colSums(pmin(A,v))/colSums(A))}))))
stopifnot(nrow(Cross)==84L)
CS<-Cross[,.(worst=min(quota_attainment),mean=mean(quota_attainment),midrange=quota_attainment[scenario=='MIDRANGE']),by=.(policy,evaluation_source)]
Group<-Z[,.(n=.N,planned=sum(planned_service),reference=sum(reference_midrange)),by=.(policy,population_group)];Group[,fraction:=planned/reference]
Eq<-Group[,.(minimum=min(fraction),maximum=max(fraction),gap=max(fraction)-min(fraction)),by=policy]
# Outcome values accessed only after all six policies have been frozen.
Y<-as.data.table(read_parquet(f[4]));Y<-Y[match(N$ZCTA,Y$ZCTA)];stopifnot(identical(Y$ZCTA,N$ZCTA),all(Y$reference_population==N$reference_population))
L<-Y$target_lower_per_1000*N$reference_population/1000;U<-Y$target_upper_per_1000*N$reference_population/1000;stopifnot(all(is.finite(L)),all(is.finite(U)),all(L>=0),all(U>=L),sum(L)>0)
ratio_bounds <- function(x,l,u){
 stopifnot(sum(l)>0,all(x>=-1e-7));x<-pmax(x,0);k<-pmin(pmax(x,l),u)
 root <- function(maximize){a<-0;b<-1;for(it in seq_len(55L)){r<-(a+b)/2;fl<-pmin(x,l)-r*l;fu<-pmin(x,u)-r*u;v<-if(maximize)sum(pmax(fl,fu,pmin(x,k)-r*k)) else sum(pmin(fl,fu));if(v>=0)a<-r else b<-r};(a+b)/2}
 c(root(FALSE),root(TRUE))
}

Obs<-rbindlist(lapply(names(plans),function(id){v<-plans[[id]];x<-v$served;r<-ratio_bounds(x,L,U);data.table(policy=id,planned=sum(x),served_lower=sum(pmin(x,L)),served_upper=sum(pmin(x,U)),sharp_fraction_lower=r[1],sharp_fraction_upper=r[2],unused_lower=sum(pmax(x-U,0)),unused_upper=sum(pmax(x-L,0)),mean_distance_km=v$dist/sum(x))}))
pairs<-rbind(data.table(policy=paste0('HIST_',c('DET','DRO','EQ_DRO')),reference=paste0('AI_',c('DET','DRO','EQ_DRO'))),data.table(policy=c('AI_EQ_DRO','HIST_EQ_DRO','AI_EQ_DRO','HIST_EQ_DRO'),reference=c('AI_DRO','HIST_DRO','AI_DET','HIST_DET')))
paired<-function(a,b,keep=rep(TRUE,n)){x<-plans[[a]]$served[keep];z<-plans[[b]]$served[keep];l<-L[keep];u<-U[keep];gl<-pmin(x,l)-pmin(z,l);gu<-pmin(x,u)-pmin(z,u);data.table(policy=a,reference=b,n=sum(keep),gain_lower=sum(pmin(gl,gu)),gain_upper=sum(pmax(gl,gu)))}
Pairs<-rbindlist(lapply(seq_len(nrow(pairs)),function(k)paired(pairs$policy[k],pairs$reference[k])))
states<-sort(unique(unlist(strsplit(N$states,';',fixed=TRUE))))
LOSO<-rbindlist(lapply(states,function(st){keep<-!vapply(strsplit(N$states,';',fixed=TRUE),function(v)st%in%v,logical(1));z<-rbindlist(lapply(seq_len(nrow(pairs)),function(k)paired(pairs$policy[k],pairs$reference[k],keep)));z[,excluded_state:=st];z}))
stopifnot(identical(md5(f),hashes),identical(md5(freeze),frozen_hash),all(Pairs$gain_lower<=Pairs$gain_upper+1e-8))
outputs<-list(Cross_Scenario_Results=Cross,Scenario_Leaderboard=CS,Population_Group_Metrics=Group,Equity_Metrics=Eq,Observed_Leaderboard=merge(Obs,Eq,by='policy'),Paired_Service_Gains=Pairs,State_Deletion_Gains=LOSO)
for(nm in names(outputs))fwrite(outputs[[nm]],file.path(o,paste0(nm,'.csv')))
paths<-c(freeze,file.path(o,'Frozen_Plan_Hashes.rds'),file.path(o,paste0(names(outputs),'.csv')));fwrite(data.table(filename=basename(paths),md5=md5(paths)),file.path(o,'Output_Manifest.csv'))
cat('COMMON SCENARIO LEADERBOARD\n');print(CS);cat('OBSERVED LEADERBOARD\n');print(outputs$Observed_Leaderboard);cat('PAIRED GAINS\n');print(Pairs);cat('GROUP METRICS\n');print(Group);cat('STEP 21G HISTORICAL INFORMATION BENCHMARK COMPLETE\nOPTIMAL SOLUTIONS: 6/6\nCROSS SCENARIO EVALUATIONS: 84\nSOURCE AND FROZEN PLAN INTEGRITY: PASS\nEXPLORATORY RETROSPECTIVE COMPARISON; NO AI REFITTING\nOUTPUT:',o,'\n')
})

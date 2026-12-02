local({
library(data.table)
library(arrow)
library(sf)
p <- file.path(Sys.getenv('USERPROFILE'),'OneDrive','Desktop','US_Healthcare_AI_Research')
o <- file.path(p,'09_Spatial_Optimization','Stage1_Decision_Inputs')
a <- file.path(p,'05_Data_Audit','AI_Optimization_Audit','Stage1_Decision_Inputs')
for(d in c(o,a)) dir.create(d,recursive=TRUE,showWarnings=FALSE)
md5 <- function(x) unname(tools::md5sum(x))
f <- c(file.path(p,'08_Conformal_Prediction','Stage3_Adaptive_Conformal','Combined_Adaptive_Outcome_Free_Test_Intervals.parquet'),file.path(p,'02_Processed_Data',c('US_AI_ZCTA_Approved_Predictor_Matrix.parquet','US_AI_ZCTA_Frozen_Spatial_Partitions.parquet','US_AI_ZCTA_Spatial_Experiment_Index.parquet')),file.path(p,'01_Raw_Data','Census_ZCTA','TIGER_2024_National_ZCTA.gpkg'))
h <- c('f45377f0f32a3b4560c5164d311c56d1','a8d2d0841a3aea9fd7a5249a563bcce2','30e4072e5dfb236fa8b4c3e8996af0dc','088a589b6bc4a034abe415d553d031fd','5724e7bae89436bde75bad9f500db7fc')
stopifnot(all(file.exists(f)))
print(data.table(filename=basename(f),expected=h,actual=md5(f)))
stopifnot(identical(md5(f),h))
cat('SOURCE INTEGRITY: PASS\n')
D <- as.data.table(read_parquet(f[1])); X <- as.data.table(read_parquet(f[2])); S <- as.data.table(read_parquet(f[3])); I <- as.data.table(read_parquet(f[4]))
ids <- sort(I[partition=='TEST' & eligible_model_outcome==TRUE,ZCTA])
stopifnot(length(ids)==4366L,!anyDuplicated(ids),!anyDuplicated(X$ZCTA),!anyDuplicated(S$ZCTA),!anyDuplicated(I$ZCTA),nrow(D)==235764L,!any(D$test_outcome_evaluated),all(D$partition=='TEST'),setequal(D$ZCTA,ids),all(S$partition[match(ids,S$ZCTA)]=='TEST'))
# Verify population transform against the independently downloaded ACS population table.
raw <- list.files(file.path(p,'01_Raw_Data','Census_ACS'),pattern='^acsdt5y2024-b01003[.]dat$',recursive=TRUE,full.names=TRUE,ignore.case=TRUE)
raw <- c(raw,list.files(file.path(p,'01_Raw_Data','Census_ZCTA'),pattern='^acsdt5y2024-b01003[.]dat$',recursive=TRUE,full.names=TRUE,ignore.case=TRUE))
raw <- unique(raw); stopifnot(length(raw)>0L)
valid <- raw[md5(raw)=='6ec154bfdbdc897713617eb68e9b237b']; stopifnot(length(valid)>0L)
P <- fread(valid[1],sep='|',select=c('GEO_ID','B01003_E001'),colClasses='character',showProgress=FALSE)
P <- P[grepl('^860Z200US[0-9]{5}$',GEO_ID)]; P[,ZCTA:=substring(GEO_ID,10L)]
stopifnot(!anyDuplicated(P$ZCTA))
pop <- as.numeric(P$B01003_E001[match(ids,P$ZCTA)])
stopifnot(all(is.finite(pop)),all(pop>0),all(pop==round(pop)))
z <- X$log_population[match(ids,X$ZCTA)]
stopifnot(min(max(abs(exp(z)-pop)),max(abs(expm1(z)-pop)))<1e-5)
cat('ACS POPULATION VALIDATION: PASS\n')
# Use official polygon internal points, not population-weighted centroids.
G <- st_read(f[5],layer='zcta',quiet=TRUE)
stopifnot(nrow(G)==33791L,'GEOID20'%in%names(G),!anyDuplicated(G$GEOID20))
G <- G[match(ids,G$GEOID20),]; stopifnot(identical(as.character(G$GEOID20),ids))
if(all(c('INTPTLAT20','INTPTLON20')%in%names(G))) {
 lat <- as.numeric(G$INTPTLAT20); lon <- as.numeric(G$INTPTLON20); point_type <- 'TIGER_INTERNAL_POINT'
} else {
 G2 <- st_transform(G,6933); xy <- st_coordinates(st_transform(st_point_on_surface(st_geometry(G2)),4326)); lon <- xy[,1]; lat <- xy[,2]; point_type <- 'POLYGON_POINT_ON_SURFACE'
}
stopifnot(all(is.finite(lat)),all(is.finite(lon)),all(abs(lat)<=90),all(abs(lon)<=180))
N <- data.table(ZCTA=ids,node_index=seq_along(ids),reference_population=pop,states=S$states[match(ids,S$ZCTA)],latitude=lat,longitude=lon,point_type=point_type,hypothetical_candidate=TRUE,clinical_capacity_verified=FALSE)
stopifnot(!anyNA(N$states))
# All frozen 90% intervals retained. Conversion to counts is linear and does not cap rates at 1000.
R <- D[nominal_level==.9,.(ZCTA,model,method,nominal_level,prediction_lower,prediction_upper)]
stopifnot(nrow(R)==78588L,!anyDuplicated(R[,.(ZCTA,model,method)]),all(is.finite(R$prediction_lower)),all(is.finite(R$prediction_upper)),all(R$prediction_lower>=0),all(R$prediction_upper>=R$prediction_lower))
R[,reference_population:=N$reference_population[match(ZCTA,N$ZCTA)]]
R[,`:=`(lower_report_equivalents=prediction_lower*reference_population/1000,upper_report_equivalents=prediction_upper*reference_population/1000)]
R[,planning_midrange:=(lower_report_equivalents+upper_report_equivalents)/2]
R[,`:=`(target_is_unmet_need=FALSE,clinical_capacity_verified=FALSE,midrange_is_observed_outcome=FALSE)]
stopifnot(all(is.finite(R$upper_report_equivalents)),all(R$upper_report_equivalents>=R$lower_report_equivalents))
# Distances are spherical great-circle distances, not road travel time.
# Retain a 100 km sparse candidate graph for sensitivity radii 25/50/100 km.
rad <- pi/180; phi <- lat*rad; lam <- lon*rad; earth <- 6371.0088
E <- vector('list',nrow(N))
for(i in seq_len(nrow(N))) {
 v <- sin((phi-phi[i])/2)^2+cos(phi[i])*cos(phi)*sin((lam-lam[i])/2)^2
 d <- 2*earth*asin(sqrt(pmin(1,pmax(0,v))))
 j <- which(d<=100+1e-9)
 E[[i]] <- data.table(demand_index=i,candidate_index=j,distance_km=d[j])
}
E <- rbindlist(E); setorder(E,demand_index,candidate_index)
stopifnot(!anyDuplicated(E[,.(demand_index,candidate_index)]),all(E$distance_km>=0),all(E$distance_km<=100+1e-9),nrow(E[demand_index==candidate_index])==4366L,all(E[demand_index==candidate_index,distance_km]==0))
rev <- E[E,on=.(demand_index=candidate_index,candidate_index=demand_index),.(original=i.distance_km,reversed=distance_km)]
stopifnot(nrow(rev)==nrow(E),!anyNA(rev),max(abs(rev$original-rev$reversed))<1e-7)
cat('SPATIAL EDGE VALIDATION: PASS\n')
# Fixed illustrative scenarios, no actual healthcare staffing or costs inferred.
protocol <- list(primary_model='QRF_ENDPOINT',primary_method='CQR_SUPPRESSION_AWARE',adaptive_comparators=c('POPULATION_CQR','POP_DENSITY_NORMALIZED_CQR','WIDTH_NORMALIZED_CQR'),nominal_level=.9,radii_km=c(25,50,100),budget_fractions=c(.05,.10,.20),primary_radius_km=50,primary_budget_fraction=.10,capacity_unit='HYPOTHETICAL_REPORTED_PATIENT_EQUIVALENT',budget_reference='SUM_GLOBAL_ENDPOINT_CQR_PLANNING_MIDRANGE',uncertainty='RECTANGULAR_MARGINAL_INTERVAL_SCENARIO_NOT_JOINT_CONFIDENCE_SET',geography='HELD_OUT_ZCTAS_ONLY',test_results_previously_seen=TRUE,decision_experiment_retrospective=TRUE,actual_need_observed=FALSE,actual_capacity_observed=FALSE,model_refitting=FALSE)
ref <- R[model==protocol$primary_model & method==protocol$primary_method]
stopifnot(nrow(ref)==4366L)
budget <- data.table(fraction=protocol$budget_fractions,total_hypothetical_capacity=protocol$budget_fractions*sum(ref$planning_midrange))
print(budget)
coverage <- rbindlist(lapply(protocol$radii_km,function(r) E[distance_km<=r,.(radius_km=r,edges=.N,demand_nodes=uniqueN(demand_index),candidate_nodes=uniqueN(candidate_index),median_neighbors=as.numeric(median(tabulate(demand_index,nbins=nrow(N)))))]))
print(coverage)
objects <- list(Allocation_ZCTA_Nodes=N,Allocation_Demand_Interval_Scenarios=R,Allocation_Candidate_Edges=E)
paths <- file.path(o,paste0(names(objects),'.parquet'))
for(i in seq_along(paths)) {write_parquet(objects[[i]],paths[i]); chk<-as.data.table(read_parquet(paths[i])); stopifnot(nrow(chk)==nrow(objects[[i]]),identical(names(chk),names(objects[[i]]))); for(nm in names(chk)) stopifnot(isTRUE(all.equal(chk[[nm]],objects[[i]][[nm]],tolerance=0,check.attributes=FALSE)))}
fwrite(budget,file.path(a,'Allocation_Budget_Scenarios.csv')); fwrite(coverage,file.path(a,'Allocation_Graph_Summary.csv'))
protocol_path <- file.path(o,'Proposed_Allocation_Protocol.rds'); saveRDS(protocol,protocol_path); stopifnot(identical(readRDS(protocol_path),protocol),identical(md5(f),h))
paths <- c(paths,protocol_path); prov <- data.table(filename=basename(paths),md5=md5(paths)); fwrite(prov,file.path(a,'Allocation_Input_Provenance.csv')); print(prov)
cat('STEP 18A DECISION INPUTS COMPLETE\nNODES:',nrow(N),'\nINTERVAL SCENARIOS:',nrow(R),'\nEDGES:',nrow(E),'\nNO TEST OUTCOME VALUES USED IN INPUT CONSTRUCTION\nNO ACTUAL CLINICAL CAPACITY OR UNMET NEED CLAIMED\nNO OPTIMIZATION FITTED YET\n')
})

local({
 library(data.table)
 root <- file.path(Sys.getenv('USERPROFILE'),'OneDrive','Desktop','US_Healthcare_AI_Research')
 p <- file.path(root,'05_Data_Audit','AI_Temporal_Persistence_Benchmark')
 s <- file.path(root,'09_Spatial_Optimization','Stage7_Historical_Information_Benchmark')
 md5 <- function(x) unname(tools::md5sum(x))
 verify <- function(d){
   m <- fread(file.path(d,'Output_Manifest.csv'),colClasses='character')
   stopifnot(all(c('filename','md5') %in% names(m)),!anyDuplicated(m$filename),all(basename(m$filename)==m$filename))
   f <- file.path(d,m$filename); stopifnot(all(file.exists(f)),identical(md5(f),m$md5)); c(f,file.path(d,'Output_Manifest.csv'))
 }
 pf<-verify(p); sf<-verify(s)
 stopifnot(length(pf)==10L,length(sf)==13L)
 cat('BENCHMARK OUTPUT MANIFESTS: PASS\n')
 M<-fread(file.path(p,'Interval_Metrics.csv')); P<-fread(file.path(p,'Exact_Point_Metrics.csv'))
 O<-fread(file.path(s,'Observed_Leaderboard.csv')); G<-fread(file.path(s,'Paired_Service_Gains.csv')); C<-fread(file.path(s,'Scenario_Leaderboard.csv')); E<-fread(file.path(s,'Population_Group_Metrics.csv'))
 methods<-c('HISTORICAL_INTERVAL_RAW','HISTORICAL_INTERVAL_CALIBRATED','CQR_SUPPRESSION_AWARE','POPULATION_CQR')
 ids<-c('AI_DET','AI_DRO','AI_EQ_DRO','HIST_DET','HIST_DRO','HIST_EQ_DRO')
 A<-M[abs(nominal_level-.9)<1e-9]; A<-A[match(methods,method)]; O<-O[match(ids,policy)]
 stopifnot(identical(A$method,methods),all(A$n==4273),identical(O$policy,ids),nrow(G)==7L,nrow(C)==12L,nrow(E)==24L)
 close<-function(x,y,tol)stopifnot(all(is.finite(x)),all(abs(x-y)<=tol))
 close(A$mean_worst_score,c(296.1896,171.5631,646.4407,646.3388),.001)
 close(A$containment,c(.04212497,.90264451,.91153756,.91153756),1e-7)
 close(O$served_lower,c(1051551,1056233,1054340,1060806,1072012,1072072),1)
 close(G[gain_lower>15000 & policy=='HIST_EQ_DRO',gain_lower],15100.59531,.001)
 stopifnot(nrow(G[policy=='HIST_EQ_DRO' & reference=='AI_EQ_DRO'])==1L)
 cat('CONSOLE HEADLINE REPRODUCTION: PASS\n')
 fig<-file.path(root,'11_Figures','GADCO_Benchmark'); tab<-file.path(root,'12_Tables','GADCO_Benchmark'); dir.create(fig,recursive=TRUE,showWarnings=FALSE);dir.create(tab,recursive=TRUE,showWarnings=FALSE)
 col4<-c('#929292','#0072B2','#D55E00','#CC79A7'); col6<-rep(c('#D55E00','#0072B2'),each=3)
 labs4<-c('Raw history','Calibrated history','Global CQR','Population CQR'); labs6<-c('AI DET','AI DRO','AI EQ','Hist DET','Hist DRO','Hist EQ')
 panel<-function(v,labs,cols,ylab,title,lim=NULL,ref=NULL,digits=1){
 if(is.null(lim))lim<-c(0,max(v)*1.24)
 b<-barplot(v,names.arg=labs,col=cols,border=NA,ylim=lim,las=2,cex.names=.82,ylab=ylab,main=title,cex.main=.95)
 if(!is.null(ref))abline(h=ref,lty=2,col='#555555')
 text(b,v,formatC(v,format='f',digits=digits),pos=3,cex=.78,xpd=NA);box(bty='l')
 }
 draw1<-function(){
 par(mfrow=c(2,2),mar=c(7,5,3,1),oma=c(3,0,1,0),family='sans')
 panel(100*A$containment,labs4,col4,'Containment (%)','A. Conservative containment',c(0,110),90,1)
 panel(A$mean_width,labs4,col4,'Rate per 1,000 residents','B. Mean interval width')
 panel(A$mean_worst_score,labs4,col4,'Interval score','C. Mean worst-case score')
 panel(A$population_weighted_worst_score,labs4,col4,'Weighted interval score','D. Population-weighted worst-case score')
 mtext('Matched 4,273 ZCTAs; nominal 90%. Raw historical intervals are not calibrated prediction intervals.',side=1,outer=TRUE,line=1,cex=.75)
 }
 draw2<-function(){
 par(mfrow=c(2,2),mar=c(7,5,3,1),oma=c(3,0,1,0),family='sans')
 H<-G[match(paste0('HIST_',c('DET','DRO','EQ_DRO')),policy)] # first occurrence is the matched-source comparison
 stopifnot(identical(H$reference,paste0('AI_',c('DET','DRO','EQ_DRO'))))
 plot(NA,xlim=c(0,20000),ylim=c(.5,3.5),yaxt='n',xlab='Paired usable-service gain',ylab='',main='A. Historical minus AI (sharp bounds)',cex.main=.95);axis(2,at=3:1,labels=c('DET','DRO','EQ DRO'),las=1);abline(v=0,lty=2);segments(H$gain_lower,3:1,H$gain_upper,3:1,lwd=4,col='#0072B2');points(H$gain_lower,3:1,pch=16,col='#0072B2');points(H$gain_upper,3:1,pch=16,col='#0072B2')
 panel(O$unused_upper,labs6,col6,'Report-equivalent units','B. Unused capacity upper bound',digits=0)
 panel(O$mean_distance_km,labs6,col6,'Distance (km)','C. Mean geographic assignment distance',digits=2)
 panel(100*O$gap,labs6,col6,'Percentage points','D. Planned population-group disparity',digits=2)
 mtext('Common matched network and budget; hypothetical allocation, not clinical effectiveness. Bounds are not confidence intervals.',side=1,outer=TRUE,line=1,cex=.7)
 }
 export<-function(stem,fun){
 a<-file.path(fig,paste0(stem,'.png')); b<-file.path(fig,paste0(stem,'.pdf'))
 png(a,width=10,height=8,units='in',res=600);tryCatch(fun(),finally=dev.off())
 pdf(b,width=10,height=8,useDingbats=FALSE);tryCatch(fun(),finally=dev.off());c(a,b)
 }
 figs<-c(export('F09_Temporal_Persistence_Benchmark',draw1),export('F10_Predictive_Information_Decision_Quality',draw2))
 tables<-list(T11_Temporal_Interval_Metrics=M,T12_Temporal_Exact_Point_Metrics=P,T13_Historical_Allocation_Observed=O,T14_Historical_Paired_Service_Gains=G,T15_Historical_Cross_Scenario_Leaderboard=C,T16_Historical_Group_Metrics=E)
 tf<-file.path(tab,paste0(names(tables),'.csv'));for(k in seq_along(tf))fwrite(tables[[k]],tf[k])
 stopifnot(all(file.exists(c(figs,tf))),all(file.info(c(figs,tf))$size>0))
 # Inventory original UDS workbooks for a separate documentation check; do not infer suppression rules from filenames.
 raw<-file.path(root,'01_Raw_Data'); books<-list.files(raw,pattern='\\.(xlsx|xls|zip)$',recursive=TRUE,full.names=TRUE,ignore.case=TRUE)
 books<-books[grepl('uds|health.center|patient|zip.code',books,ignore.case=TRUE)]
 inventory<-file.path(tab,'UDS_Workbook_Candidates.csv');fwrite(data.table(path=books,bytes=file.info(books)$size),inventory)
 scripts<-file.path(Sys.getenv('USERPROFILE'),'Downloads',c('Step_21F_Temporal_Persistence_Benchmark.R','Step_21G_Historical_Information_Allocation.R','Step_21H_Final_Benchmark_Figures_Archive.R'))
 stopifnot(all(file.exists(scripts)))
 arc<-file.path(root,'15_Reproducibility_Archive',paste0('GADCO_Benchmark_Archive_',format(Sys.time(),'%Y%m%d_%H%M%S')));stopifnot(!dir.exists(arc));dir.create(arc,recursive=TRUE)
 src<-c(pf,sf,figs,tf,inventory,scripts); sub<-c(rep('21F_Persistence',length(pf)),rep('21G_Allocation',length(sf)),rep('Figures',length(figs)),rep('Tables',length(tf)+1L),rep('Scripts',length(scripts)))
 dst<-file.path(arc,sub,basename(src));stopifnot(!anyDuplicated(dst));for(d in unique(dirname(dst)))dir.create(d,recursive=TRUE,showWarnings=FALSE)
 stopifnot(all(file.copy(src,dst,overwrite=FALSE)),identical(md5(src),md5(dst)))
 fwrite(data.table(relative_path=file.path(sub,basename(src)),source_md5=md5(src),archive_md5=md5(dst),status='PASS'),file.path(arc,'Archive_Manifest.csv'))
 capture.output(sessionInfo(),file=file.path(arc,'R_Session_Info.txt'))
 writeLines(c('Local benchmark archive; original archives untouched.','Checksums verified against local output manifests and selected printed headline results.','Exploratory retrospective comparison; common AI-derived demand ceilings and equity denominators.','No independent end-to-end rerun; no refitting or reoptimization.','UDS workbook inventory is not suppression-rule verification. Review original documentation before public release.'),file.path(arc,'README.txt'))
 cat('STEP 21H BENCHMARK FIGURES AND ARCHIVE COMPLETE\n2 FIGURES (PNG AND PDF)\n6 TABLES\nARCHIVE COPY INTEGRITY: PASS\nFILES VERIFIED:',length(src),'\nUDS WORKBOOK CANDIDATES:',length(books),'\nARCHIVE:',arc,'\n'); print(data.table(file=basename(c(figs,tf)),md5=md5(c(figs,tf))))
})

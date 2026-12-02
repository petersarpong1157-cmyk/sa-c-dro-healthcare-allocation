local({
library(data.table); library(arrow); library(sf)
p <- file.path(Sys.getenv('USERPROFILE'),'OneDrive','Desktop','US_Healthcare_AI_Research')
f <- c(file.path(p,'09_Spatial_Optimization','Stage1_Decision_Inputs',c('Allocation_ZCTA_Nodes.parquet','Allocation_Demand_Interval_Scenarios.parquet')),file.path(p,'09_Spatial_Optimization','Stage5_GADCO_Equity','GADCO_Node_Plans.parquet'),file.path(p,'09_Spatial_Optimization','Stage6_Frozen_Decision_Evaluation','Frozen_Observed_Decision_Node_Evaluation.parquet'),file.path(p,'01_Raw_Data','Census_ZCTA','TIGER_2024_National_ZCTA.gpkg'))
h <- c('389372e8b831288d792534ab0ac8ef08','e0b3da05f361e972ba84a3ecfc113adb','4ecaf0ffe5cabfc30fdd753ba242fd99','d91b3bd9abce1ee8dd199d39d1991df8','5724e7bae89436bde75bad9f500db7fc')
md5 <- function(x) unname(tools::md5sum(x))
stopifnot(all(file.exists(f)),identical(md5(f),h));cat('SOURCE INTEGRITY: PASS\n')
out <- file.path(p,'11_Figures','GADCO_Additional'); tab <- file.path(p,'12_Tables','GADCO_Additional')
for(d in c(out,tab)) dir.create(d,recursive=TRUE,showWarnings=FALSE)
N <- as.data.table(read_parquet(f[1])); R <- as.data.table(read_parquet(f[2])); Z <- as.data.table(read_parquet(f[3])); Y <- as.data.table(read_parquet(f[4],col_select=tidyselect::all_of(c('policy','ZCTA','exact_outcome'))))
ids <- c('DET_07','DRO_01_R050','EQ_01_F08'); labels <- c('Deterministic','Balanced DRO','Equity-constrained DRO')
stopifnot(nrow(N)==4366L,nrow(Z)==170274L,!anyDuplicated(N$ZCTA),!anyDuplicated(Z[,.(policy,ZCTA)]))
r <- R[model=='QRF_ENDPOINT' & method=='CQR_SUPPRESSION_AWARE' & nominal_level==.9,.(ZCTA,width=prediction_upper-prediction_lower)]
y <- Y[policy=='DET_07',.(ZCTA,exact_outcome)]
z <- dcast(Z[policy%in%ids],ZCTA~policy,value.var='planned_service')
stopifnot(nrow(r)==4366L,nrow(y)==4366L,nrow(z)==4366L,!anyDuplicated(r$ZCTA),!anyDuplicated(y$ZCTA),sum(y$exact_outcome)==2217L)
D <- Reduce(function(a,b) merge(a,b,by='ZCTA',all=FALSE),list(N,r,y,z))
stopifnot(nrow(D)==4366L,all(D$width>=0),all(is.finite(D$width)),all(D$reference_population>0))
D[,`:=`(delta_det=1000*(EQ_01_F08-DET_07)/reference_population,delta_dro=1000*(EQ_01_F08-DRO_01_R050)/reference_population)]
stopifnot(abs(sum(D$EQ_01_F08)-sum(D$DET_07))<.01,abs(sum(D$EQ_01_F08)-sum(D$DRO_01_R050))<.01)
files <- character()
# All figures use base R or grid only; no ggplot2 rendering.
render_base <- function(name,w,h,draw) {
  for(ext in c('png','pdf')) {
    dest <- file.path(out,paste0(name,'.',ext))
    if(ext=='png') grDevices::png(dest,width=w,height=h,units='in',res=600,bg='white') else grDevices::pdf(dest,width=w,height=h,useDingbats=FALSE)
    tryCatch(draw(),finally=grDevices::dev.off())
    stopifnot(file.info(dest)$size>0); files <<- c(files,dest)
  }
}
savetab <- function(name,d){z<-file.path(tab,paste0(name,'.csv'));fwrite(d,z);stopifnot(nrow(fread(z))==nrow(d));files<<-c(files,z)}
# Architecture: fixed text and vector shapes, no inferred geographic patterns.
blocks <- data.frame(x=seq(1,7,by=2),heading=c('1. Data and partitions','2. Predictive uncertainty','3. Spatial decisions','4. Evaluation'),body=c('33,043 populated ZCTAs\n27,652 eligible outcomes\nExact and interval-censored\n\nTrain: 16,294\nValidation: 2,866\nCalibration: 4,126\nTest: 4,366','Endpoint quantile forests\n\nGlobal and adaptive CQR\n\n90% principal intervals\n80% and 95% sensitivity\n\nNo suppressed-count\nimputation','4,366 demand / candidate nodes\n50 km principal network\nSeven demand scenarios\n\nDRO: rho = 0.50\nEquity floor: 8%\nBudget: 10% of global\nmidrange demand','Frozen allocation policies\n\nCommon scenario comparisons\nObserved utilization bounds\nPaired usable-service gains\n\nState-deletion sensitivity\nNo reoptimization'),fill=c('#E8F0F7','#E8F0F7','#E8F3EF','#F2F2F2'))
# Use grid primitives for the architecture, independent of ggplot theme internals.
for(ext in c('png','pdf')) {
  dest <- file.path(out,paste0('F00_Methodology_Architecture.',ext))
  if(ext=='png') grDevices::png(dest,width=14,height=4.6,units='in',res=600,bg='white') else grDevices::pdf(dest,width=14,height=4.6)
  tryCatch({
    grid::grid.newpage()
    for(k in seq_len(nrow(blocks))) {
      x <- (k-.5)/4
      grid::grid.roundrect(x=x,y=.55,width=.225,height=.78,r=grid::unit(2,'mm'),gp=grid::gpar(fill=blocks$fill[k],col='#526678'))
      grid::grid.text(blocks$heading[k],x=x,y=.87,gp=grid::gpar(fontface='bold',fontsize=11))
      grid::grid.text(blocks$body[k],x=x,y=.54,gp=grid::gpar(fontsize=10,lineheight=1.15))
      if(k<4) grid::grid.lines(x=c(x+.114,x+.136),y=c(.55,.55),arrow=grid::arrow(length=grid::unit(2,'mm')),gp=grid::gpar(col='#526678'))
    }
    grid::grid.text('Prediction evaluation is spatially held out; allocation evaluation is retrospective. Scenarios are not a joint coverage region.',y=.07,gp=grid::gpar(fontsize=10))
  },finally=grDevices::dev.off())
  stopifnot(file.info(dest)$size>0);files<-c(files,dest)
}
cat('ARCHITECTURE EXPORT: PASS\n')
# Case studies: state membership from frozen register; cross-state ZCTAs omitted from maps only.
state_codes <- c('06','40','55'); state_names <- c('California','Oklahoma','Wisconsin')
M <- D[states%in%state_codes]; M[,state_name:=state_names[match(states,state_codes)]]
stopifnot(nrow(M)==2892L,all(M[, .N,by=states]$N>0))
G <- st_read(f[5],layer='zcta',quiet=TRUE); stopifnot('GEOID20'%in%names(G),!anyDuplicated(G$GEOID20))
ix <- match(M$ZCTA,G$GEOID20);stopifnot(!anyNA(ix)); G <- st_transform(st_make_valid(G[ix,]),5070)
stopifnot(identical(as.character(G$GEOID20),M$ZCTA),!any(st_is_empty(G)))
for(nm in c('state_name','width','exact_outcome','delta_det','delta_dro')) G[[nm]] <- M[[nm]]
# Shared, symmetric diverging scale across states and both policy contrasts; no clipping.
lim <- max(abs(c(M$delta_det,M$delta_dro))); stopifnot(is.finite(lim),lim>0)
wlim <- range(log1p(M$width)); stopifnot(diff(wlim)>0)
# Base graphics geometry plotting, shared legends, no ggplot2/patchwork.
seqpal <- grDevices::hcl.colors(256,'Viridis')
divpal <- grDevices::colorRampPalette(c('#D55E00','#FFFFFF','#0072B2'))(257)
colors_for <- function(v,limits,pal) {
  stopifnot(all(is.finite(v)),diff(limits)>0)
  idx <- 1L+as.integer(round((length(pal)-1)*(v-limits[1])/diff(limits)))
  pal[pmax(1L,pmin(length(pal),idx))]
}
# Symmetric asinh display expands near-zero differences without clipping.
# Legend ticks are back-transformed to original units.
shift_scale <- 1
slim <- asinh(lim/shift_scale)
map_panel <- function(g,v,limits,pal,title,censor=FALSE) {
  graphics::par(mar=c(.3,.3,2,.3))
  geom <- sf::st_geometry(g)
  plot(geom,col=colors_for(v,limits,pal),border=NA,axes=FALSE,asp=1)
  if(censor && any(!g$exact_outcome)) plot(geom[!g$exact_outcome],add=TRUE,col=NA,border='grey25',lwd=.25)
  graphics::title(main=title,cex.main=.85,line=.3)
}
legend_panel <- function(limits,pal,ticks,labels,title) {
  graphics::par(mar=c(3,2,2,2))
  graphics::plot.new();graphics::plot.window(xlim=limits,ylim=c(0,1),xaxs='i',yaxs='i')
  br <- seq(limits[1],limits[2],length.out=length(pal)+1L)
  graphics::rect(head(br,-1),.35,tail(br,-1),.8,col=pal,border=NA)
  graphics::axis(1,at=ticks,labels=labels,pos=.35,cex.axis=.8,tck=-.07)
  graphics::title(main=title,cex.main=.85,line=.1)
}
render_base('F07_Spatial_Allocation_Comparison',15,14,function(){
  graphics::layout(matrix(c(1:9,10,11,11),nrow=4,byrow=TRUE),heights=c(1,1,1,.22))
  graphics::par(oma=c(4,0,1,0),family='sans')
  for(st in state_names){
    g <- G[G$state_name==st,]
    map_panel(g,log1p(g$width),wlim,seqpal,paste(st,'| A. Uncertainty'),TRUE)
    map_panel(g,asinh(g$delta_det/shift_scale),c(-slim,slim),divpal,'B. Equity DRO minus deterministic')
    map_panel(g,asinh(g$delta_dro/shift_scale),c(-slim,slim),divpal,'C. Equity DRO minus balanced DRO')
  }
  wt <- seq(wlim[1],wlim[2],length.out=4)
  legend_panel(wlim,seqpal,wt,format(round(expm1(wt)),big.mark=','),'A. Interval width (log display)')
  st <- seq(-slim,slim,length.out=5)
  legend_panel(c(-slim,slim),divpal,st,format(round(sinh(st)*shift_scale,1),big.mark=','),'B/C. Service change per 1,000 residents (asinh display)')
  graphics::mtext('Eligible single-state test ZCTAs only; gaps are unmapped. Dark outlines in A indicate interval-censored outcomes.',side=1,outer=TRUE,line=2.5,cex=.85)
  graphics::mtext('A: global endpoint CQR, nominal 90%; B combines robustness and equity; C isolates the equity floor.',side=1,outer=TRUE,line=1.4,cex=.85)
  graphics::mtext('Hypothetical planned service, not clinical need or actual facility deployment. Shared scales; no clipping.',side=1,outer=TRUE,line=.3,cex=.85)
})
cat('SPATIAL MAP EXPORT: PASS\n')
savetab('T09_Spatial_Case_Study_Nodes',M[,.(ZCTA,states,reference_population,width,exact_outcome,DET_07,DRO_01_R050,EQ_01_F08,delta_det,delta_dro)])
# Group comparison on the common global midrange reference, not observed need.
Q <- Z[policy%in%ids,.(n=.N,planned_service=sum(planned_service),reference_midrange=sum(reference_midrange)),by=.(policy,population_group)]
Q[,fraction:=planned_service/reference_midrange];stopifnot(nrow(Q)==12L,all(Q[policy=='EQ_01_F08',fraction]>=.08-1e-8))
Q[,policy_label:=factor(policy,levels=ids,labels=labels)];Q[,group_label:=factor(as.character(population_group),levels=paste0('P',1:4),labels=c('1-100','101-1,000','1,001-10,000','Above 10,000'))]
stopifnot(!anyNA(Q$group_label))
render_base('F08_Population_Group_Allocation',9,5.5,function(){
  graphics::par(mar=c(6,5,3,1),oma=c(3,0,0,0),family='sans')
  mat <- matrix(NA_real_,nrow=3,ncol=4,dimnames=list(labels,levels(Q$group_label)))
  for(i in seq_len(nrow(Q))) mat[as.character(Q$policy_label[i]),as.character(Q$group_label[i])] <- 100*Q$fraction[i]
  stopifnot(all(is.finite(mat)))
  cols <- c('#888888','#D55E00','#0072B2')
  bp <- graphics::barplot(mat,beside=TRUE,col=cols,border=NA,ylim=c(0,max(mat)*1.35),ylab='Planned service / reference midrange (%)',names.arg=colnames(mat),cex.names=.9)
  graphics::abline(h=8,lty=2,col='grey40')
  graphics::text(bp,mat,labels=sprintf('%.2f',mat),pos=3,cex=.72)
  graphics::legend('top',legend=labels,fill=cols,bty='n',horiz=TRUE,cex=.85)
  graphics::mtext('Residential population group',side=1,line=3)
  graphics::mtext('Dashed line: 8% floor for equity-constrained DRO only. Common budget.',side=1,outer=TRUE,line=1.4,cex=.8)
  graphics::mtext('Predicted reported utilization, not clinical need.',side=1,outer=TRUE,line=.3,cex=.8)
})
cat('POPULATION FIGURE EXPORT: PASS\n')
savetab('T10_Population_Group_Allocation',Q)
stopifnot(identical(md5(f),h),length(files)==8L)
manifest <- data.table(path=files,md5=md5(files));fwrite(manifest,file.path(tab,'Additional_Publication_Manifest.csv'))
print(M[,.N,by=state_name]);print(Q);print(manifest)
cat('STEP 20D ADDITIONAL FIGURES COMPLETE\nSOURCE INTEGRITY: PASS\n3 FIGURES (PNG AND PDF)\n2 TABLES\nNO REFITTING OR REOPTIMIZATION\nORIGINAL PUBLICATION ARCHIVE UNCHANGED\n')
})

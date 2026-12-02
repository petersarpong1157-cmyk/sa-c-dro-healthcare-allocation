local({
library(data.table)
library(ggplot2)
p <- file.path(Sys.getenv('USERPROFILE'),'OneDrive','Desktop','US_Healthcare_AI_Research')
a <- file.path(p,'05_Data_Audit','Final_Methodological_Audit')
f <- file.path(p,'11_Figures','GADCO_Final'); t <- file.path(p,'12_Tables','GADCO_Final')
for(d in c(f,t)) dir.create(d,recursive=TRUE,showWarnings=FALSE)
md5 <- function(x) unname(tools::md5sum(x))
m <- fread(file.path(a,'Final_Audit_Provenance.csv'))
paths <- file.path(a,m$filename)
stopifnot(all(file.exists(paths)),identical(md5(paths),m$md5))
read <- function(n) fread(file.path(a,paste0(n,'.csv')))
s <- read('Sharp_Service_Fraction_Bounds'); g <- read('Reproduced_Paired_Service_Gains'); l <- read('State_Deletion_Service_Gains'); c <- read('Reproduced_Conformal_Metrics'); k <- read('State_Deletion_Conformal_Sensitivity'); e <- read('Reproduced_Equity_Frontier'); q <- read('Reproduced_Common_Scenario_Quotas')
stopifnot(nrow(s)==39L,nrow(g)==117L,nrow(l)==24L,nrow(c)==54L,nrow(k)==24L,nrow(e)==39L,nrow(q)==273L)
ids <- c('DET_07','DRO_01_R050','EQ_01_F08','ROB_01'); labs <- c('Deterministic','Balanced DRO','Equity-constrained DRO','Fully robust')
policy_label <- function(x) factor(x,levels=ids,labels=labs)
st <- c('06','10','12','15','32','40','50','55'); sn <- c('California','Delaware','Florida','Hawaii','Nevada','Oklahoma','Vermont','Wisconsin')
state_label <- function(x) factor(sprintf('%02d',as.integer(x)),levels=rev(st),labels=rev(sn))
base <- theme_bw(base_size=11)+theme(panel.grid.minor=element_blank(),panel.grid.major.y=element_blank(),legend.position='bottom',plot.title=element_text(face='bold'),plot.caption=element_text(hjust=0,size=9))
figs <- character(); tables <- character()
savefig <- function(name,plot,w=7.4,h=4.6){
 for(ext in c('png','pdf')){z<-file.path(f,paste0(name,'.',ext));ggsave(z,plot=plot,width=w,height=h,units='in',dpi=600,bg='white');stopifnot(file.info(z)$size>0);figs<<-c(figs,z)}
}
savetab <- function(name,d){z<-file.path(t,paste0(name,'.csv'));fwrite(d,z);stopifnot(nrow(fread(z))==nrow(d));tables<<-c(tables,z)}
# Figure 1: all 90% conformal specifications, score versus containment.
c90 <- c[nominal_level==.9]; stopifnot(nrow(c90)==18L)
c90[,family:=ifelse(grepl('QRF',model),'Conditional quantile forest','Symmetric point model')]
p1 <- ggplot(c90,aes(score,100*coverage,shape=family,colour=family))+geom_hline(yintercept=90,linetype=2,colour='grey45')+geom_point(size=3,alpha=.85)+scale_colour_manual(values=c('#0072B2','#D55E00'))+labs(x='Mean worst-case interval score (lower is better)',y='Conservative containment (%)',colour=NULL,shape=NULL,caption='Nominal 90% intervals; 4,366 held-out ZCTAs. Dashed line: nominal coverage.')+base
savefig('F01_Conformal_Performance',p1)
# Figure 2: common-scenario equity frontier.
ef <- e[policy%in%c('EQ_01_F00','EQ_01_F06','EQ_01_F08','EQ_01_F09')];ef[,floor:=as.integer(sub('.*F','',policy))];setorder(ef,floor)
stopifnot(nrow(ef)==4L,max(abs(ef$worst-.867877))<1e-6)
el <- melt(ef,id.vars='floor',measure.vars=c('worst','mean','minimum','gap'),variable.name='metric',value.name='value');el[,metric:=factor(metric,levels=c('worst','mean','minimum','gap'),labels=c('Worst-case quota attainment','Mean quota attainment','Minimum group service','Group service gap'))]
p2 <- ggplot(el,aes(floor,100*value))+geom_line(colour='#0072B2')+geom_point(size=2.5,colour='#0072B2')+facet_wrap(~metric,scales='free_y',ncol=2)+scale_x_continuous(breaks=c(0,6,8,9))+labs(x='Minimum group service floor (%)',y='Percent or percentage points',caption='Common global-CQR stress scenarios; fixed budget and 50 km network. Panels have different scales.')+base
savefig('F02_Equity_Robustness_Frontier',p2,7.4,5.3)
# Figure 3: sharp service fraction bounds.
ss <- s[policy%in%ids];ss[,label:=policy_label(policy)]
p3 <- ggplot(ss,aes(y=label,x=100*sharp_fraction_lower,xend=100*sharp_fraction_upper,yend=label))+geom_segment(linewidth=1.2,colour='#0072B2')+geom_point(aes(x=100*sharp_fraction_lower),size=2)+geom_point(aes(x=100*sharp_fraction_upper),size=2)+labs(x='Usable service / observed reported utilization (%)',y=NULL,caption='Sharp bounds over admissible suppressed outcomes; not confidence intervals.')+base
savefig('F03_Sharp_Service_Bounds',p3)
# Figure 4: geographic sensitivity, all three comparisons.
ll <- l[policy=='EQ_01_F08'];ll[,state:=state_label(excluded_state)];ll[,reference_label:=policy_label(reference)]
stopifnot(!anyNA(ll$state),!anyNA(ll$reference_label))
ll[,direction:=ifelse(gain_lower>0,'Positive',ifelse(gain_upper<0,'Negative','Indeterminate'))]
p4 <- ggplot(ll,aes(y=state,x=gain_lower,xend=gain_upper,yend=state,colour=direction))+geom_vline(xintercept=0,linetype=2)+geom_segment(linewidth=1)+geom_point(aes(x=gain_lower),size=1.5)+geom_point(aes(x=gain_upper),size=1.5)+facet_wrap(~reference_label,ncol=1)+scale_colour_manual(values=c(Positive='#0072B2',Negative='#D55E00',Indeterminate='#777777'))+labs(x='Paired usable-service gain (report-equivalent units)',y='Excluded state',colour=NULL,caption='Fixed allocations; state deletion includes cross-state ZCTAs touching that state. No reoptimization.')+base
savefig('F04_State_Deletion_Service_Gains',p4,7.4,8.5)
# Figure 5: conformal state deletion sensitivity.
kk <- copy(k);kk[,state:=state_label(excluded_state)];kk[,method:=factor(method,levels=c('POPULATION_CQR','POP_DENSITY_NORMALIZED_CQR','WIDTH_NORMALIZED_CQR'),labels=c('Population','Population-density','Width-normalized'))]
p5 <- ggplot(kk,aes(mean_score_gain,state,colour=method,shape=method))+geom_vline(xintercept=0,linetype=2)+geom_point(position=position_dodge(width=.55),size=2.5)+labs(x='Mean worst-case score gain versus global CQR',y='Excluded state',colour=NULL,shape=NULL,caption='Positive values favor adaptive calibration. Descriptive sensitivity, not inference.')+base
savefig('F05_Adaptive_CQR_State_Deletion',p5)
# Figure 6: scenario attainment trade-offs.
qq <- q[policy%in%ids];qq[,label:=policy_label(policy)];qq[,scenario:=factor(scenario,levels=c('LOWER','MIDRANGE','UPPER','UPPER_P1','UPPER_P2','UPPER_P3','UPPER_P4'))]
p6 <- ggplot(qq,aes(scenario,100*quota_recomputed,colour=label,group=label,shape=label))+geom_line()+geom_point(size=2)+labs(x='Common demand stress scenario',y='Proportional quota attainment (%)',colour=NULL,shape=NULL,caption='Scenario-based modeled performance; no joint coverage or scenario probability claim.')+base+theme(axis.text.x=element_text(angle=25,hjust=1))
savefig('F06_Common_Scenario_Tradeoffs',p6,8,4.8)
# Full precision tables, including negative findings.
savetab('T01_Conformal_All_Levels',c);savetab('T02_Equity_Frontier',ef);savetab('T03_Sharp_Service_Bounds_All_Policies',s);savetab('T04_Paired_Service_Gains_All_Policies',g);savetab('T05_State_Deletion_Service',l);savetab('T06_State_Deletion_Conformal',k);savetab('T07_Common_Scenario_Quotas',q);savetab('T08_All_Policy_Equity_Metrics',e)
stopifnot(length(figs)==12L,length(tables)==8L,identical(md5(paths),m$md5))
manifest<-data.table(path=c(figs,tables),md5=md5(c(figs,tables)));fwrite(manifest,file.path(t,'Publication_Output_Manifest.csv'))
cat('STEP 20B PUBLICATION OUTPUTS COMPLETE\nAUDITED SOURCE INTEGRITY: PASS\nFIGURES: 6 (PDF AND 600 DPI PNG)\nTABLES: 8\nNO REFITTING OR REOPTIMIZATION\n');print(manifest)
})

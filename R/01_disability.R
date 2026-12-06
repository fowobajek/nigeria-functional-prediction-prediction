#!/usr/bin/env Rscript
script<-sub("^--file=","",grep("^--file=",commandArgs(),value=TRUE)[1]);source(Sys.getenv("DHS_SAP_COMMON",file.path(dirname(script),"common.R")))
prepare_disability <- function(cfg) {
 data.table::rbindlist(lapply(c(2018,2024),function(y){
  domains<-c("hdis2","hdis4","hdis5","hdis6","hdis7","hdis8")
  r<-raw_read(cfg,y,"PR",c(design_vars(),"hv103","hv105","hv104","hv027","hdis9","hv106","hv115",household_fields(),domains))
  d<-add_household(make_design_fields(r,y),r);d$education<-valid_num(r,"hv106",0,3);d$marital<-valid_num(r,"hv115",0,5);d$age<-num(r$hv105);d$sex<-num(r$hv104)
  d$eligible<-num(r$hv103)==1&d$age>=15&d$age<=95&d$sex%in%1:2&(y!=2018|num(r$hv027)==0)
  d$cell<-age_cell(d$age,d$sex)
  a<-sapply(domains,function(v){z<-num(r[[v]]);z[!z%in%1:4]<-NA;z})
  define<-function(k)ifelse(rowSums(a>=k,na.rm=TRUE)>0,1,ifelse(rowSums(!is.na(a))==6,0,NA_real_))
  d$severe<-define(3);d$any_difficulty<-define(2);d$cannot<-define(4)
  d$complete_six<-as.numeric(rowSums(!is.na(a))==6)
  for(j in seq_along(domains))d[[domains[j]]]<-ifelse(is.na(a[,j]),NA_real_,as.numeric(a[,j]>=3))
  z<-num(r$hdis9);d$summary_disagreement<-ifelse(z%in%1:4&!is.na(d$severe),as.numeric((z>=3)!=d$severe),NA_real_)
  stage<-ifelse(y==2018&!(num(r$hv027)%in%0),"Module structurally excluded",ifelse(!(num(r$hv103)%in%1),"Not de facto",ifelse(!(d$eligible%in%TRUE),"Outside age/sex eligibility",ifelse(is.na(d$severe),"Eligible unclassified severe difficulty","Eligible classified severe difficulty"))))
  write_tab(data.table::data.table(stage)[,.N,by=stage],cfg,paste0("cohort_stages_",y));d
 }))
}
main<-function(){
 cfg<-cli("01_disability");d<-prepare_disability(cfg)
 outcomes<-c("severe","any_difficulty","cannot","hdis2","hdis4","hdis5","hdis6","hdis7","hdis8")
 audit_cohort(d,cfg,c(outcomes,"summary_disagreement"));ref<-reference_cells(d,2018);write_tab(ref,cfg,"fixed_2018_age_sex_standard")
 if(cfg$mode=="run"){
  secondary_associations(d,cfg,"severe",c("age","sex","education","marital","wealth","urban","hhsize","head_sex","zone"))
  estimates<-data.table::rbindlist(lapply(outcomes,function(v)direct_table(d,v,ref)))
  write_tab(estimates,cfg,"standardised_prevalence");change<-period_change(estimates,2018,2024)
  change[,p:=2*pnorm(-abs(change/se))];change[,p_holm:=p.adjust(p,"holm"),by=state]
  write_tab(change,cfg,"standardised_change");write_tab(direct_table(d,"severe"),cfg,"crude_severe_prevalence")
  complete<-data.table::copy(d);complete[complete_six==0,severe:=NA_real_]
  write_tab(direct_table(complete,"severe",ref),cfg,"complete_six_sensitivity")
  for(y in c(2018,2024)){t<-estimates[year==y&outcome=="severe"];labelled_map(t,cfg,paste0("labelled_disability_",y),y,"Severe functional limitation, age 15+",population="De facto adults; classified six-domain composite; 2018 age/sex standard");spatial_fit(t,cfg,paste0("disability_",y),y)}
 }
 write_concept_dag(cfg,"disability");finish(cfg)
}
if(Sys.getenv("DHS_SAP_TEST")!="1")main()

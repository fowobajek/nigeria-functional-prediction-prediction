# Official-report reconciliation and post-hoc state diagnostics. No original files changed.
base<-normalizePath('.')
out<-file.path(base,'results','reconciliation')
Sys.setenv(DHS_SAP_TEST='1',DHS_SAP_COMMON=file.path(base,'R/common.R'))
source(file.path(base,'R/01_disability.R'));data.table::setDTthreads(1)
cfg<-list(root=normalizePath(Sys.getenv('DHS_PROJECT_ROOT', getwd())),out=out,seed=20261203L,mode='audit',spatial=FALSE)
saved<-file.path(base,'results','primary')
d<-prepare_disability(cfg)
domains<-c('hdis2','hdis4','hdis5','hdis6','hdis7','hdis8')
raw<-data.table::rbindlist(lapply(c(2018,2024),function(y){
 r<-raw_read(cfg,y,'PR',c(design_vars(),'hv103','hv105','hv104','hv027','hv003','hdis9',domains))
 z<-make_design_fields(r,y)
 for(v in c('hv103','hv105','hv104','hv027','hv003','hdis9',domains))z[[v]]<-num(r[[v]])
 z[,module:=y!=2018|hv027==0];z
}))
stopifnot(nrow(raw)==nrow(d),identical(raw$psu,d$psu),identical(raw$hh,d$hh))
fwrite<-data.table::fwrite
fwrite(raw[,.(n=.N,observed_domains=sum(rowSums(!is.na(.SD))>0)),by=.(year,hv027),.SDcols=domains],file.path(out,'module_availability.csv'))
# Reports include unknown responses in the denominator. This is report reproduction,
# not recoding unknowns to healthy in the SAP analysis. Compare known-age and >= age conventions.
bench<-data.table::fread(file.path(out,'official_adult_benchmarks.csv'))
res<-list()
for(i in seq_len(nrow(bench))){
 b<-bench[i]
 for(rule in c('known_age_15plus','age_15plus_including_code98')){
  z<-raw[year==b$year&module&hv103==1&hv104==b$sex&hv105>=15&(rule!='known_age_15plus'|hv105<=95)&(b$state=='national'|state==b$state)]
  res[[length(res)+1]]<-data.table::data.table(b,age_rule=rule,unweighted_n=nrow(z),weight_sum=sum(z$w),severe_pct=100*sum(z$w[z$hdis9%in%3:4])/sum(z$w),some_pct=100*sum(z$w[z$hdis9%in%2])/sum(z$w),cannot_pct=100*sum(z$w[z$hdis9%in%4])/sum(z$w),missing_summary=sum(!z$hdis9%in%1:4))
 }
}
cmp<-data.table::rbindlist(res);cmp[,difference_pp:=severe_pct-official_severe_pct]
cmp[,matches_published_rounding:=abs(difference_pp)<=.05000001]
cmp[,weighted_count_difference:=weight_sum-official_weighted_n]
fwrite(cmp,file.path(out,'official_adult_reconciliation.csv'))
print(cmp[,.(cells=.N,matches=sum(matches_published_rounding),max_difference_pp=max(abs(difference_pp)),max_count_difference=max(abs(weighted_count_difference))),by=.(year,age_rule)])
fwrite(cmp[matches_published_rounding==FALSE],file.path(out,'adult_rounding_discrepancies.csv'))
# Reproduce all rows of national disability-by-age/domain table, keeping missing in denominator.
nat<-list()
for(y in c(2018,2024))for(rule in c('known_age','including_code98')){
 z<-raw[year==y&module&hv103==1&hv105>=5&(rule!='known_age'|hv105<=95)]
 groups<-list(Total=rep(TRUE,nrow(z)),`Age 15 and over`=z$hv105>=15,`5-9`=z$hv105>=5&z$hv105<10,`10-14`=z$hv105>=10&z$hv105<15,`15-19`=z$hv105>=15&z$hv105<20,`20-29`=z$hv105>=20&z$hv105<30,`30-39`=z$hv105>=30&z$hv105<40,`40-49`=z$hv105>=40&z$hv105<50,`50-59`=z$hv105>=50&z$hv105<60,`60+`=z$hv105>=60&z$hv105<=95)
 for(v in c('hdis9',domains))for(g in if(v=='hdis9')names(groups) else 'Total'){
  q<-z[groups[[g]]%in%TRUE];a<-q[[v]]
  nat[[length(nat)+1]]<-data.table::data.table(year=y,age_rule=rule,variable=v,group=g,n=nrow(q),weighted_n=sum(q$w),no_pct=100*sum(q$w[a%in%1])/sum(q$w),some_pct=100*sum(q$w[a%in%2])/sum(q$w),alot_pct=100*sum(q$w[a%in%3])/sum(q$w),cannot_pct=100*sum(q$w[a%in%4])/sum(q$w),unknown_pct=100*sum(q$w[!a%in%1:4])/sum(q$w),severe_pct=100*sum(q$w[a%in%3:4])/sum(q$w))
 }
}
nat<-data.table::rbindlist(nat);fwrite(nat,file.path(out,'official_national_reproduction.csv'));print(nat[variable=='hdis9'&group%in%c('Total','Age 15 and over')])
fwrite(raw[module&hv103==1&hv105>=95,.(n=.N,weight=sum(w)),by=.(year,hv105)],file.path(out,'topcoded_unknown_age.csv'))
# Match the existing SAP composite; identify exactly why report and SAP denominators differ.
fwrite(data.table::rbindlist(lapply(c(2018,2024),function(y){
 z<-d[year==y&eligible%in%TRUE];r<-raw[year==y&module&hv103==1&hv105>=15&hv105<=95&hv104%in%1:2]
 data.table::data.table(year=y,eligible=nrow(z),weighted_eligible=sum(z$w),unclassified=sum(is.na(z$severe)),weighted_unclassified=sum(z$w[is.na(z$severe)]),report_denominator_pct=100*sum(r$w[r$hdis9%in%3:4])/sum(r$w),SAP_classified_pct=100*wm(z$severe,z$w))
})),file.path(out,'national_denominator_bridge.csv'))
# Post-hoc composition, domain, and cluster influence audits, all 37 states.
t<-data.table::fread(file.path(saved,'standardised_prevalence.csv'))[outcome=='severe'&state!='national']
cr<-data.table::fread(file.path(saved,'crude_severe_prevalence.csv'))[state!='national']
t<-merge(t,cr[,.(year,state,crude=estimate)],by=c('year','state'))
t[,`:=`(rse=se/estimate,ci_width_pp=100*(upper-lower),precision_flag=se/estimate>.3|events<20,flag_reason=ifelse(se/estimate>.3&events<20,'RSE >30% and <20 events',ifelse(se/estimate>.3,'RSE >30%',ifelse(events<20,'<20 events','No review precision flag'))))]
fwrite(t,file.path(out,'state_estimates_precision.csv'))
comp<-d[eligible%in%TRUE,.(n=.N,classified=sum(!is.na(severe)),events=sum(severe==1,na.rm=TRUE),weighted_n=sum(w),age60_pct=100*wm(age>=60,w),female_pct=100*wm(sex==2,w),urban_pct=100*wm(urban,w),missing_pct=100*mean(is.na(severe)),crude_pct=100*wm(severe,w)),by=.(year,state)]
fwrite(comp,file.path(out,'state_composition.csv'))
cells<-d[eligible%in%TRUE,.(n=.N,events=sum(severe==1,na.rm=TRUE),weighted_n=sum(w),severe_pct=100*wm(severe,w)),by=.(year,state,cell)]
fwrite(cells,file.path(out,'state_age_sex_cells.csv'))
dom<-data.table::fread(file.path(saved,'standardised_prevalence.csv'))[state%in%c('taraba','abia','benue')]
fwrite(dom,file.path(out,'priority_states_domain_estimates.csv'))
ref<-data.table::fread(file.path(saved,'fixed_2018_age_sex_standard.csv'))
infl<-list();pc<-list()
for(y in c(2018,2024))for(s in sort(unique(d$state))){
 z<-d[year==y&state==s&eligible%in%TRUE&!is.na(severe)]
 totals<-z[,.(W=sum(w),Y=sum(w*severe)),by=cell];totals<-merge(totals,ref,by='cell')
 per<-z[,.(cw=sum(w),cy=sum(w*severe),events=sum(severe),n=.N),by=.(psu,cell)]
 full<-sum(totals$share*totals$Y/totals$W)
 vals<-sapply(unique(z$psu),function(k){q<-merge(totals,per[psu==k],by='cell',all.x=TRUE);q[is.na(cw),`:=`(cw=0,cy=0)];if(any(q$W-q$cw<=0))return(NA_real_);sum(q$share*(q$Y-q$cy)/(q$W-q$cw))})
 cl<-z[,.(n=.N,events=sum(severe),event_weight=sum(w*severe),weight=sum(w)),by=psu]
 # Only aggregate influence summaries are exported; no cluster identifiers/locations.
 infl[[length(infl)+1]]<-data.table::data.table(year=y,state=s,full_pct=100*full,leave_one_psu_min_pct=100*min(vals,na.rm=TRUE),leave_one_psu_max_pct=100*max(vals,na.rm=TRUE),max_absolute_shift_pp=100*max(abs(vals-full),na.rm=TRUE),unsupported_deletions=sum(!is.finite(vals)),psus=nrow(cl),psus_with_events=sum(cl$events>0),max_one_psu_event_share=max(cl$event_weight)/sum(cl$event_weight))
}
infl<-data.table::rbindlist(infl);fwrite(infl,file.path(out,'state_leave_one_PSU_influence.csv'));print(infl[state%in%c('taraba','abia','benue')])
change<-data.table::fread(file.path(saved,'standardised_change.csv'))[outcome=='severe'&state!='national']
change[,p_holm_37_states_posthoc:=p.adjust(p,'holm')]
fwrite(change,file.path(out,'state_change_with_posthoc_multiplicity.csv'))
fwrite(data.table::data.table(check=c('SAP vs recomputed state standardisation','All adult benchmark rows present','All 74 state-wave influence estimates finite'),passed=c(max(abs(merge(t,infl,by=c('year','state'))[,100*estimate-full_pct]))<1e-8,nrow(bench)==152,all(is.finite(infl$max_absolute_shift_pp)))),file.path(out,'verification.csv'))
writeLines(capture.output(sessionInfo()),file.path(out,'sessionInfo.txt'))
cat('Reconciliation and aggregate state diagnostics complete.\n')

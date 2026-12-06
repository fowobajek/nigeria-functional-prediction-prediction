# Display-only revisions of saved SAP 1 estimates. Does not fit models.
base<-normalizePath('.')
Sys.setenv(DHS_SAP_COMMON=file.path(base,'R/common.R'));source(file.path(base,'R/common.R'))
need(c('sf','ggplot2','ggrepel'));data.table::setDTthreads(1)
out<-file.path(base,'results','reconciliation')
cfg<-list(root=normalizePath(Sys.getenv('DHS_PROJECT_ROOT', getwd())),out=out,seed=20261203L,mode='run')
t<-data.table::fread(file.path(out,'state_estimates_precision.csv'))
shapes<-list(`2018`=boundaries(cfg,2018),`2024`=boundaries(cfg,2024))
bb<-sf::st_bbox(do.call(rbind,shapes));padx<-.10*(bb['xmax']-bb['xmin']);pady<-.04*(bb['ymax']-bb['ymin'])
labs_export<-list()
for(y in c(2018,2024)){
 s<-shapes[[as.character(y)]];a<-t[year==y];j<-match(s$state,a$state)
 stopifnot(!anyNA(j),nrow(s)==37,all(a$estimate>=0&a$estimate<=.12))
 s$value<-100*a$estimate[j];s$flag<-a$precision_flag[j]
 xy<-sf::st_coordinates(sf::st_point_on_surface(sf::st_geometry(s)))
 lab<-data.frame(state=s$state,x=xy[,1],y=xy[,2],flag=s$flag,
  label=paste0(ifelse(s$state=='fct','FCT',tools::toTitleCase(tolower(s$REGNAME))),ifelse(s$flag,' *',''),'\n',sprintf('%.1f%%',s$value),'\n',sprintf('[%.1f, %.1f]',100*a$lower[j],100*a$upper[j])))
 labs_export[[as.character(y)]]<-data.table::data.table(year=y,lab)
 coverage<-if(y==2018)'2018: disability module in two-thirds of households; Borno coverage limited (11 LGAs excluded).' else '2024: full household disability module; inaccessible clusters excluded in seven states.'
 p<-ggplot2::ggplot(s)+ggplot2::geom_sf(ggplot2::aes(fill=value),colour='#65746a',linewidth=.28)+
  ggrepel::geom_label_repel(data=lab,ggplot2::aes(x=x,y=y,label=label),inherit.aes=FALSE,size=2.8,lineheight=.95,fill='#FFFFFFE8',label.size=0,label.padding=grid::unit(.12,'lines'),box.padding=.3,point.padding=.1,force=2,max.overlaps=Inf,max.iter=50000,max.time=3,seed=cfg$seed,min.segment.length=0,segment.colour='#49574e')+
  ggplot2::scale_fill_gradientn(colours=c('#f7fcf5','#c7e9c0','#74c476','#238b45','#00441b'),limits=c(0,12),breaks=seq(0,12,2),labels=function(x)paste0(x,'%'),name='Severe difficulty\nPrevalence (%)',na.value='#cccccc')+
  ggplot2::coord_sf(xlim=c(bb['xmin']-padx,bb['xmax']+padx),ylim=c(bb['ymin']-pady,bb['ymax']+pady),clip='off')+
  ggplot2::theme_void(base_size=12)+ggplot2::theme(legend.position='bottom',legend.key.width=grid::unit(2,'cm'),plot.title=ggplot2::element_text(face='bold',size=19),plot.subtitle=ggplot2::element_text(size=11),plot.caption=ggplot2::element_text(hjust=0,size=9))+
  ggplot2::labs(title=paste0(y,': severe functional difficulty among adults'),subtitle='De facto adults aged 15+ | Direct survey estimates, standardised to 2018 age/sex composition\nLabels: prevalence % [95% confidence interval]. Identical 0–12% scale in both waves.',caption=paste0('Source: Nigeria DHS ',y,' PR microdata and DHS state boundaries. All 36 states and FCT labelled.\n* Review precision flag: RSE >30% or fewer than 20 events; estimate retained, not a significance marker.\n',coverage,'\nDefinition: at least a lot of difficulty in one of six domains; classified respondents; unknown age excluded.'))
 save_figure(p,cfg,paste0('disability_',y,'_labelled_uncertainty'),width=12,height=12)
}
data.table::fwrite(data.table::rbindlist(labs_export),file.path(out,'map_labels_and_intervals.csv'))
# Companion interval display: alphabetical ordering avoids presenting uncertainty as a ranked league table.
t[,state_label:=ifelse(state=='fct','FCT',tools::toTitleCase(gsub('crossriver','Cross River',gsub('akwaibom','Akwa Ibom',state))))]
t[,state_label:=factor(state_label,levels=rev(sort(unique(state_label))))]
p<-ggplot2::ggplot(t,ggplot2::aes(x=100*estimate,y=state_label))+
 ggplot2::geom_errorbar(ggplot2::aes(xmin=100*lower,xmax=100*upper),orientation='y',width=.25,colour='#577468')+
 ggplot2::geom_point(ggplot2::aes(shape=precision_flag),size=2,colour='#005a32')+
 ggplot2::facet_wrap(~year,nrow=1)+ggplot2::scale_shape_manual(values=c(`FALSE`=16,`TRUE`=1),labels=c(`FALSE`='No review precision flag',`TRUE`='RSE >30% or <20 events'),name=NULL)+
 ggplot2::scale_x_continuous(limits=c(0,14),breaks=seq(0,14,2))+
 ggplot2::theme_minimal(base_size=11)+ggplot2::theme(panel.grid.major.y=ggplot2::element_blank(),legend.position='bottom',plot.title=ggplot2::element_text(face='bold'))+
 ggplot2::labs(title='State estimates with their survey uncertainty',subtitle='Severe functional difficulty, de facto adults aged 15+; fixed 2018 age/sex standard',x='Prevalence (%) and 95% confidence interval',y=NULL,caption='Source: NDHS 2018 and 2024. Direct survey estimates; alphabetical state order.\nPrecision flags are post-hoc review diagnostics. National/state coverage limitations apply; intervals omit nonsampling error.')
save_figure(p,cfg,'disability_state_confidence_intervals',width=11,height=12)
change<-data.table::fread(file.path(out,'state_change_with_posthoc_multiplicity.csv'))
change[,state_label:=factor(ifelse(state=='fct','FCT',tools::toTitleCase(gsub('crossriver','Cross River',gsub('akwaibom','Akwa Ibom',state)))),levels=levels(t$state_label))]
p<-ggplot2::ggplot(change,ggplot2::aes(x=100*change,y=state_label))+ggplot2::geom_vline(xintercept=0,colour='grey55',linetype=2)+
 ggplot2::geom_errorbar(ggplot2::aes(xmin=100*lower,xmax=100*upper),orientation='y',width=.3,colour='#386878')+ggplot2::geom_point(size=2,colour='#005f73')+
 ggplot2::theme_minimal(base_size=11)+ggplot2::theme(panel.grid.major.y=ggplot2::element_blank())+
 ggplot2::labs(title='Change in severe functional difficulty, 2018–2024',subtitle='De facto adults aged 15+; fixed 2018 age/sex standard',x='Change (percentage points) with pointwise 95% confidence interval',y=NULL,caption='Source: NDHS microdata. Independent-wave Taylor variances; direct estimates.\nExploratory state contrasts. Intervals are not simultaneous; post-hoc Holm results are supplied in the CSV table.')
save_figure(p,cfg,'disability_state_change_intervals',width=9,height=12)
cat('Four figures exported in PDF, SVG, PNG and TIFF. Original maps and estimates preserved.\n')

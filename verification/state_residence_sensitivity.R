# Post-hoc diagnostic motivated by observed urban-composition shifts, not a new primary analysis.
base<-normalizePath('.')
Sys.setenv(DHS_SAP_TEST='1',DHS_SAP_COMMON=file.path(base,'R/common.R'));source(file.path(base,'R/01_disability.R'))
data.table::setDTthreads(1)
out<-file.path(base,'results','reconciliation')
cfg<-list(root=normalizePath(Sys.getenv('DHS_PROJECT_ROOT', getwd())),out=file.path(out,'residence_audit'),seed=20261203L,mode='audit',spatial=FALSE)
dir.create(cfg$out,showWarnings=FALSE);d<-prepare_disability(cfg)
d[,cell:=interaction(cell,factor(urban,levels=0:1),drop=TRUE)]
ref<-reference_cells(d,2018)
# Collapse the output grouping only; retain every record in the survey design.
d[!state%in%c('taraba','abia','benue'),state:='other_states']
t<-direct_table(d,'severe',ref)
data.table::fwrite(ref,file.path(out,'posthoc_2018_age_sex_residence_standard.csv'))
data.table::fwrite(t[state%in%c('taraba','abia','benue')],file.path(out,'posthoc_age_sex_residence_prevalence.csv'))
c<-period_change(t,2018,2024)
data.table::fwrite(c[state%in%c('taraba','abia','benue')],file.path(out,'posthoc_age_sex_residence_change.csv'))
print(t[state%in%c('taraba','abia','benue')]);print(c[state%in%c('taraba','abia','benue')])

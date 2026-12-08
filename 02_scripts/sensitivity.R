# Source after analysis.R. No Python or serialized Python objects are needed.
stat<-function(x)data.frame(n=length(x),pct_fast=100*mean(x>=15&x<=40),pct_vh=100*mean(x>40))
rows<-list();diagnostics<-list();local_values<-list()
for(sc in names(messages)){
 d<-messages[[sc]]%>%arrange(STRATUM_CODE,MMSI,TIME_UTC)
 d<-d%>%group_by(STRATUM_CODE,MMSI)%>%mutate(gap=as.numeric(difftime(TIME_UTC,lag(TIME_UTC),units='mins')))%>%ungroup()
 for(G in c(2,3,5,10))d[[paste0('pass',G)]]<-cumsum(is.na(d$gap)|d$gap>G)
 U<-list();daykeys<-c('STRATUM_CODE','MMSI','day')
 summ<-function(keys,fun)d%>%group_by(across(all_of(keys)))%>%summarise(v=fun(Speed_kmh),.groups='drop')
 U[['MMSI-day mean (baseline)']]<-summ(daykeys,mean);U[['MMSI-day median']]<-summ(daykeys,median);U[['MMSI-day maximum']]<-summ(daykeys,max)
 for(G in c(2,3,5,10))for(f in c('mean','median'))U[[paste0('Passage ',f,' (',G,'-min gap)')]]<-summ(c('STRATUM_CODE','MMSI',paste0('pass',G)),get(f))
 U[['Passage maximum (3-min gap)']]<-summ(c('STRATUM_CODE','MMSI','pass3'),max);U[['Individual messages (pings)']]<-d%>%transmute(STRATUM_CODE,v=Speed_kmh)
 ppday<-d%>%count(STRATUM_CODE,MMSI,day);pppass<-d%>%count(STRATUM_CODE,MMSI,pass3);npass<-d%>%group_by(STRATUM_CODE,MMSI,day)%>%summarise(n=n_distinct(pass3),.groups='drop')
 iv<-d%>%group_by(STRATUM_CODE,MMSI,day)%>%mutate(iv=as.numeric(difftime(TIME_UTC,lag(TIME_UTC),units='mins')))%>%ungroup()%>%filter(!is.na(iv))%>%pull(iv)
 catcode<-function(v)ifelse(v>40,2,ifelse(v>=15,1,0));b<-U[[1]]$v;m<-U[[2]]$v;mx<-U[[3]]$v
 diagnostics[[sc]]<-data.frame(scenario=sc,interval_median_min=median(iv),pct_interval_ge1min=100*mean(iv>=.95),pct_interval_le3min=100*mean(iv<=3),pings=nrow(d),mmsi_days=nrow(ppday),pings_per_mmsiday_median=median(ppday$n),pct_mmsiday_1ping=100*mean(ppday$n==1),pct_mmsiday_le3=100*mean(ppday$n<=3),passages=nrow(pppass),pings_per_passage_median=median(pppass$n),pct_mmsiday_multi_passage=100*mean(npass$n>1),pct_mmsiday_class_change_median=100*mean(catcode(b)!=catcode(m)),pct_mmsiday_class_change_max=100*mean(catcode(b)!=catcode(mx)))
 locs<-lapply(U,function(u)u%>%group_by(STRATUM_CODE)%>%summarise(n=n(),pct_fast=100*mean(v>=15&v<=40),pct_vh=100*mean(v>40),.groups='drop'))
 for(un in names(locs)){
  l<-locs[[un]];j<-left_join(l,iss,by='STRATUM_CODE');bas<-locs[[1]][match(l$STRATUM_CODE,locs[[1]]$STRATUM_CODE),]
  for(met in c('fast','very_high')){
   col<-if(met=='fast')'pct_fast'else'pct_vh';shift<-abs(l[[col]]-bas[[col]])
   rows[[length(rows)+1]]<-data.frame(scenario=sc,unit=un,metric=met,n_locations=nrow(j),n_units=sum(l$n),rho=safe_rho(j[[col]],j[[met]]),mae_pp=mean(abs(j[[col]]-j[[met]])),rho_vs_baseline=safe_rho(l[[col]],bas[[col]]),max_abs_shift_pp=max(shift),mean_abs_shift_pp=mean(shift))
  }
  local_values[[length(local_values)+1]]<-mutate(l,scenario=sc,unit=un)
 }
}
ag<-bind_rows(rows);di<-bind_rows(diagnostics);lv<-bind_rows(local_values)
for(obj in c('agreement','diagnostics','location_values')){
 d<-get(c(agreement='ag',diagnostics='di',location_values='lv')[obj]);ref<-read(paste0('04_documentation/reference_results/analysis/sensitivity_',obj,'.csv'))
 keys<-switch(obj,agreement=c('scenario','unit','metric'),diagnostics='scenario',location_values=c('STRATUM_CODE','scenario','unit'))
 j<-inner_join(d,ref,by=keys,suffix=c('_new','_ref'));stopifnot(nrow(j)==nrow(d),nrow(d)==nrow(ref))
 for(col in setdiff(names(d),keys))if(is.numeric(d[[col]]))stopifnot(num_equal(j[[paste0(col,'_new')]],j[[paste0(col,'_ref')]],1e-7))
 write(d,file.path(O,paste0('sensitivity_',obj,'.csv')))
}
cat('S3 sensitivity tables reproduced in R, including every numeric column\n')

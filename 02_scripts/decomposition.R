# Symmetric composition/within-class decomposition on the size-eligible subset.
zz<-Z%>%mutate(fast=100*(Speed_kmh>=15&Speed_kmh<=40),vh=100*(Speed_kmh>40));ir<-filter(zz,scenario=='ISS');rr<-list();K<-c('Small','Medium','Large')
for(sc in c('week','study')){
 a<-filter(zz,scenario==paste0('AIS (',sc,')'))
 for(loc in sort(unique(a$STRATUM_CODE))){
  g<-filter(a,STRATUM_CODE==loc);i<-filter(ir,STRATUM_CODE==loc);ar<-g$Area[1]
  wa<-as.numeric(table(factor(g$Size_cat,levels=K)))/nrow(g);wi<-as.numeric(table(factor(i$Size_cat,levels=K)))/nrow(i)
  for(m in c('fast','vh')){
   means<-function(d){v<-tapply(d[[m]],d$Size_cat,mean);as.numeric(v[K])}
   av<-means(g);pv<-means(i);miss<-is.na(av)&wi>0;ap<-means(filter(a,Area==ar));ip<-means(filter(ir,Area==ar));pool<-means(a)
   av[is.na(av)]<-ap[is.na(av)];av[is.na(av)]<-pool[is.na(av)];pv[is.na(pv)]<-ip[is.na(pv)]
   gap<-mean(g[[m]])-mean(i[[m]]);comp<-sum((wa-wi)*(av+pv)/2);within<-sum((av-pv)*(wa+wi)/2)
   stopifnot(abs(comp+within-gap)<1e-9)
   rr[[length(rr)+1]]<-data.frame(scale=sc,metric=m,loc=loc,area=ar,gap=gap,composition=comp,within=within,mae=abs(gap),reweighted=abs(sum(wi*av)-mean(i[[m]])),imputed=sum(miss))
  }
 }
}
d<-bind_rows(rr);ref<-read('04_documentation/reference_results/analysis/S1_5_decomposition_locations.csv');j<-inner_join(d,ref,by=c('scale','metric','loc','area'),suffix=c('_new','_ref'));stopifnot(nrow(j)==nrow(ref))
for(cn in c('gap','composition','within','mae','reweighted','imputed'))stopifnot(num_equal(j[[paste0(cn,'_new')]],j[[paste0(cn,'_ref')]]))
summary_ref<-read('04_documentation/reference_results/analysis/S1_5_decomposition_summary.csv');out<-list()
for(k in seq_len(nrow(summary_ref))){
 r<-summary_ref[k,];g<-filter(d,scale==r$scale,metric==r$metric);locorder<-filter(ref,scale==r$scale,metric==r$metric)$loc;g<-g[match(locorder,g$loc),]
 ix<-as.matrix(read.csv(gzfile(paste0('01_input_data/resampling/decomposition_',r$scale,'_',r$metric,'.csv.gz')),header=FALSE));v<-data.frame(scale=r$scale,metric=r$metric,n=nrow(g),imputed_locations=sum(g$imputed>0))
 for(cn in c('gap','composition','within','mae','reweighted')){
  z<-g[[cn]];b<-apply(ix,1,function(i)mean(z[i]));q<-quantile(b,c(.025,.975),names=FALSE);v[[cn]]<-mean(z);v[[paste0(cn,'_lo')]]<-q[1];v[[paste0(cn,'_hi')]]<-q[2]
 }
 for(cn in names(v)[vapply(v,is.numeric,logical(1))])stopifnot(num_equal(v[[cn]],r[[cn]],1e-7))
 out[[k]]<-v
}
write(d,file.path(O,'decomposition_locations.csv'));write(bind_rows(out),file.path(O,'decomposition_summary.csv'));cat('Size decomposition and all percentile intervals reproduced in R\n')

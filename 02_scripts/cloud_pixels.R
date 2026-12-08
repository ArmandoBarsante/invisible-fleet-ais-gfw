suppressPackageStartupMessages({library(terra);library(readr);library(dplyr)})
root<-'01_input_data/cloud';metrics<-read_csv(file.path(root,'local_cloud_metrics.csv'),show_col_types=FALSE);bv<-vect(file.path(root,'buffers.geojson'));out<-list();masks<-list();wcrops<-list()
classes<-list(cloud=c(8,9),cirrus=10,shadow=3,snow=11,obscured=c(3,8,9,10,11),uncertain=c(2,7),strict_unusable=c(2,3,7,8,9,10,11))
num_equal<-function(a,b)all((is.na(a)&is.na(b))|(!is.na(a)&!is.na(b)&abs(a-b)<1e-7))
for(i in seq_len(nrow(metrics))){
 r<-metrics[i,];loc<-r$STRATUM_CODE;scene<-r$scene_id;s<-rast(file.path(root,'chips',scene,paste0(loc,'_scl.tif')));a<-values(s,mat=FALSE);a[is.na(a)]<-0
 cachekey<-paste(loc,crs(s),paste(as.vector(ext(s)),collapse=','),paste(res(s),collapse=','),sep='|')
 if(is.null(masks[[cachekey]])){
  v<-project(bv[bv$STRATUM==loc,],crs(s));mr<-rasterize(v,s,field=1,background=0,touches=FALSE);masks[[cachekey]]<-values(mr,mat=FALSE)==1
  w<-rast(file.path(root,'water',paste0(loc,'_worldcover2021.tif')));w<-project(w,s,method='near');w<-values(w,mat=FALSE);w[is.na(w)]<-0;wcrops[[cachekey]]<-w
 }
 mask<-masks[[cachekey]];wc<-wcrops[[cachekey]];z<-list(scene_id=scene,STRATUM_CODE=loc)
 for(nm in c('buffer','water')){
  m<-if(nm=='buffer')mask else mask&wc==80;total<-sum(m);valid<-m&!a%in%c(0,1);n<-sum(valid)
  z[[paste0(nm,'_pixels')]]<-total;z[[paste0(nm,'_valid_pixels')]]<-n;z[[paste0(nm,'_valid_pct')]]<-if(total)100*n/total else NA_real_
  for(cn in names(classes))z[[paste0(nm,'_',cn,'_pct')]]<-if(n)100*sum(valid&a%in%classes[[cn]])/n else NA_real_
  for(cl in 0:11)z[[paste0(nm,'_scl',cl)]]<-sum(m&a==cl)
 }
 z$worldcover_valid_pct_in_buffer<-100*sum(mask&wc>0)/sum(mask);z<-as.data.frame(z)
 for(cn in names(z)[-(1:2)])if(!num_equal(z[[cn]],r[[cn]]))stop('Pixel discrepancy: ',scene,' ',loc,' ',cn,': ',z[[cn]],' vs ',r[[cn]])
 out[[i]]<-z;if(i%%500==0)cat(i,'scene-buffer crops matched\n')
}
dir.create('03_outputs_figures_tables/cloud',showWarnings=FALSE);write_csv(bind_rows(out),'03_outputs_figures_tables/cloud/local_cloud_metrics_R.csv');cat('All ',length(out),' scene-buffer pixel summaries match the original values\n',sep='')

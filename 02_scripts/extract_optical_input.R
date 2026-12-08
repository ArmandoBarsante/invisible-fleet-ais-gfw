# Optional upstream step. Usage from package root:
# Rscript 02_scripts/extract_optical_input.R /path/to/ais_raw_paths.csv
# CSV columns: area,path (regional Marine Cadastre files; not bundled).
suppressPackageStartupMessages({library(data.table);library(sf);library(lubridate)})
args<-commandArgs(trailingOnly=TRUE);stopifnot(length(args)==1);paths<-fread(args[1]);b<-st_read('01_input_data/cloud/buffers.geojson',quiet=TRUE);names(b)[names(b)=='STRATUM']<-'STRATUM_CODE';b<-st_transform(b,4326)
o<-fread('01_input_data/optical/optical_pairing_reconciled.csv');o[,tt:=as.numeric(ymd_hms(image_timestamp,tz='UTC'))];parts<-list()
for(i in seq_len(nrow(paths))){
 area<-paths$area[i];cat('Reading',area,'\n');flush.console();x<-fread(paths$path[i],select=c('MMSI','BaseDateTime','LAT','LON'));bb<-st_bbox(b[b$Area==area,]);x<-x[is.finite(LAT)&is.finite(LON)&LAT>=bb['ymin']&LAT<=bb['ymax']&LON>=bb['xmin']&LON<=bb['xmax']&!is.na(MMSI)]
 x[,t:=as.numeric(ymd_hms(as.character(BaseDateTime),tz='UTC',truncated=3))];stopifnot(!anyNA(x$t));tm<-unique(o[Area==area,tt]);keep<-rep(FALSE,nrow(x));for(t0 in tm)keep<-keep|(abs(x$t-t0)<=900);x<-x[keep]
 h<-st_join(st_as_sf(x,coords=c('LON','LAT'),crs=4326,remove=FALSE),b[b$Area==area,],join=st_within,left=FALSE);h<-as.data.table(st_drop_geometry(h));if("LAT.x"%in%names(h))setnames(h,c("LAT.x","LON.x"),c("LAT","LON"));parts[[area]]<-h[,.(Area,STRATUM_CODE,MMSI,LAT,LON,t)]
}
fwrite(rbindlist(parts),'01_input_data/optical/AIS_all_speed_scene_window_messages.csv');cat('Saved all-speed AIS messages in optical windows\n')

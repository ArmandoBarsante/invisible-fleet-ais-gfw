suppressPackageStartupMessages({library(readr);library(dplyr)})
opt<-read_csv('01_input_data/optical/optical_pairing_reconciled.csv',show_col_types=FALSE);all<-read_csv('01_input_data/optical/AIS_all_speed_scene_window_messages.csv',show_col_types=FALSE);all$TIME_UTC<-as.POSIXct(all$t,origin='1970-01-01',tz='UTC');all$MMSI<-as.character(all$MMSI);byloc<-split(all,all$STRATUM_CODE);counts<-matrix(0,nrow(opt),4,dimnames=list(NULL,c('ais_30','ais_60','ais_300','ais_900')))
for(i in seq_len(nrow(opt))){g<-byloc[[opt$STRATUM_CODE[i]]];t<-as.numeric(as.POSIXct(opt$image_timestamp[i],tz='UTC'));dt<-abs(as.numeric(g$TIME_UTC)-t)
 for(j in 1:4)counts[i,j]<-n_distinct(g$MMSI[dt<=c(30,60,300,900)[j]])}
bad<-which(counts!=as.matrix(opt[colnames(counts)]),arr.ind=TRUE)
if(nrow(bad)){write_csv(data.frame(row=bad[,1],window=colnames(counts)[bad[,2]],recomputed=counts[bad],saved=as.matrix(opt[colnames(counts)])[bad]),'03_outputs_figures_tables/optical_pairing_discrepancies.csv');stop('Optical counts differ; see 03_outputs_figures_tables/optical_pairing_discrepancies.csv')}
write_csv(cbind(opt[c('Area','STRATUM_CODE','scenario','scene_id')],as.data.frame(counts)),'03_outputs_figures_tables/optical_pairing_rebuilt_R.csv');cat(nrow(opt)*4,'AIS optical-window counts reproduced in R\n')

# Source after analysis.R; validate supplementary counts from their analytical units.
act<-read('04_documentation/reference_results/analysis/S1_3_activity.csv');ar<-list()
for(k in seq_len(nrow(act))){r<-act[k,];if(!r$scale%in%names(messages))next;d<-filter(messages[[r$scale]],Area==r$area,STRATUM_CODE==r$loc);u<-filter(units[[r$scale]],Area==r$area,STRATUM_CODE==r$loc)
 e<-filter(E,Area==r$area);days<-as.Date(character())
 if(r$scale=='study')days<-seq(as.Date(min(e$start),tz='UTC'),as.Date(max(e$end),tz='UTC'),by='day') else {
  e<-filter(e,STRATUM_CODE==r$loc);delta<-if(r$scale=='week')3.5*86400 else 0
  for(i in seq_len(nrow(e)))days<-union(days,seq(as.Date(e$start[i]-delta,tz='UTC'),as.Date(e$end[i]+delta,tz='UTC'),by='day'))
 }
 stopifnot(length(days)==r$days,n_distinct(d$day)==r$positive,nrow(u)==r$mmsi,nrow(d)==r$pings)
 ar[[k]]<-data.frame(scale=r$scale,area=r$area,loc=r$loc,days=length(days),positive=n_distinct(d$day),mmsi=nrow(u),pings=nrow(d))
}
write(bind_rows(ar),file.path(O,'S1_6_activity.csv'))
sr<-read('04_documentation/reference_results/analysis/S2_4_screen_check.csv');out<-list()
for(k in seq_len(nrow(sr))){r<-sr[k,];g<-filter(opt,scenario==r$scale);flags<-c('Local 0%'='local0','Local ≤10% (primary)'='local10','Local ≤20%'='local20','Local ≤10% + presence'='local10','Local ≤10% + all scores'='local10');if(r$screen=='No cloud screen')keep<-rep(TRUE,nrow(g))else {stopifnot(r$screen%in%names(flags));keep<-g[[flags[r$screen]]]};col<-if(grepl('presence',r$screen))'presence_qc'else if(grepl('all scores',r$screen))'all_qc'else'recount'
 g<-g[keep,];x<-g[[col]]>0;y<-g$ais_30>0;got<-c(nrow(g),sum(g[[col]]),sum(x),sum(y),sum(x&y));expected<-unlist(r[c('N','detections','positive','ais_positive','both')]);stopifnot(all(got==expected));out[[k]]<-cbind(r[c('scale','screen')],as.data.frame(as.list(setNames(got,c('N','detections','positive','ais_positive','both')))))}
stopifnot(nrow(bind_rows(out))==nrow(sr));write(bind_rows(out),file.path(O,'S2_1_cloud_screen_sensitivity.csv'));cat('Activity-day denominators and cloud-screen counts reproduced\n')

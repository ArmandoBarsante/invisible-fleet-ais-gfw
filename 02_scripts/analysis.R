suppressPackageStartupMessages({library(readr);library(readxl);library(dplyr);library(tidyr);library(jsonlite)})
read <- function(p) read_csv(p,show_col_types=FALSE,guess_max=100000)
write <- function(d,p) write_csv(d,p,na='')
checks<-list()
check<-function(name,ok,detail=''){checks[[length(checks)+1]]<<-data.frame(check=name,passed=isTRUE(ok),detail=as.character(detail));if(!isTRUE(ok))stop(name,': ',detail)}
num_equal<-function(a,b,tol=1e-8) length(a)==length(b)&&all((is.na(a)&is.na(b))|(!is.na(a)&!is.na(b)&abs(a-b)<tol))
utc<-function(x) as.POSIXct(x,tz='UTC',format='%Y-%m-%d %H:%M:%OS')
O<-'03_outputs_figures_tables/analysis';dir.create(O,recursive=TRUE,showWarnings=FALSE)
E<-read('01_input_data/ais/effort_ledger.csv');E$start<-as.POSIXct(E$start,tz='UTC');E$end<-as.POSIXct(E$end,tz='UTC')
S<-read('01_input_data/fig3/survey_inputs_244.csv');Iref<-read('01_input_data/iss/ISS_speed_5014_records.csv')
# Reconstruct the ISS speed/size tables from the three source workbooks.
all_iss<-list();all_effort<-list()
for(i in 1:3){
 area<-c('Destin','St. Petersburg','Sarasota')[i];f<-c('Destin','Sr_Pete','Sarasota')[i];tz<-c('America/Chicago','America/New_York','America/New_York')[i]
 path<-paste0('01_input_data/iss_workbooks/',f,'_CLEANED.xlsx');d<-read_excel(path,sheet='MERGED_1000FT&unknown');e<-read_excel(path,sheet='EFFORT_LONG')
 check(paste(area,'source effort'),setequal(e$INDEX_ID,E$INDEX_ID[E$Area==area]))
 ix<-match(d$INDEX_ID,e$INDEX_ID);eligible<-!is.na(ix)
 check(paste(area,'linked observation times inside corrected effort'),all(d$Timestamp[eligible]>=e$TS_START[ix[eligible]] & d$Timestamp[eligible]<=e$TS_END[ix[eligible]]))
 local_utc<-function(v)as.POSIXct(format(v,'%Y-%m-%d %H:%M:%S',tz='UTC'),tz=tz)
 ee<-E[E$Area==area,];ei<-match(e$INDEX_ID,ee$INDEX_ID)
 check(paste(area,'workbook and ledger times agree'),num_equal(as.numeric(local_utc(e$TS_START)),as.numeric(ee$start[ei]))&&num_equal(as.numeric(local_utc(e$TS_END)),as.numeric(ee$end[ei])))

 d$Area<-area;d$source_record_key<-paste0(f,'_CLEANED.xlsx:MERGED_1000FT&unknown:',seq_len(nrow(d))+1)
 d$Speed_kmh<-as.numeric(d$SPEED);d$Size_cat<-d$VESSEL_SIZE;d$valid_effort<-d$INDEX_ID%in%e$INDEX_ID;d$STRATUM_CODE<-e$STRATUM_CODE[match(d$INDEX_ID,e$INDEX_ID)]
 expected<-ifelse(d$SPEED_mph==4,6,d$SPEED_mph*1.60934);check(paste(area,'speed units'),num_equal(d$Speed_kmh,expected))
 all_iss[[i]]<-d%>%select(Area,INDEX_ID,STRATUM_CODE,source_record_key,Speed_kmh,Size_cat,valid_effort)
 e$Area<-area;all_effort[[i]]<-e%>%select(Area,INDEX_ID)
}
raw_iss<-bind_rows(all_iss);I<-filter(raw_iss,valid_effort);Isize<-filter(I,Size_cat%in%c('Small','Medium','Large'))
check('ISS counts 5046 / 5014 / 4973',nrow(raw_iss)==5046&&nrow(I)==5014&&nrow(Isize)==4973)
check('ISS source rows and speeds match',identical(I$source_record_key,Iref$source_record_key)&&num_equal(I$Speed_kmh,Iref$Speed_kmh))
check('244 surveys includes SR-RB_9',nrow(E)==244&&n_distinct(E$INDEX_ID)==244&&'SR-RB_9'%in%E$INDEX_ID)
check('10 zero-ISS surveys retained',nrow(S)==244&&sum(S$Vi==0)==10)
write(I,file.path(O,'ISS_speed.csv'));write(Isize,file.path(O,'ISS_size_speed.csv'));write(raw_iss,file.path(O,'ISS_all_source_rows.csv'))
units<-list();messages<-list();sizes<-list(ISS=mutate(Isize,scenario='ISS'))
for(sc in c('exact','week','study')){
 parts<-list()
 for(area in c('Destin','St. Petersburg','Sarasota')){
  d<-read(paste0('01_input_data/ais/',area,'_joined_details.csv'));d$MMSI<-as.character(d$MMSI);d$TIME_UTC<-as.POSIXct(d$TIME_UTC,tz='UTC');d$Area<-area;d$day<-format(d$TIME_UTC,'%Y-%m-%d',tz='UTC');e<-filter(E,Area==area)
  if(sc=='study')keep<-d$TIME_UTC>=min(e$start)&d$TIME_UTC<=max(e$end) else {
   keep<-rep(FALSE,nrow(d));delta<-if(sc=='exact')0 else 3.5*86400
   for(j in seq_len(nrow(e)))keep<-keep|(d$STRATUM_CODE==e$STRATUM_CODE[j]&d$TIME_UTC>=e$start[j]-delta&d$TIME_UTC<=e$end[j]+delta)
  }
  parts[[area]]<-d[keep,]
 }
 d<-bind_rows(parts)%>%distinct(MMSI,TIME_UTC,LAT,LON,sog_kn,Length,.keep_all=TRUE)
 u<-d%>%group_by(Area,STRATUM_CODE,MMSI,day)%>%summarise(Speed_kmh=mean(Speed_kmh),Length=if(all(is.na(Length)))NA_real_ else first(Length[!is.na(Length)]),.groups='drop')%>%arrange(Area,STRATUM_CODE,MMSI,day)
 expected_m<-c(exact=99,week=9854,study=74459)[sc];expected_u<-c(exact=53,week=3390,study=26255)[sc]
 check(paste(sc,'messages and MMSI-day-location units'),nrow(d)==expected_m&&nrow(u)==expected_u,paste(nrow(d),nrow(u)))
 ref<-read(paste0('01_input_data/ais/AIS_units_',sc,'.csv'));ref$MMSI<-as.character(ref$MMSI);ref$day<-as.character(ref$day)
 j<-inner_join(u,ref,by=c('Area','STRATUM_CODE','MMSI','day'),suffix=c('_new','_ref'))
 check(paste(sc,'saved unit values'),nrow(j)==nrow(u)&&num_equal(j$Speed_kmh_new,j$Speed_kmh_ref)&&num_equal(j$Length_new,j$Length_ref))
 units[[sc]]<-u;messages[[sc]]<-d
 sizes[[sc]]<-u%>%filter(Length>0)%>%mutate(Size_cat=case_when(Length<8~'Small',Length<=16~'Medium',TRUE~'Large'),scenario=paste0('AIS (',sc,')'))
 write(d,file.path(O,paste0('messages_',sc,'.csv')));write(u,file.path(O,paste0('AIS_units_',sc,'.csv')))
}
Z<-bind_rows(sizes);write(Z,file.path(O,'size_speed_records.csv'))
cls<-function(d)d%>%group_by(STRATUM_CODE)%>%summarise(n=n(),fast=100*mean(Speed_kmh>=15&Speed_kmh<=40),very_high=100*mean(Speed_kmh>40),.groups='drop')
iss<-cls(I);common<-Reduce(intersect,lapply(units,function(d)unique(d$STRATUM_CODE)));check('14 common AIS locations',length(common)==14)
ref<-read('04_documentation/reference_results/analysis/S1_4_speed_bootstrap.csv');speedstats<-list()
safe_rho<-function(x,y)if(length(unique(x))<2||length(unique(y))<2)NA_real_ else cor(x,y,method='spearman')
boot<-function(x,y,ix){
 br<-apply(ix,1,function(i)safe_rho(x[i],y[i]));bm<-apply(ix,1,function(i)mean(abs(x[i]-y[i])));bq<-if(all(is.na(br)))c(NA_real_,NA_real_)else quantile(br,c(.025,.975),na.rm=TRUE,names=FALSE)
 c(rho=safe_rho(x,y),mae=mean(abs(x-y)),rho_lo=bq[1],rho_hi=bq[2],mae_lo=quantile(bm,.025,names=FALSE),mae_hi=quantile(bm,.975,names=FALSE),rho_valid_reps=sum(is.finite(br)))
}
for(k in seq_len(nrow(ref))){
 r<-ref[k,];if(r$layer!='AIS')next
 sc<-c('exact-match'='exact','week-centered'='week','whole-study'='study')[r$scale];m<-if(r$metric=='fast')'fast'else 'very_high';a<-cls(units[[sc]])
 j<-inner_join(iss,a,by='STRATUM_CODE',suffix=c('_iss','_ais'));if(r$sample=='common')j<-filter(j,STRATUM_CODE%in%common)
 locs<-strsplit(r$locations,';',fixed=TRUE)[[1]];j<-j[match(locs,j$STRATUM_CODE),]
 idx<-as.matrix(read.csv(gzfile(paste0('01_input_data/resampling/speed_',if(m=='fast')'fast'else'vh','_',sc,'_',r$sample,'.csv.gz')),header=FALSE))
 b<-boot(j[[paste0(m,'_iss')]],j[[paste0(m,'_ais')]],idx)
 check(paste('Speed bootstrap',sc,m,r$sample),num_equal(b[c('rho','mae','rho_lo','rho_hi','mae_lo','mae_hi')],unlist(r[c('rho','mae_pp','rho_lo','rho_hi','mae_lo','mae_hi')]),1e-7))
 speedstats[[k]]<-cbind(data.frame(scale=sc,metric=m,sample=r$sample,n_locations=nrow(j)),as.data.frame(as.list(b)))
}
write(bind_rows(speedstats),file.path(O,'speed_bootstrap.csv'))
# Check the 80 map cells and build the scatter plot's current source table.
mp<-read('01_input_data/maps/map_values_all_80_combinations.csv');srcs<-c(list(ISS=I),setNames(units,paste0('AIS (',names(units),')')))
for(k in seq_len(nrow(mp))){r<-mp[k,];g<-filter(srcs[[r$scale]],STRATUM_CODE==r$stratum_code);n<-nrow(g)
 check(paste('Map',r$location_id,r$scale),(n==r$n||(n==0&&is.na(r$n)))&&(n==0||(num_equal(100*mean(g$Speed_kmh>=15&g$Speed_kmh<=40),r$fast)&&num_equal(100*mean(g$Speed_kmh>40),r$very_high))))}
meta<-mp%>%distinct(area,stratum_code,location_name,location_id)%>%rename(Area=area,STRATUM_CODE=stratum_code,Location=location_name,Label=location_id)
combined<-bind_rows(lapply(names(srcs),function(src){d<-cls(srcs[[src]]);d$Source<-c(ISS='SS_obs','AIS (exact)'='AIS_exactMatch_MMSIperDay','AIS (week)'='AIS_weekCentered_MMSIperDay','AIS (study)'='AIS_wholeStudy_MMSIperDay')[src];left_join(d,meta,by='STRATUM_CODE')}))%>%rename(pct_15_40=fast,pct_gt_40=very_high)
f<-'03_outputs_figures_tables/fig6_input/Speeds/No_size_just_location';dir.create(f,recursive=TRUE,showWarnings=FALSE);write(combined,file.path(f,'SpeedRegimes_summary_byArea_STRATUM_CODE.csv'))
# Recreate size proportions from eligible records and reproduce the fixed bootstrap draws.
size<-Z%>%count(Area,STRATUM_CODE,scenario,Size_cat,name='n')%>%complete(nesting(Area,STRATUM_CODE,scenario),Size_cat=c('Small','Medium','Large'),fill=list(n=0))%>%group_by(Area,STRATUM_CODE,scenario)%>%mutate(n_total=sum(n),pct=100*n/n_total)%>%ungroup()
size_ref<-read('01_input_data/size/SizeComp_summary_corrected.csv')
for(k in seq_len(nrow(size_ref))){r<-size_ref[k,];g<-filter(size,STRATUM_CODE==r$STRATUM_CODE,scenario==r$scenario);check(paste('Size bar',r$STRATUM_CODE,r$scenario),sum(g$n)==r$n_total&&all(g$n==unlist(r[paste0('n_',tolower(g$Size_cat))])))}
write(size,file.path(O,'size_composition.csv'));bref<-read('04_documentation/reference_results/analysis/S1_4_size_bootstrap.csv');bst<-list()
for(k in seq_len(nrow(bref))){r<-bref[k,];g<-filter(size,scenario==paste0('AIS (',r$scale,')'),Size_cat==r$metric);if(r$sample=='common')g<-filter(g,STRATUM_CODE%in%common);g<-arrange(g,STRATUM_CODE)
 ir<-filter(size,scenario=='ISS',Size_cat==r$metric);x<-ir$pct[match(g$STRATUM_CODE,ir$STRATUM_CODE)];idx<-as.matrix(read.csv(gzfile(paste0('01_input_data/resampling/size_',r$scale,'_',r$sample,'.csv.gz')),header=FALSE));b<-boot(x,g$pct,idx)
 check(paste('Size bootstrap',r$scale,r$sample,r$metric),num_equal(b[c('rho','mae','rho_lo','rho_hi','mae_lo','mae_hi')],unlist(r[c('rho','mae','rho_lo','rho_hi','mae_lo','mae_hi')]),1e-7));bst[[k]]<-cbind(data.frame(scale=r$scale,sample=r$sample,metric=r$metric),as.data.frame(as.list(b)))}
write(bind_rows(bst),file.path(O,'size_bootstrap.csv'))
# Optical counts from the reconciled local-cloud and AIS pairing ledger.
opt<-read('01_input_data/optical/optical_pairing_reconciled.csv');pair<-read('04_documentation/reference_results/analysis/S2_2_pairing.csv')
for(k in seq_len(nrow(pair))){r<-pair[k,];g<-filter(opt,scenario==r$scale,local10);x<-g$recount>0;y<-g[[paste0('ais_',r$seconds)]]>0
 got<-c(nrow(g),sum(x),sum(y),sum(x&y),sum(x&!y),sum(!x&y),sum(!x&!y));want<-unlist(r[c('N','gfw_positive','ais_positive','both','gfw_only','ais_only','neither')]);check(paste('Optical',r$scale,r$seconds),all(got==want))}
write(bind_rows(checks),'03_outputs_figures_tables/verification.csv');write_json(list(all_passed=TRUE,n_checks=length(checks),scope='ISS source workbooks; AIS temporal selections from preassigned messages; speed/size bootstrap with archived draws; maps and optical paired counts.'),'03_outputs_figures_tables/verification.json',pretty=TRUE,auto_unbox=TRUE)
cat(length(checks),'checks passed\n')

suppressPackageStartupMessages({library(readr);library(dplyr);library(jsonlite)})
L<-'01_input_data/blinded_review';key<-read_csv(file.path(L,'presentation_key.csv'),show_col_types=FALSE);cases<-read_csv(file.path(L,'sample_key.csv'),show_col_types=FALSE)
labels<-bind_rows(lapply(1:2,function(i)fromJSON(file.path(L,paste0('reviewer_',i,'.json')))$labels));labels<-left_join(labels,key,by='presentation_id');originals<-filter(labels,!`repeat`)
stopifnot(!any(duplicated(originals[c('case_id','reviewer')])));records<-list()
for(i in seq_len(nrow(cases))){r<-cases[i,];v<-filter(originals,case_id==r$case_id);ok<-nrow(v)>=2&&all(v$decision%in%c('usable','unusable'))&&all(v$confidence!='low')&&n_distinct(v$decision)==1
 records[[i]]<-data.frame(case_id=r$case_id,phase=r$fold,role=r$sample_role,group=r$acquisition_group,resolved=ok,weight=r$design_weight,truth=if(ok)v$decision[1]=='usable'else NA,coverage_ok=(!is.na(r$water_valid_pct)&&r$water_valid_pct>=99)&&r$worldcover_valid_pct_in_buffer>=99,obscured=ifelse(is.na(r$water_obscured_pct),100,r$water_obscured_pct),strict_unusable=ifelse(is.na(r$water_strict_unusable_pct),100,r$water_strict_unusable_pct))}
d<-bind_rows(records);out<-list()
rate<-function(g,th,m){w<-g$weight;y<-g$truth;p<-g$coverage_ok&g[[m]]<=th;div<-function(a,b)if(b>0)a/b else NA_real_;c(bad_share_among_retained=div(sum(w[p&!y]),sum(w[p])),unobservable_retained_rate=div(sum(w[p&!y]),sum(w[!y])),usable_excluded_rate=div(sum(w[!p&y]),sum(w[y])),weighted_retention=div(sum(w[p]),sum(w)))}
for(ph in c('calibration','holdout')){
 g<-filter(d,phase==ph,resolved,role=='probability');reference<-fromJSON(file.path(L,paste0(ph,'_results.json')),simplifyVector=FALSE);stopifnot(nrow(g)==reference$resolved_probability_cases)
 gn<-unique(g$group);ix<-as.matrix(read.csv(gzfile(paste0('01_input_data/resampling/cloud_',ph,'.csv.gz')),header=FALSE));stopifnot(ncol(ix)==length(gn));groups<-lapply(gn,function(n)filter(g,group==n))
 for(r in reference$comparisons){th<-r$threshold_pct;m<-r$metric;point<-rate(g,th,m);b<-t(apply(ix,1,function(ids)rate(bind_rows(groups[ids]),th,m)))
  for(nm in names(point)){
   expected<-r$estimates[[nm]];stopifnot((is.null(expected)&&is.na(point[nm]))||(!is.null(expected)&&abs(point[nm]-expected)<1e-8))
   v<-b[,nm];v<-v[is.finite(v)];q<-if(length(v))quantile(v,c(.025,.975),names=FALSE)else c(NA,NA);saved<-unlist(r$bootstrap[[nm]]$percentile95);if(length(saved))stopifnot(all(abs(q-saved)<1e-7))
   out[[length(out)+1]]<-data.frame(phase=ph,threshold=th,metric=m,statistic=nm,estimate=point[nm],lower=q[1],upper=q[2],valid_replicates=length(v))
  }
 }
}
dir.create('03_outputs_figures_tables/blinded_review',showWarnings=FALSE);write_csv(d,'03_outputs_figures_tables/blinded_review/consensus.csv');write_csv(bind_rows(out),'03_outputs_figures_tables/blinded_review/estimates.csv');cat('Blinded consensus, weighted estimates and bootstrap intervals reproduced in R\n')

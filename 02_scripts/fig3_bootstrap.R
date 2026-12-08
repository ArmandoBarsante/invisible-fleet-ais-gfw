library(readr);library(dplyr)
root<-'01_input_data/fig3';d<-read_csv(file.path(root,'survey_inputs_244.csv'),show_col_types=FALSE)
stopifnot(nrow(d)==244,n_distinct(d$INDEX_ID)==244,sum(d$Vi==0)==10)
B<-5000L;set.seed(1);res<-list();draws<-list()
for(a in c('Destin','St. Petersburg','Sarasota')){
 x<-d |> filter(Area==a);g<-x |> group_by(STRATUM_CODE) |> summarise(Vi=sum(Vi),Mi=sum(Mi),Pi=sum(Pi),n_surveys=n(),.groups='drop') |> arrange(STRATUM_CODE)
 # A sampled cluster retains every survey and its paired ISS/AIS counts.
 z<-replicate(B,{i<-sample.int(nrow(g),nrow(g),TRUE);c(R_unique=100*sum(g$Mi[i])/sum(g$Vi[i]),R_pings=100*sum(g$Pi[i])/sum(g$Vi[i]))})
 stopifnot(all(is.finite(z)))
 for(m in c('R_unique','R_pings')){v<-if(m=='R_unique') 'Mi' else 'Pi';qs<-quantile(z[m,],c(.025,.975),type=7,names=FALSE);res[[length(res)+1]]<-data.frame(Area=a,n_events=nrow(x),n_locations=nrow(g),metric=m,per100=100*sum(x[[v]])/sum(x$Vi),lo_95_per100=qs[1],hi_95_per100=qs[2],B=B)}
 draws[[a]]<-as.data.frame(t(z)) |> mutate(Area=a,replicate=seq_len(B))
}
r<-bind_rows(res);write_csv(r,'03_outputs_figures_tables/fig3/AIS_representation_summary_bootstrap.csv');write_csv(bind_rows(draws),'03_outputs_figures_tables/fig3/bootstrap_replicates.csv');print(r)
file.copy(file.path(root,'AIS_representation_location_level_summary.csv'),'03_outputs_figures_tables/fig3',overwrite=TRUE)

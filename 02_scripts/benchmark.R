# macOS reproducible component benchmark; run from package root after run.R.
stopifnot(Sys.info()[['sysname']]=='Darwin')
dir.create('03_outputs_figures_tables/benchmark',recursive=TRUE,showWarnings=FALSE)
rows<-list()
for(stage in c('temporal','bootstrap','cloud'))for(i in 1:3){
 stem<-paste0('03_outputs_figures_tables/benchmark/',stage,'_',i)
 status<-system2('/usr/bin/time',c('-l',shQuote(file.path(R.home('bin'),'Rscript')),shQuote('02_scripts/benchmark_component.R'),stage),stdout=paste0(stem,'.log'),stderr=paste0(stem,'.time'))
 stopifnot(status==0)
 x<-readLines(paste0(stem,'.time'));tim<-grep('real.*user.*sys',x,value=TRUE);rss<-grep('maximum resident set size',x,value=TRUE)
 rows[[length(rows)+1]]<-data.frame(component=stage,run=i,seconds=as.numeric(strsplit(trimws(tim),' +')[[1]][1]),peak_MiB=as.numeric(strsplit(trimws(rss),' +')[[1]][1])/2^20)
 cat(stage,i,'completed\n');flush.console()
}
r<-do.call(rbind,rows);write.csv(r,'03_outputs_figures_tables/benchmark/runs.csv',row.names=FALSE)
s<-do.call(rbind,lapply(split(r,r$component),function(d)data.frame(component=d$component[1],median_s=median(d$seconds),min_s=min(d$seconds),max_s=max(d$seconds),peak_MiB=max(d$peak_MiB))))
write.csv(s,'03_outputs_figures_tables/benchmark/summary.csv',row.names=FALSE)
writeLines(c(capture.output(Sys.info()),capture.output(sessionInfo()),paste('Working directory:',getwd()),'Three serial process runs. OS caches uncontrolled. Startup, loading, checks and writing included. No downloads.'),'03_outputs_figures_tables/benchmark/environment.txt')
print(s)

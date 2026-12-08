a<-commandArgs(trailingOnly=FALSE);script<-sub('^--file=','',a[grepl('^--file=',a)]);if(length(script))setwd(dirname(normalizePath(script)))
args<-commandArgs(trailingOnly=TRUE)
required<-c('readr','readxl','dplyr','tidyr','jsonlite')
if('--figures'%in%args)required<-c(required,'ggplot2','ggrepel','cowplot','terra','patchwork','ragg','scales','stringr','tibble','xml2','magick')
missing<-required[!vapply(required,requireNamespace,logical(1),quietly=TRUE)]
if(length(missing))stop('Install required R packages: ',paste(missing,collapse=', '))
dir.create('03_outputs_figures_tables',showWarnings=FALSE)
source('02_scripts/analysis.R')
source('02_scripts/decomposition.R')
source('02_scripts/supplementary_tables.R')
if('--cloud'%in%args)run_cloud<-TRUE else run_cloud<-FALSE
run<-function(script,args=character(),label=basename(script)){
 log<-file.path('03_outputs_figures_tables',paste0(label,'.log'));status<-system2(file.path(R.home('bin'),'Rscript'),c(shQuote(script),shQuote(args)),stdout=log,stderr=log)
 if(status!=0)stop(label,' failed; see ',log)
 cat(label,'PASS\n')
}
run('02_scripts/optical_from_messages.R')
for(n in c('fig3','fig4_fig5','fig6','fig7_fig8','fig9_fig10','fig11'))dir.create(file.path('03_outputs_figures_tables',n),showWarnings=FALSE)
run('02_scripts/fig3_bootstrap.R')
x<-readr::read_csv('03_outputs_figures_tables/fig3/AIS_representation_summary_bootstrap.csv',show_col_types=FALSE);y<-readr::read_csv('04_documentation/reference_results/fig3/AIS_representation_summary_bootstrap.csv',show_col_types=FALSE)
stopifnot(isTRUE(all.equal(as.data.frame(x),as.data.frame(y),tolerance=1e-12)))
if('--sensitivity'%in%args)source('02_scripts/sensitivity.R')
if('--figures'%in%args){
 run('02_scripts/s1_effort_figures.R');run('02_scripts/fig2.R');run('02_scripts/figS3.R');run('02_scripts/fig3_plot.R');run('02_scripts/fig4_fig5.R');run('02_scripts/fig6.R',c('03_outputs_figures_tables/fig6_input','03_outputs_figures_tables/fig6'));run('02_scripts/fig7_fig8.R');run('02_scripts/fig9.R');run('02_scripts/fig10.R');run('02_scripts/fig11.R',c('01_input_data/size/Fig11_records_corrected.csv','03_outputs_figures_tables/fig11'))
}
if(run_cloud){run('02_scripts/cloud_pixels.R');run('02_scripts/blinded_review.R')}
writeLines(capture.output(sessionInfo()),'03_outputs_figures_tables/R_session.txt');cat('Completed in R; inputs and reference results were not overwritten.\n')

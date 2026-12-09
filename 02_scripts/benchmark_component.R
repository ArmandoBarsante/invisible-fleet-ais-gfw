# Standalone timing boundary: R startup, libraries, input, computation, validation and output.
a<-commandArgs(TRUE);stopifnot(length(a)==1);stage<-a[1]
if(stage=='cloud'){source('02_scripts/cloud_pixels.R');quit(status=0)}
suppressPackageStartupMessages({library(readr);library(readxl);library(dplyr);library(tidyr);library(jsonlite)})
read<-function(p)read_csv(p,show_col_types=FALSE,guess_max=100000)
write<-function(d,p)write_csv(d,p,na='')
checks<-list();check<-function(name,ok,detail=''){if(!isTRUE(ok))stop(name,': ',detail)}
num_equal<-function(a,b,tol=1e-8)length(a)==length(b)&&all((is.na(a)&is.na(b))|(!is.na(a)&!is.na(b)&abs(a-b)<tol))
O<-'03_outputs_figures_tables/benchmark';dir.create(O,showWarnings=FALSE,recursive=TRUE)
# Reuse the exact analytical statements rather than a faster surrogate implementation.
code<-readLines('02_scripts/analysis.R')
between<-function(first,last){
 i<-which(startsWith(code,first));j<-which(startsWith(code,last))
 stopifnot(length(i)==1L,length(j)==1L,i<j)
 parse(text=code[i:(j-1L)])
}
if(stage=='temporal'){
 E<-read('01_input_data/ais/effort_ledger.csv');E$start<-as.POSIXct(E$start,tz='UTC');E$end<-as.POSIXct(E$end,tz='UTC')
 units<-list();messages<-list();sizes<-list()
 eval(between('for(sc in c(', 'Z<-bind_rows(sizes)'))
}else if(stage=='bootstrap'){
 I<-read('03_outputs_figures_tables/analysis/ISS_speed.csv');units<-setNames(lapply(c('exact','week','study'),function(sc)read(paste0('01_input_data/ais/AIS_units_',sc,'.csv'))),c('exact','week','study'))
 eval(between('cls<-function', '# Check the 80 map cells'))
}else stop('Unknown component')
cat(stage,'validated\n')

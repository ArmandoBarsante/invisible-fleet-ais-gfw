suppressPackageStartupMessages({library(readr);library(dplyr);library(tidyr);library(ggplot2);library(patchwork);library(ragg)})
e<-read_csv('01_input_data/fig3/survey_inputs_244.csv',show_col_types=FALSE);lut<-read_csv('01_input_data/maps/map_values_all_80_combinations.csv',show_col_types=FALSE)%>%distinct(stratum_code,location_id,location_name)%>%arrange(location_id)
O<-'03_outputs_figures_tables/s1_effort';dir.create(O,recursive=TRUE,showWarnings=FALSE)
e$hours<-e$duration_minutes/60;e$month<-substr(e$TS_START,1,7)
h<-e%>%group_by(STRATUM_CODE,month)%>%summarise(hours=sum(hours),.groups='drop')%>%complete(STRATUM_CODE,month=format(seq(as.Date('2023-01-01'),as.Date('2024-10-01'),by='month'),'%Y-%m'),fill=list(hours=0))%>%left_join(lut,by=c('STRATUM_CODE'='stratum_code'))
h$x<-match(h$month,sort(unique(h$month)));h$y<-21-h$location_id
p<-ggplot(h,aes(x,y,fill=hours))+geom_tile()+scale_fill_gradient(low='white',high='black',limits=c(0,max(2,max(h$hours))),name='Survey hours')+geom_vline(xintercept=12.5,linewidth=.4)+geom_hline(yintercept=c(13.5,5.5),colour='#666666',linewidth=.4)+scale_x_continuous(breaks=1:22,labels=substring(sort(unique(h$month)),3),expand=c(0,0))+scale_y_continuous(breaks=20:1,labels=paste(lut$location_id,'–',lut$location_name),expand=c(0,0))+labs(x='Survey month (YY–MM)',y=NULL)+theme_classic(base_size=11,base_family='sans')+theme(axis.text.x=element_text(angle=60,hjust=1),axis.text=element_text(colour='black'),panel.border=element_rect(fill=NA,linewidth=.4),legend.key.height=grid::unit(3,'cm'))
ggsave(file.path(O,'Fig_S1_1_survey_effort.png'),p,width=13,height=8,dpi=300,device=ragg::agg_png);ggsave(file.path(O,'Fig_S1_1_survey_effort.pdf'),p,width=13,height=8,device=pdf)
stats<-list()
for(metric in c('Pi','Mi')){plots<-list();for(area in c('Destin','St. Petersburg','Sarasota')){
 g<-e%>%filter(Area==area)%>%mutate(x=Vi/hours,y=.data[[metric]]/hours);s<-cor.test(g$x,g$y,method='spearman',exact=FALSE);stats[[length(stats)+1]]<-data.frame(area=area,metric=metric,rho=unname(s$estimate),p=s$p.value,n=nrow(g))
 lab<-sprintf('atop(rho == %.2f, atop(p == %.3f, n == %d))',s$estimate,s$p.value,nrow(g))
 plots[[area]]<-ggplot(g,aes(x,y))+geom_point(shape=1,colour='#286CA6',size=1.8,stroke=.6)+annotate('text',x=Inf,y=max(g$y)*1.32,label=sprintf("rho == '%0.2f'",s$estimate),parse=TRUE,hjust=1.08,vjust=1,size=3.6,family='sans')+annotate('text',x=Inf,y=max(g$y)*1.22,label=sprintf('p = %.3f',s$p.value),hjust=1.08,vjust=1,size=3.6,family='sans')+annotate('text',x=Inf,y=max(g$y)*1.12,label=paste('n =',nrow(g)),hjust=1.08,vjust=1,size=3.6,family='sans')+scale_y_continuous(limits=c(NA,max(g$y)*1.4),expand=expansion(mult=c(.04,0)))+labs(title=area,x='ISS vessels per hour',y=if(metric=='Pi')'AIS pings per hour'else'Unique MMSI per hour')+theme_classic(base_size=11,base_family='sans')+theme(plot.title=element_text(hjust=.5),axis.text=element_text(colour='black'))
 };p<-wrap_plots(plots,nrow=1);name<-paste0('Fig_S1_',if(metric=='Pi')6 else 7,'_rate_association');ggsave(file.path(O,paste0(name,'.png')),p,width=12,height=3.8,dpi=300,device=ragg::agg_png);ggsave(file.path(O,paste0(name,'.pdf')),p,width=12,height=3.8,device=pdf)
}
write_csv(bind_rows(stats),file.path(O,'survey_activity.csv'));write_csv(h,file.path(O,'monthly_effort.csv'))
byloc<-e%>%group_by(Area,STRATUM_CODE)%>%summarise(n_surveys=n(),minutes=sum(duration_minutes),ISS_records=sum(Vi),.groups='drop')
write_csv(byloc,'01_input_data/iss/ISS_effort_by_location.csv');print(bind_rows(stats));cat('Total hours',sum(e$hours),'\n')

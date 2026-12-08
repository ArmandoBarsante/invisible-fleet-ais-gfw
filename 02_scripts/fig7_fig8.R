library(ggplot2)
library(ggrepel)
library(cowplot)
library(terra)

root <- '01_input_data/maps'
out <- '03_outputs_figures_tables/fig7_fig8'
dir.create(out, showWarnings = FALSE)
dat <- read.csv(file.path(root, 'map_values_all_80_combinations.csv'), check.names = FALSE)
stopifnot(nrow(dat) == 80, length(unique(dat$location_id)) == 20)
areas <- c('Destin', 'St. Petersburg', 'Sarasota')
scale_order <- c('ISS', 'AIS (exact)', 'AIS (week)', 'AIS (study)')
scale_names <- c('ISS', 'AIS exact', 'AIS week', 'AIS study')
water <- '#fafcfd'; land <- '#d4d7d9'; blue <- '#1665a8'
red_scale <- scale_fill_gradientn(colours = c('#ffffff','#fee5d9','#fcae91','#fb6a4a','#cb181d','#67000d'), limits = c(0,100), breaks = c(0,25,50,75,100), name = 'Percent (%)', na.value = '#e8eced')
ticks4 <- function(lo,hi) {
  options <- seq(ceiling(lo*100)/100,floor(hi*100)/100,by=.01)
  options[round(seq(1,length(options),length.out=4))]
}

base_map <- function(area, panel_letter) {
  rr <- rast(file.path(root, 'base', paste0(area,'.tif')))
  rr <- aggregate(rr, fact = 3, fun = 'modal')
  b <- as.data.frame(rr, xy = TRUE, na.rm = FALSE)
  names(b)[3] <- 'class'
  b$land <- b$class != 80
  bb <- ext(rr)
  loc <- unique(dat[dat$area == area, c('location_id','latitude','longitude')])
  ring <- do.call(rbind,lapply(seq_len(nrow(loc)),function(i) {
    a <- seq(0,2*pi,length.out=121)
    data.frame(location_id=loc$location_id[i],
      longitude=loc$longitude[i]+304.8*cos(a)/(111320*cos(loc$latitude[i]*pi/180)),
      latitude=loc$latitude[i]+304.8*sin(a)/111320)
  }))
  dx <- xmax(bb)-xmin(bb); dy <- ymax(bb)-ymin(bb)
  lat0 <- mean(c(ymin(bb),ymax(bb)))
  scalex <- 6/(111.32*cos(lat0*pi/180))
  sx <- xmin(bb)+dx*switch(area,'Destin'=.12,'St. Petersburg'=.04,'Sarasota'=.055)
  sy <- ymin(bb)+dy*.045
  nx <- xmin(bb)+dx*.08; ny <- ymin(bb)+dy*.175
  arrow <- data.frame(x=c(nx,nx-dx*.025,nx,nx+dx*.025),
                      y=c(ny+dy*.105,ny-dy*.018,ny+dy*.023,ny-dy*.018))
  p <- ggplot(b, aes(x, y, fill = land)) +
    geom_raster() +
    scale_fill_manual(values = c('TRUE' = land, 'FALSE' = water), guide = 'none') +
    geom_path(data=ring,aes(longitude,latitude,group=location_id),
              inherit.aes=FALSE,colour=blue,linewidth=.75) +
    geom_label_repel(data = loc, aes(longitude, latitude, label = location_id),
        inherit.aes = FALSE, size = 4.5, fontface = 'bold', colour = '#123b58',
        fill = 'white', label.size = .25, label.padding = unit(.1,'lines'),
        point.padding = unit(.7,'lines'), box.padding = unit(.3,'lines'),
        force = 6, max.overlaps = Inf, min.segment.length = 0,
        segment.color = blue, segment.size = .35, seed = 12) +
    geom_polygon(data=arrow,aes(x,y),inherit.aes=FALSE,fill='black',colour='black',linewidth=.3) +
    annotate('text',x=nx,y=ny+dy*.122,label='N',size=4,colour='black') +
    annotate('segment',x=sx,xend=sx+scalex,y=sy,yend=sy,linewidth=.65,colour='black') +
    annotate('segment',x=sx,xend=sx,y=sy-dy*.011,yend=sy+dy*.019,linewidth=.55,colour='black') +
    annotate('segment',x=sx+scalex,xend=sx+scalex,y=sy-dy*.011,yend=sy+dy*.019,linewidth=.55,colour='black') +
    annotate('segment',x=sx+scalex/2,xend=sx+scalex/2,y=sy-dy*.007,yend=sy+dy*.014,linewidth=.4,colour='black') +
    annotate('text',x=sx,y=sy+dy*.037,label='0',size=3.5) +
    annotate('text',x=sx+scalex,y=sy+dy*.037,label='6 km',size=3.5) +
    coord_fixed(ratio = 1/cos(mean(c(ymin(bb),ymax(bb)))*pi/180),
                xlim = c(xmin(bb),xmax(bb)), ylim = c(ymin(bb),ymax(bb)), expand = FALSE) +
    scale_x_continuous(breaks = ticks4(xmin(bb),xmax(bb)), labels = function(x) sprintf('%.2f°',x)) +
    scale_y_continuous(breaks = ticks4(ymin(bb),ymax(bb)), labels = function(x) sprintf('%.2f°',x)) +
    labs(title = paste0(panel_letter,') ',area), x = NULL, y = NULL) +
    theme_bw(base_size = 12) +
    theme(plot.title = element_text(face = 'bold', size = 17),
          plot.margin = margin(3, 3, 3, 2), panel.grid = element_blank(),
          panel.border = element_rect(colour='#555',linewidth=.5),
          axis.text = element_text(size=11), axis.ticks.length=unit(1.5,'mm'))
  p
}

rank_matrix <- function(area, metric) {
  d <- dat[dat$area == area, ]
  iss <- d[d$scale == 'ISS',c('location_id','location_name',metric)]
  names(iss)[3] <- 'iss_pct'
  iss <- iss[order(-iss$iss_pct,iss$location_id),]
  whole <- dat[dat$scale=='ISS',c('location_id',metric)]
  whole$global_rank <- rank(-whole[[metric]], ties.method='min')
  iss <- merge(iss,whole[,c('location_id','global_rank')],by='location_id',sort=FALSE)
  iss <- iss[order(-iss$iss_pct,iss$location_id),]
  display_name <- iss$location_name
  display_name[display_name=='Captain Leonard Destin Park'] <- 'Captain Leonard\nDestin Park'
  display_name[display_name=='Jungle Prada & de Navarez Park'] <- 'Jungle Prada & de\nNavarez Park'
  display_name[display_name=="John's Pass Village and Boardwalk"] <- "John's Pass Village\nand Boardwalk"
  iss$rank_label <- paste0('#',iss$global_rank,'  ',iss$location_id,'  ',display_name)
  d <- merge(d,iss[,c('location_id','rank_label')],by='location_id',sort=FALSE)
  d$row <- match(d$location_id,iss$location_id)
  d$column <- match(d$scale,scale_order)
  d$value <- d[[metric]]
  d$pct_label <- ifelse(is.na(d$value),'NA',ifelse(d$value==0,'0%',sprintf('%.1f%%',d$value)))
  d$n_label <- paste0('n=',format(d$n,big.mark=',',trim=TRUE))
  d$label <- paste(d$pct_label,d$n_label,sep='\n')
  d$text_colour <- ifelse(is.na(d$value) | d$value <= 58, 'dark', 'light')
  lab <- iss[,c('rank_label')]
  p <- ggplot(d,aes(column,row))+
    geom_tile(aes(fill=value),colour='#a8adb0',linewidth=.5,width=.96,height=.92)+
    geom_tile(data=d[d$scale=='ISS',],fill=NA,colour='#333',linewidth=.9,width=.96,height=.92)+
    geom_text(aes(label=label,colour=text_colour),size=4.2,lineheight=.95)+
    scale_colour_manual(values=c('dark'='#222','light'='white'),guide='none')+
    red_scale+
    scale_x_continuous(breaks=1:4,labels=scale_names,limits=c(.48,4.52),expand=c(0,0),position='top')+
    scale_y_reverse(breaks=seq_len(nrow(iss)),labels=iss$rank_label,limits=c(nrow(iss)+.55,.45),expand=c(0,0))+
    labs(x=NULL,y=NULL)+
    theme_minimal(base_size=12)+
    theme(panel.grid=element_blank(),legend.position='none',
          plot.margin=margin(22,6,3,5),
          axis.text.x=element_text(size=12,face='bold',hjust=.5),
          axis.text.y=element_text(size=12,hjust=1,lineheight=.9),
          axis.ticks=element_blank())
  p
}

for (metric in c('fast','very_high')) {
  rows <- lapply(seq_along(areas),function(i) {
    area <- areas[i]
    plot_grid(base_map(area,letters[i]),rank_matrix(area,metric),nrow=1,rel_widths=c(.47,.53))
  })
  body <- plot_grid(plotlist=rows,ncol=1,rel_heights=c(1,1,1))
  composed <- body
  stem <- if (metric=='fast') 'Fast' else 'Very_high'
  ggsave(file.path(out,paste0(stem,'_map_rank_matrix.pdf')),composed,width=15,height=12,device='pdf',bg='white')
  ggsave(file.path(out,paste0(stem,'_map_rank_matrix.png')),composed,width=15,height=12,dpi=190,bg='white')
  ggsave(file.path(out,paste0(stem,'_preview.png')),composed,width=15,height=12,dpi=110,bg='white')
}
writeLines(c('Location maps and adjacent matrices ordered by ISS percentage within each study area.', 'Cells show source-specific percentages and sample sizes. Both figures use a common 0–100% colour scale.', 'Generated entirely in R from map_values_all_80_combinations.csv.'), file.path(out,'README.txt'))

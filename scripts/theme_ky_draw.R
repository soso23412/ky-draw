ky_font <- function() {
  if(.Platform$OS.type=="windows") return("Microsoft YaHei")
  if(Sys.info()[["sysname"]]=="Darwin") return("PingFang SC")
  "Noto Sans CJK SC"
}
theme_ky_draw <- function(base_size=11,base_family=ky_font(),ref=35,legend="bottom") {
  library(ggplot2)
  t <- theme_classic(base_size=base_size,base_family=base_family) +
    theme(text=element_text(colour="#18232C"),axis.title=element_text(size=rel(1),face="plain"),
      axis.text=element_text(size=rel(.88),colour="#1D2830"),axis.title.x=element_text(margin=margin(t=7)),
      axis.title.y=element_text(margin=margin(r=7)),axis.line=element_line(linewidth=.38,colour="#222C32"),
      axis.ticks=element_line(linewidth=.34),axis.ticks.length=grid::unit(1.35,"mm"),
      plot.title=element_text(size=rel(1.23),face="bold",margin=margin(b=7)),
      plot.subtitle=element_text(size=rel(.9),colour="#465766",margin=margin(b=10)),
      plot.caption=element_text(size=rel(.8),colour="#435361",hjust=0,margin=margin(t=8)),
      plot.title.position="plot",plot.caption.position="plot",plot.margin=margin(13,16,11,13),
      legend.position=legend,legend.title=element_text(size=rel(.86)),legend.text=element_text(size=rel(.86)),
      legend.key.height=grid::unit(4.7,"mm"),legend.key.width=grid::unit(6,"mm"),
      legend.box.spacing=grid::unit(2.5,"mm"),strip.background=element_rect(fill="#E9ECEC",colour=NA),
      strip.text=element_text(face="bold"),panel.spacing=grid::unit(4,"mm"),plot.background=element_rect(fill="white",colour=NA))
  if(ref %in% c(3:6,9,25:27,44)) t <- t+theme(panel.grid.major=element_line(colour="#E9EBEC",linewidth=.28),
       panel.border=element_rect(colour="#54616A",fill=NA,linewidth=.32),axis.line=element_blank())
  if(ref==25) t <- t+theme(panel.grid.major=element_line(linetype=2))
  t
}

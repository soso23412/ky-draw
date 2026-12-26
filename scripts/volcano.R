# 不默认宣称显著。阈值须由项目提供，未指定时只显示变化方向。
ky_volcano <- function(d,s) {
  f <- s$fields; col <- s$directions; o <- s$opt
  z <- data.frame(effect=d[[f$x]],prob=d[[f$y]])
  if(!all(vapply(z,is.numeric,logical(1))) || any(z$prob<=0 | z$prob>1)) stop("效应量与原始概率需为数值，后者必须在 (0,1]。")
  if(length(f$label)) z$label <- d[[f$label]]
  z$minus_log10 <- -log10(z$prob)
  ok <- rep(TRUE,nrow(z))
  desc <- "按效应方向着色，不表示统计显著。"
  if(length(o$cut_p) || length(o$cut_fc)) {
    if(length(o$cut_p)!=1 || length(o$cut_fc)!=1 || o$cut_fc<0 || o$cut_p<=0 || o$cut_p>1) stop("筛选需同时指定合法 cut_p 和绝对 cut_fc。")
    ok <- z$prob<o$cut_p & abs(z$effect)>o$cut_fc
    desc <- sprintf("着色条件为 %s < %g 且 |%s| > %g，其他点为灰色。",f$y,o$cut_p,f$x,o$cut_fc)
  }
  z$status <- ifelse(ok & z$effect>0,"上调",ifelse(ok & z$effect<0,"下调","其他"))
  vals <- setNames(c(col[1:2],"#A8B1BA"),c("下调","上调","其他"))
  if(s$chart=="volcano") {
    p <- ggplot(z,aes(effect,minus_log10))
    if(length(o$cut_p)) p <- p+geom_hline(yintercept=-log10(o$cut_p),linetype=2,colour="grey55",linewidth=.35)+
      geom_vline(xintercept=c(-1,1)*o$cut_fc,linetype=2,colour="grey55",linewidth=.35)
    p <- p+geom_point(aes(colour=status),size=1.35)+labs(x=f$x,y=paste0("−log10(",f$y,")"))
  } else {
    z$group <- ky_factor(d[[f$group]]); z$i <- as.integer(z$group)
    bg <- do.call(rbind,lapply(split(z,z$group),function(b)
      data.frame(i=b$i[1],group=b$group[1],bot=min(0,min(b$effect)),top=max(0,max(b$effect)))))
    band <- .023*diff(range(c(0,z$effect)))
    p <- ggplot(z,aes(i,effect))+
      geom_rect(data=bg,aes(xmin=i-.48,xmax=i+.48,ymin=bot,ymax=top),inherit.aes=FALSE,fill=col[3])+
      geom_rect(data=bg,aes(xmin=i-.5,xmax=i+.5,fill=group),ymin=-band,ymax=band,
                inherit.aes=FALSE,colour="black",linewidth=.2)+
      geom_point(aes(colour=status),position=position_jitter(width=.425,height=0,seed=s$seed),size=1.24)+
      scale_fill_manual(values=s$colors,guide="none")+
      scale_x_continuous(breaks=bg$i,labels=bg$group,expand=expansion(add=.55))+
      labs(x=f$group,y=f$x)+theme(axis.text.x=element_text(angle=40,hjust=1))
    desc <- c(desc,"图37分组效应，点沿横轴抖动。为避免中带遮挡零附近观测，名称移至横轴。")
  }
  list(plot=p+scale_colour_manual(values=vals,name=NULL),values=z,note=desc)
}

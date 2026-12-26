# 分类、时间与连续变量。所有原始值保留，抖动仅沿类别轴。
ky_basic <- function(d,s) {
  f <- s$fields; o <- s$opt; a <- s$chart; col <- s$colors; note <- character()
  z <- data.frame(x=d[[f$x]])
  if(a!="histogram") z$y <- d[[f$y]]
  iscat <- a %in% c("box","raincloud","violin","error","bar","stacked","lollipop")
  if(iscat) z$x <- ky_factor(z$x)
  if(a=="histogram") {
    if(!is.numeric(z$x)) stop("直方图需要数值。")
    h <- hist(z$x,breaks=o$breaks %||% "FD",plot=FALSE,right=TRUE)
    v <- data.frame(lower=head(h$breaks,-1),upper=tail(h$breaks,-1),n=h$counts)
    p <- ggplot(v)+geom_rect(aes(xmin=lower,xmax=upper,ymin=0,ymax=n),fill=col[1],colour="white",linewidth=.3)
    return(list(plot=p+labs(x=f$x,y="频数"),values=v,note="区间右闭，首段含下界。"))
  }
  if(!is.numeric(z$y)) stop("纵轴需要数值。")
  z$g <- if(length(f$group)) ky_factor(d[[f$group]]) else if(iscat) z$x else factor(rep("全部",nrow(z)))
  if(length(f$facet)) z$panel <- ky_factor(d[[f$facet]])
  show <- length(f$group)>0 && f$group!=f$x
  p <- ggplot(z,aes(x,y))
  if(a %in% c("box","raincloud","violin")) {
    if(show) stop("多因素分布请用 facet 分面，x 指定实验分组。")
    part <- split(z,interaction(z$x,z$panel %||% 1,drop=TRUE))
    if(a!="box" && any(vapply(part,function(b) length(unique(b$y))<3,logical(1)))) stop("组内变异或样本不足，改用 box 原始点。")
    if(a=="raincloud") {
      z$pos <- as.integer(z$x)
      cloud <- do.call(rbind,lapply(part,function(b) {
        k <- as.integer(b$x[1]); v <- density(b$y,from=min(b$y),to=max(b$y),n=180)
        transform(b[rep(1,length(v$x)+2),,drop=FALSE],cx=c(k-.09,k-.09-.32*v$y/max(v$y),k-.09),cy=c(min(b$y),v$x,max(b$y)))
      }))
      p <- ggplot(z,aes(pos,y))+geom_polygon(data=cloud,aes(cx,cy,group=g,fill=g,colour=g),alpha=.48,linewidth=.38)+
        geom_boxplot(aes(group=g),width=.095,outlier.shape=NA,linewidth=.42,fill="white",colour="#26303A")+
        geom_point(aes(x=pos+.22,fill=g),shape=21,colour="white",stroke=.22,size=2.05,
          position=position_jitter(width=.125,height=0,seed=s$seed))+
        scale_x_continuous(breaks=seq_along(levels(z$x)),labels=levels(z$x),expand=expansion(add=.55))
      note <- "半密度在观测范围内，各组单独缩放。箱内是中位数与四分位数，所有点仅横向抖动。"
    } else {
      if(a=="violin") p <- p+geom_violin(aes(fill=g),trim=TRUE,colour="#343839",linewidth=.35,alpha=.56)
      if (isTRUE(o$paired)) {
        if (!length(f$id) || anyDuplicated(d[unique(c(f$id,f$x,f$facet))])) stop("配对连线需要每个编号在各水平至多一条观测。")
        p <- p+geom_line(aes(group=kyid),data=transform(z,kyid=d[[f$id]]),colour="grey70",linewidth=.3)
      }
      p <- p+geom_boxplot(aes(fill=g),width=if(a=="box") .46 else .16,outlier.shape=NA,alpha=.45,linewidth=.38)+
        geom_point(aes(fill=g),shape=21,size=1.75,stroke=.25,colour="#35424A",
          position=position_jitter(width=if(isTRUE(o$paired)) 0 else .11,height=0,seed=s$seed))
      note <- "箱体为四分位数，中线为中位数，须为1.5倍 IQR 内的极值。全部原始点另绘。"
    }
  } else if(a=="error") {
    if(is.null(o$interval)) stop("请明确 interval 的区间含义。")
    if(!is.null(f$low) && !is.null(f$high)) {
      if(!is.numeric(d[[f$low]]) || !is.numeric(d[[f$high]])) stop("上下界必须是数值。")
      z$lo <- d[[f$low]]; z$hi <- d[[f$high]]
      if(any(z$lo>z$hi)) stop("下界不能大于上界。")
      if(anyDuplicated(z[intersect(c("x","g","panel"),names(z))])) stop("估计值在同一位置重复，请指定分组或分面。")
      pd <- position_dodge(width=.55)
      p <- ggplot(z,aes(x,y))+geom_errorbar(aes(ymin=lo,ymax=hi,group=g),position=pd,width=.17,linewidth=.45)+
        geom_point(aes(fill=g,group=g),position=pd,size=3,shape=21,stroke=.45)
    } else {
      if(!o$interval %in% c("SD","SE","95% CI")) stop("原始值支持 SD、SE 或 95% CI。")
      if(o$interval!="SD" && !isTRUE(o$independent)) stop("请先确认独立抽样及均值区间的适用性。")
      if(length(unique(z$x))<nlevels(z$g) || any(tapply(z$g,z$x,function(x) length(unique(x)))>1)) stop("图35点云每个横轴类别只对应一组。")
      p <- p+geom_point(aes(fill=g),shape=21,stroke=0,size=2,position=position_jitter(width=.27,height=0,seed=s$seed))
      z <- do.call(rbind,lapply(split(z,interaction(z$x,z$panel %||% 1,drop=TRUE)),function(b){
        n <- length(b$y); if(n<2) stop("每个估计至少需两条观测。")
        h <- sd(b$y)*switch(o$interval,SD=1,SE=1/sqrt(n),"95% CI"=qt(.975,n-1)/sqrt(n))
        m <- mean(b$y); transform(b[1,,drop=FALSE],y=m,lo=m-h,hi=m+h,n=n)
      }))
      p <- p+geom_errorbar(data=z,aes(ymin=lo,ymax=hi),width=.17,linewidth=.4)+
        geom_point(data=z,shape=95,size=7)
    }
    note <- paste("误差线含义",o$interval)
    p <- p+labs(caption=note)
  } else if(a %in% c("bar","stacked","lollipop")) {
    if(anyDuplicated(z[intersect(c("x","g","panel"),names(z))])) stop("同一位置有多行，请先明确汇总逻辑。")
    if(a=="lollipop") {
      if(show) stop("棒棒糖图每项仅支持一个值。")
      p <- p+geom_segment(aes(xend=x,yend=0),linewidth=.43)+
        geom_point(aes(colour=y),size=3)+scale_colour_gradientn(colours=col,name=f$y)+coord_flip()
    } else p <- p+geom_col(aes(fill=g),position=if(a=="stacked") "stack" else "dodge",width=.76)
  } else if(a %in% c("line","area")) {
    if(!is.numeric(z$x) && !inherits(z$x,c("Date","POSIXt","ordered"))) stop("时间轴需要数值、日期或有序因子。")
    z$track <- if(length(f$id)) interaction(z$g,d[[f$id]],drop=TRUE) else z$g
    if(anyDuplicated(z[intersect(c("track","x","panel"),names(z))])) stop("同序列同一时点有多条观测，请指定 id 或给出汇总规则。")
    p <- ggplot(z,aes(x,y))
    if(a=="line") p <- p+geom_line(aes(colour=g,group=track),linewidth=.75)+geom_point(aes(colour=g),size=1.9)
    else {
      if(any(z$y<0) || length(f$id) || any(table(z$g,z$x)!=1) || length(f$facet)) stop("堆积面积图需要每组各时间点一个非负可加量，分面需定制。")
      p <- p+geom_area(aes(fill=g,group=g),stat="identity",position="stack",linewidth=.16,colour="white")
      note <- "堆积展示原始可加量，未另作归一化。"
    }
  } else {
    if(!is.numeric(z$x)) stop("散点横坐标需要数值。")
    if(a=="bubble") {
      z$size <- d[[f$size]]
      if(!is.numeric(z$size) || any(z$size<0)) stop("气泡面积需要非负数值。")
      p <- ggplot(z,aes(x,y))+geom_point(aes(fill=g,size=size),shape=21,stroke=.3,colour="white")+
        scale_size_area(max_size=10,name=f$size,
          guide=guide_legend(override.aes=list(fill="#536779",colour="#536779",stroke=0)))+
        guides(fill=guide_legend(override.aes=list(size=3)))
    } else p <- p+geom_point(aes(fill=g),shape=21,size=2.35,stroke=.28,colour="white")
    if(identical(o$fit,"lm")) {
      if(any(tapply(z$x,z$g,function(x)length(unique(x)))<2)) stop("拟合要求每组横坐标有变异。")
      p <- p+geom_smooth(aes(colour=g,group=g),method="lm",formula=y~x,se=FALSE,linewidth=.74)
      note <- "最小二乘描述性趋势，按组拟合，无因果含义。"
    }
  }
  if(length(f$facet)) p <- p+facet_wrap(vars(panel))
  if(a!="lollipop") {
    if(a!="line") p <- p+scale_fill_manual(values=col,name=f$group)
    if(a %in% c("raincloud","line") || identical(o$fit,"lm")) p <- p+scale_colour_manual(values=col,name=f$group)
    if(!show) p <- p+guides(colour="none",fill="none")
    else if(a=="scatter" || a=="bubble") p <- p+guides(colour="none")
  }
  if(iscat && a!="lollipop" && (nlevels(z$x)>6 || max(nchar(levels(z$x),type="width"))>10))
    p <- p+theme(axis.text.x=element_text(angle=42,hjust=1,vjust=1))
  list(plot=p+labs(x=f$x,y=f$y),values=z,note=note)
}

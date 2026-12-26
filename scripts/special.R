# 特殊图型。单独 source 即可调用，字段名和单位由 s$fields、s$opt 显式传入。
ky_special <- function(d, s) {
  library(ggplot2)
  a <- s$chart
  f <- s$fields
  o <- s$opt
  pal <- s$colors
  if (!length(pal) || !nrow(d)) stop("缺少颜色或有效观测。")
  family <- if (length(s$family)) s$family else "sans"
  getcol <- function(key) {
    nm <- f[[key]]
    if (length(nm)!=1L || !nm %in% names(d)) stop("缺少字段映射 ",key)
    v <- d[[nm]]
    if(anyNA(v)) stop("字段有缺失，请明确处理规则 ",nm)
    v
  }
  num <- function(key,nonneg=FALSE) {
    v <- getcol(key)
    if(!is.numeric(v) || any(!is.finite(v)) || (nonneg && any(v<0)))
      stop("字段需为有限",if(nonneg) "非负" else "","数值 ", f[[key]])
    v
  }
  catvar <- function(v) {
    if(any(!nzchar(trimws(as.character(v))))) stop("类别或节点名称不能为空。")
    if(is.factor(v)) droplevels(v) else factor(as.character(v), levels=unique(as.character(v)))
  }
  show <- length(f$group)>0
  g <- if(show) catvar(getcol("group")) else factor(rep("全部",nrow(d)))
  colors <- function(v) {
    lev <- levels(v)
    if(length(lev)>length(pal)) stop("颜色不足，请按类别数匹配足够的原文色板。")
    if(!is.null(names(pal)) && all(lev %in% names(pal))) pal[lev] else
      stats::setNames(unname(pal[seq_along(lev)]),lev)
  }
  fill <- function() scale_fill_manual(values=colors(g),name=f$group,guide=if(show) "legend" else "none")
  ink <- function() scale_colour_manual(values=colors(g),name=f$group,guide=if(show) "legend" else "none")
  result <- function(p,v,note) list(plot=p,values=v,note=note)
  pct <- function(v) paste0(round(100*v),"%")
  noaxes <- theme(axis.line=element_blank(),axis.ticks=element_blank(),axis.text=element_blank(),
                  axis.title=element_blank(),axis.title.x=element_blank(),axis.title.y=element_blank(),
                  panel.grid=element_blank(),panel.border=element_blank())

  if(a=="manhattan") {
    if(!show) stop("group 需映射染色体。")
    pos <- num("x",TRUE)
    pv <- num("y",TRUE)
    if(any(pv<=0 | pv>1)) stop("显著性须在 (0,1] 内，请核对零值和取对数情况。")
    # 纯数字染色体按数值排序，因子按预定顺序，混合标签按首次出现。
    labels <- levels(g)
    digits <- sub("^chr","",labels,ignore.case=TRUE)
    if(!is.factor(getcol("group")) && all(grepl("^[0-9]+$",digits))) {
      labels <- labels[order(as.numeric(digits))]
      g <- factor(g,levels=labels)
    }
    span <- pmax(1,as.numeric(tapply(pos,g,max)))
    gap <- .035*mean(span)
    offset <- c(0,head(cumsum(span+gap),-1L))
    v <- data.frame(chromosome=g,position=pos,p=pv,global=pos+offset[as.integer(g)],score=-log10(pv))
    p <- ggplot(v,aes(global,score))+
      geom_point(aes(colour=chromosome),size=if(nrow(v)>5000) .55 else 1.15,stroke=0)+
      scale_colour_manual(values=stats::setNames(rep_len(unname(pal),length(labels)),labels),guide="none")+
      scale_x_continuous(breaks=offset+span/2,labels=labels,expand=expansion(mult=c(.012,.012)),
        guide=guide_axis(n.dodge=if(length(labels)>25 || max(nchar(labels))*length(labels)>55) 2 else 1))+
      scale_y_continuous(limits=c(0,NA),expand=expansion(mult=c(0,.09)))+
      labs(x=f$group,y=paste0("−log10(",f$y,")"))
    if(length(o$threshold)) {
      cut <- o$threshold
      if(!is.numeric(cut) || any(!is.finite(cut) | cut<=0 | cut>1)) stop("阈值需在 (0,1] 内。")
      if(length(cut)>2L) stop("图 39 只提供两种阈线色，请选择一至两个阈值。")
      cut_colors <- c("#FF0000","#0000FF")[seq_along(cut)]
      p <- p+geom_hline(yintercept=-log10(cut),colour=cut_colors,linewidth=.34)
    }
    if(length(f$label)) v$label <- getcol("label")
    return(result(p,v,c("各染色体按实测最大坐标拼接，间隙仅用于排版，颜色循环标识相邻染色体。",
      if(length(o$threshold)) paste("指定阈值及图 39b 参考色",paste(o$threshold,cut_colors,collapse="、")))))
  }

  if(a=="survival") {
    if(!isTRUE(o$event_one)) stop("需确认独立个体、右删失、起点一致和 1=事件、0=删失，再设 event_one=TRUE。")
    if(!requireNamespace("survival",quietly=TRUE)) stop("生存曲线需要 survival。")
    if(length(f$id) && anyDuplicated(getcol("id"))) stop("此模板只支持每个个体一行的右删失数据。")
    tm <- num("time",TRUE)
    e <- getcol("event")
    if(!(is.numeric(e) || is.logical(e)) || any(!e %in% c(0,1))) stop("事件必须为 0/1 或逻辑值。")
    ci <- isTRUE(o$conf)
    v <- do.call(rbind,lapply(levels(g),function(k) {
      ix <- g==k
      fit <- survival::survfit(survival::Surv(tm[ix],as.integer(e[ix]))~1,
        conf.int=if(ci) .95 else FALSE,conf.type=if(ci) "log-log" else "none")
      z <- data.frame(group=k,time=fit$time,n_risk=fit$n.risk,n_event=fit$n.event,
                      n_censor=fit$n.censor,survival=fit$surv)
      if(ci) {
        z$lower <- fit$lower
        z$upper <- fit$upper
        z$until <- c(tail(z$time,-1),tail(z$time,1))
      }
      z
    }))
    v$group <- factor(v$group,levels=levels(g))
    start <- data.frame(group=factor(levels(g),levels=levels(g)),time=0,survival=1)
    line <- rbind(start,v[names(start)])
    p <- ggplot()
    if(ci) {
      band <- v[is.finite(v$lower) & is.finite(v$upper) & v$until>v$time,,drop=FALSE]
      p <- p+geom_rect(data=band,aes(xmin=time,xmax=until,ymin=lower,ymax=upper,fill=group),
        alpha=.18,colour=NA,show.legend=FALSE)+fill()
    }
    p <- p+geom_step(data=line,aes(time,survival,colour=group,group=group),linewidth=.75,direction="hv")+
      geom_point(data=v[v$n_censor>0,,drop=FALSE],aes(time,survival,colour=group),shape=3,
        size=1.8,stroke=.5,show.legend=FALSE)+ink()+
      scale_y_continuous(breaks=seq(0,1,.25),labels=pct,limits=c(0,1),expand=expansion(mult=.025))+
      scale_x_continuous(expand=expansion(mult=c(.015,.03)))+labs(x=f$time,y="生存概率")
    return(result(p,v,c("Kaplan–Meier 估计。加号表示该时刻有删失，风险集人数为该时刻发生之前的人数。",
      if(ci) "色带为 survival 计算的逐点 95% 对数负对数区间，只绘制边界可估计的区段。")))
  }

  if(a=="swimmer") {
    id <- catvar(getcol("id"))
    lo <- num("x")
    hi <- num("y")
    if(any(hi<=lo)) stop("每段结束时间应大于起始时间。")
    for(k in levels(id)) {
      i <- which(id==k)
      i <- i[order(lo[i])]
      if(any(tail(lo[i],-1)<head(hi[i],-1))) stop("同一个体存在重叠区间，请核对或分轨。")
    }
    if(length(f$event) && !length(f$time)) stop("事件标记需要明确事件发生时间。")
    v <- data.frame(id=factor(id,levels=names(sort(tapply(hi,id,max)))),start=lo,end=hi,group=g)
    p <- ggplot(v)+geom_segment(aes(x=start,xend=end,y=id,yend=id,colour=group),
      linewidth=max(.8,min(5,53/nlevels(id))),lineend="butt")+ink()+
      labs(y=f$id,x=if(length(o$time_label)) o$time_label else "时间")+
      theme(panel.grid.major.x=element_line(colour="#E9EBEC",linewidth=.35))
    if(length(f$time)) {
      v$time <- num("time")
      if(any(v$time<lo | v$time>hi)) stop("事件时点不在指定区间内。")
      if(length(f$event)) {
        v$event <- catvar(getcol("event"))
        if(nlevels(v$event)>6L) stop("事件超过六种，建议按事件类型分面。")
        p <- p+geom_point(data=v,aes(time,id,shape=event),colour="#18232C",size=2.6,stroke=.75)+
          scale_shape_manual(name=f$event,values=c(5,4,2,3,1,0))
      } else p <- p+geom_point(data=v,aes(time,id),shape=5,colour="#18232C",size=2.5,stroke=.75)
    }
    return(result(p,v,"按个体末次结束时刻排序，各段采用相同时间原点和单位。"))
  }

  if(a=="mosaic") {
    x <- catvar(getcol("x"))
    y <- catvar(getcol("y"))
    w <- if(length(f$size)) num("size",TRUE) else rep(1,nrow(d))
    tab <- stats::xtabs(w~x+y)
    if(any(rowSums(tab)<=0)) stop("总频数为零的横轴类别没有可定义的条件分布。")
    widths <- as.numeric(rowSums(tab)/sum(tab))
    right <- cumsum(widths)
    v <- do.call(rbind,lapply(seq_along(widths),function(i) {
      prop <- as.numeric(tab[i,])/sum(tab[i,])
      top <- cumsum(prop)
      data.frame(x=levels(x)[i],y=factor(levels(y),levels=levels(y)),weight=as.numeric(tab[i,]),
                 left=right[i]-widths[i],right=right[i],bottom=top-prop,top=top)
    }))
    p <- ggplot(v)+geom_rect(aes(xmin=left,xmax=right,ymin=bottom,ymax=top,fill=y),
        colour="white",linewidth=.34)+scale_fill_manual(values=colors(y),name=f$y)+
      scale_x_continuous(breaks=right-widths/2,labels=levels(x),expand=expansion(mult=0))+
      scale_y_continuous(labels=pct,breaks=seq(0,1,.25),expand=expansion(mult=0))+
      labs(x=f$x,y="组内占比")
    return(result(p,v,"类别宽度为边际占比，高度为组内占比，面积为联合占比。"))
  }

  if(a=="rose") {
    x <- getcol("x")
    x <- if(is.numeric(x)) factor(x,levels=sort(unique(x))) else catvar(x)
    if(!show && length(pal)>=nlevels(x)) g <- x
    value <- num("y",TRUE)
    if(nlevels(x)<3 || sum(value)<=0) stop("玫瑰图需要至少三个类别以及正的总量。")
    if(anyDuplicated(data.frame(x,g))) stop("同一类别和分组有重复记录，请先确认汇总规则。")
    if(anyDuplicated(x) && !isTRUE(o$stack)) stop("多层玫瑰图须确认各层可相加，再设 stack=TRUE。")
    v <- data.frame(x=x,group=g,value=value,index=as.integer(x))
    v <- v[order(v$x,v$group),]
    total <- stats::ave(v$value,v$x,FUN=cumsum)
    v$r0 <- sqrt(pmax(0,total-v$value))
    v$r1 <- sqrt(total)
    ticks <- pretty(c(0,max(total)),n=4)
    ticks <- ticks[ticks>0 & ticks<=max(total)]
    p <- ggplot(v)+geom_rect(aes(xmin=index-.5,xmax=index+.5,ymin=r0,ymax=r1,fill=group),
        colour="white",linewidth=.4)+fill()+coord_polar(start=-pi/nlevels(x))+
      scale_x_continuous(breaks=seq_len(nlevels(x)),labels=levels(x),expand=expansion(mult=0))+
      scale_y_continuous(limits=c(0,NA),breaks=sqrt(ticks),labels=NULL,expand=expansion(mult=c(0,.06)))+
      annotate("label",x=.5,y=sqrt(ticks),label=ticks,size=2.5,linewidth=0,
               label.padding=grid::unit(.045,"lines"),family=family)+
      labs(x=NULL,y=f$y)+theme(axis.line=element_blank(),axis.ticks=element_blank(),
        panel.grid.major.y=element_line(colour="#DBDFE2",linewidth=.3))
    return(result(p,v,"等角扇区，半径按累计量的平方根变换，面积与数值成正比。"))
  }
  if(!a %in% c("sankey","network","circos")) stop("未识别的图型 ",a)
  source <- catvar(getcol("x"))
  target <- catvar(getcol("y"))
  weight <- if(length(f$size)) num("size",TRUE) else rep(1,nrow(d))
  if(any(weight<=0)) stop("连线或流带的权重应为正数，请核对零值含义。")
  v <- data.frame(edge=seq_len(nrow(d)),source=as.character(source),target=as.character(target),
                  weight=weight,group=g)

  if(a=="sankey") {
    # 两侧使用同一全局流量尺度，节点之间的留白不参与权重编码。
    gap <- min(.03,.2/max(1L,nlevels(source)-1L,nlevels(target)-1L))
    k <- (1-gap*(max(nlevels(source),nlevels(target))-1L))/sum(weight)
    side <- function(node,other) {
      h <- as.numeric(tapply(weight,node,sum))*k
      end <- cumsum(h)+gap*(seq_along(h)-1L)+(1-sum(h)-gap*(length(h)-1))/2
      b <- data.frame(label=levels(node),bottom=end-h,top=end,mid=end-h/2)
      bottom <- numeric(nrow(d))
      for(i in seq_along(h)) {
        j <- which(as.integer(node)==i)
        j <- j[order(other[j],g[j])]
        bottom[j] <- b$bottom[i]+c(0,head(cumsum(weight[j]*k),-1L))
      }
      list(node=b,lo=bottom,hi=bottom+weight*k)
    }
    L <- side(source,target)
    R <- side(target,source)
    v$left0 <- L$lo
    v$left1 <- L$hi
    v$right0 <- R$lo
    v$right1 <- R$hi
    by_source <- !show && nlevels(source)<=length(pal)
    if(by_source) v$group <- g <- source
    t <- seq(0,1,length.out=65)
    u <- 3*t^2-2*t^3
    xy <- do.call(rbind,lapply(seq_len(nrow(v)),function(i) {
      y <- (1-u)*v$left0[i]+u*v$right0[i]
      data.frame(x=c(t,rev(t)),y=c(y,rev(y+k*weight[i])),edge=i,group=g[i])
    }))
    # 色带不逐边归一化，避免改变流向的相对粗细。
    lfill <- if(by_source) unname(colors(g)) else "#465663"
    p <- ggplot()+geom_polygon(data=xy,aes(x,y,group=edge,fill=group),alpha=.38,colour=NA)+fill()+
      geom_rect(data=L$node,aes(ymin=bottom,ymax=top),xmin=-.021,xmax=0,fill=lfill)+
      geom_rect(data=R$node,aes(ymin=bottom,ymax=top),xmin=1,xmax=1.021,fill="#465663")+
      geom_text(data=L$node,aes(y=mid,label=label),x=-.036,hjust=1,size=3.1,family=family)+
      geom_text(data=R$node,aes(y=mid,label=label),x=1.036,hjust=0,size=3.1,family=family)+
      scale_x_continuous(limits=c(-max(.18,.022*max(nchar(L$node$label,type="width"))),
                                   1+max(.18,.022*max(nchar(R$node$label,type="width")))))+
      scale_y_continuous(expand=expansion(mult=.02))+noaxes
    return(result(p,v,paste("两阶段流量，带宽与权重成正比。",
      if(show) "颜色标识指定组。" else if(by_source) "颜色区分来源。" else "统一带色，按两端标签读取流向。")))
  }

  if(any(v$source==v$target)) stop("当前模板不能表示自环，请采用支持自环的布局。")
  if(anyDuplicated(data.frame(lo=pmin(v$source,v$target),hi=pmax(v$source,v$target))))
    stop("重复边或双向边会遮挡，请核实后改用多重边布局或按明确规则汇总。")
  nodes <- unique(c(levels(source),levels(target)))
  n <- length(nodes)
  i <- match(v$source,nodes)
  j <- match(v$target,nodes)
  theta <- pi/2-2*pi*(seq_len(n)-1)/n
  px <- cos(theta)
  py <- sin(theta)
  directed <- isTRUE(o$directed)
  arrow <- if(directed) grid::arrow(length=grid::unit(1.8,"mm"),type="closed")
  if(a=="network") {
    # 确定性力导向排布。只用无向邻接关系决定位置，权重映射到线宽。
    if(n>500L) stop("节点过多，建议使用稀疏图布局并选择性标注。")
    adj <- matrix(0,n,n)
    adj[cbind(i,j)] <- 1
    adj <- adj+t(adj)
    len <- sqrt(4/n)
    for(iter in 1:150) {
      dx <- outer(px,px,"-")
      dy <- outer(py,py,"-")
      dist <- sqrt(dx^2+dy^2+1e-10)
      force <- len^2/dist^2-adj*dist/len
      fx <- rowSums(force*dx)-.35*px
      fy <- rowSums(force*dy)-.35*py
      step <- pmin(1,(151-iter)/1100/sqrt(fx^2+fy^2+1e-10))
      px <- px+fx*step
      py <- py+fy*step
    }
    # 平移和线性拉伸仅用于排版，节点坐标不编码定量观测。
    span <- max(diff(range(px)),diff(range(py)))
    px <- (px-mean(range(px)))*1.88/max(.58*span,diff(range(px)))
    py <- (py-mean(range(py)))*1.88/max(.58*span,diff(range(py)))
  }
  v$x <- px[i]
  v$y <- py[i]
  v$xend <- px[j]
  v$yend <- py[j]
  points <- data.frame(node=nodes,x=px,y=py)
  if(a=="network") {
    # 留出结点半径，使箭头不会被结点盖住。
    distance <- sqrt((v$xend-v$x)^2+(v$yend-v$y)^2)
    k <- if(directed) pmin(.28,.051/pmax(distance,1e-8)) else 0
    edge <- transform(v,to_x=xend+k*(x-xend),to_y=yend+k*(y-yend))
    # 将标签朝向相邻边之间最大的空隙，降低遮挡。
    angle <- vapply(seq_along(px),function(k) {
      near <- which(adj[k,]>0)
      ray <- sort(atan2(py[near]-py[k],px[near]-px[k]))
      gap <- diff(c(ray,ray[1]+2*pi))
      (ray+gap/2)[which.max(gap)]
    },numeric(1))
    radius <- .09+pmin(.12,.017*nchar(nodes,type="width"))*abs(cos(angle))
    points$tx <- px+radius*cos(angle)
    points$ty <- py+radius*sin(angle)
    p <- ggplot()+geom_segment(data=edge,aes(x,y,xend=to_x,yend=to_y,colour=group,linewidth=weight),
        alpha=.78,arrow=arrow,lineend="round")+
      geom_point(data=points,aes(x,y),shape=21,fill="#40515E",colour="white",size=3.6,stroke=.55)+
      geom_text(data=points,aes(tx,ty,label=node),size=3,family=family)
    note <- "确定性力导向布局。节点间的图上距离不代表实际距离。"
  } else {
    # 节点按类别等角排列。二次 Bézier 曲线仅表示关系，不估算基因组坐标。
    t <- seq(0,if(directed) .988 else 1,length.out=75)
    links <- do.call(rbind,lapply(seq_len(nrow(v)),function(k) {
      data.frame(x=(1-t)^2*v$x[k]+t^2*v$xend[k],y=(1-t)^2*v$y[k]+t^2*v$yend[k],
                 edge=k,group=g[k],weight=weight[k])
    }))
    ring <- do.call(rbind,lapply(seq_len(n),function(k) {
      arc <- theta[k]+seq(-.94,.94,length.out=40)*pi/n
      data.frame(x=cos(arc),y=sin(arc),node=k)
    }))
    points$angle <- if(n<=10) 0 else ((theta*180/pi+90)%%180)-90
    points$just <- if(n<=10) ifelse(abs(px)<.1,.5,as.numeric(px<0)) else as.numeric(px<0)
    p <- ggplot()+geom_path(data=links,aes(x,y,group=edge,colour=group,linewidth=weight),alpha=.8,arrow=arrow)+
      geom_path(data=ring,aes(x,y,group=node),linewidth=1.65,colour="#566B77")+
      geom_text(data=points,aes(1.085*x,1.085*y,label=node,angle=angle,hjust=just),
         size=3,family=family)
    note <- "等角类别环形连接图，不代表真实染色体长度或位置。"
  }
  lim <- if(a=="network") max(1.2,1.07+.033*max(nchar(nodes,type="width"))) else max(1.32,1.12+.055*max(nchar(nodes,type="width")))
  p <- p+ink()+scale_linewidth_continuous(name=f$size,range=if(length(unique(weight))>1) c(.3,1.4) else c(.6,.6),
    guide=if(length(unique(weight))>1) "legend" else "none")+
    coord_fixed(xlim=c(-lim,lim),ylim=c(-lim,lim),expand=FALSE)+noaxes
  result(p,v,c(note,if(directed) "箭头从起点指向终点。" else "默认展示无向连接。"))
}

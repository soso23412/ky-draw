# 样本在行，特征在列。默认不改变原值，标准化和聚类均需有明确含义。
ky_matrix <- function(d,s) {
  f <- s$fields; o <- s$opt; a <- s$chart; col <- s$colors
  if(length(f$cols)<2 || !all(vapply(d[f$cols],is.numeric,logical(1)))) stop("矩阵至少需要两列数值特征。")
  m <- as.matrix(d[f$cols])
  ids <- if(length(f$id)) as.character(d[[f$id]]) else rownames(d)
  g <- if(length(f$group)) ky_factor(d[[f$group]]) else factor(rep("全部",nrow(d)))
  note <- character()
  if(a %in% c("pca","pcoa","nmds")) {
    if(nrow(m)<3) stop("二维排序至少需三个样本。")
    if(a=="pca") {
      std <- o$standardize %||% TRUE
      if(std && any(apply(m,2,sd)==0)) stop("存在常数特征，请确认特征选择。")
      pc <- prcomp(m,center=TRUE,scale.=std)
      if(pc$sdev[2] < 1e-10*pc$sdev[1] || pc$sdev[2]==0) stop("数据秩不足以展示两个主成分。")
      xy <- pc$x[,1:2]
      axes <- sprintf("PC%d  (%.1f%%)",1:2,100*pc$sdev[1:2]^2/sum(pc$sdev^2))
      note <- paste("PCA 按列中心化，单位方差缩放",std,"。",paste(axes,collapse=" / "))
    } else {
      if(!length(o$distance) || !o$distance %in% c("euclidean","manhattan","bray")) stop("请明确 distance 为 euclidean、manhattan 或 bray。")
      if(o$distance=="bray") {
        if(any(m<0) || any(rowSums(m)==0)) stop("Bray-Curtis 需非负矩阵，空样本需先核对。")
        dis <- as.dist(as.matrix(dist(m,"manhattan"))/outer(rowSums(m),rowSums(m),"+"))
      } else dis <- dist(m,method=o$distance)
      if(a=="nmds") {
        if(nrow(m)<5 || any(dis<=0)) stop("NMDS 需更多样本且不能有零距离。")
        ord <- MASS::isoMDS(dis,k=2,trace=FALSE)
        xy <- ord$points; axes <- c("NMDS1","NMDS2")
        note <- sprintf("MASS isoMDS，单次经典尺度初值，%s，stress %.3f%%。",o$distance,ord$stress)
      } else {
        ord <- cmdscale(dis,k=2,eig=TRUE); xy <- ord$points; axes <- c("PCo1","PCo2")
        if(ncol(xy)<2) stop("正特征轴不足。")
        note <- sprintf("PCoA，%s，负特征值总量 %.4g。",o$distance,sum(abs(ord$eig[ord$eig<0])))
      }
    }
    z <- data.frame(id=ids,x=xy[,1],y=xy[,2],group=g)
    p <- ggplot(z,aes(x,y))+geom_vline(xintercept=0,linetype=2,linewidth=.3,colour="grey55")+
      geom_hline(yintercept=0,linetype=2,linewidth=.3,colour="grey55")+
      geom_point(aes(fill=group),shape=21,stroke=.25,size=2.6,colour="white")+
      scale_fill_manual(values=col,name=f$group)+labs(x=axes[1],y=axes[2])+coord_equal()
    if(!length(f$group)) p <- p+guides(fill="none")
    if(a=="nmds") p <- p+labs(caption=note)
    return(list(plot=p,values=z,note=note))
  }
  if(a %in% c("corr","mantel")) {
    method <- match.arg(o$method %||% "spearman",c("spearman","pearson","kendall"))
    if(nrow(m)<3 || any(apply(m,2,sd)==0)) stop("相关矩阵需要至少三行和非常数列。")
    rho <- cor(m,method=method); n <- ncol(m)
    z <- expand.grid(i=seq_len(n),j=seq_len(n)); z$r <- as.vector(rho)
    z$row <- colnames(m)[z$i]; z$column <- colnames(m)[z$j]; z$n <- nrow(m)
    z$x <- z$j; z$y <- n+1-z$i
    lower <- s$ref==49 || a=="mantel"
    if(lower) z <- z[z$i>z$j,]
    p <- ggplot(z,aes(x,y))+
      scale_fill_gradientn(colours=col,limits=c(-1,1),name=paste(method,"r"),breaks=seq(-1,1,.5))+
      scale_x_continuous(breaks=seq_len(n),labels=colnames(m),expand=expansion(add=.55))+
      scale_y_continuous(breaks=seq_len(n),labels=rev(colnames(m)),expand=expansion(add=.55))
    if(s$ref==50 && a!="mantel") p <- p+geom_tile(colour="#2C333A",fill="white",linewidth=.3)+
      geom_point(aes(size=abs(r),fill=r),shape=22,stroke=0)+scale_size_area(max_size=min(10,105/n),guide="none")
    else {
      p <- p+geom_tile(aes(fill=r),colour="white",linewidth=.22)
      if(n<=12) p <- p+geom_text(aes(label=sprintf("%.2f",r)),
        colour=ifelse(abs(z$r)>.61,"white","#142330"),size=min(3.5,32/n),family=s$family)
    }
    note <- sprintf("%s，完整观测 n = %d，颜色范围固定为 −1 到 1。未添加相关检验星号。",method,nrow(m))
    if(s$ref==50 && a=="corr") note <- c(note,"方点面积与相关系数绝对值成正比，负红正蓝，重新以 0 为中点。")
    if(a=="mantel") {
      l <- o$links
      if(!is.data.frame(l) || !all(c("variable","target","r","p") %in% names(l)) ||
        anyNA(l) || any(!l$variable %in% colnames(m)) || !is.numeric(l$r) || !is.numeric(l$p) ||
        any(abs(l$r)>1 | l$p<0 | l$p>1)) stop("需经过核验的 Mantel 结果表 variable,target,r,p。")
      l$x <- match(l$variable,colnames(m)); l$y <- n+1-l$x
      keys <- unique(l$target)
      l$tx <- n+1.1
      l$ty <- seq(n, max(1,n*.55),length.out=length(keys))[match(l$target,keys)]
      l$level <- cut(l$p,c(-Inf,.01,.05,Inf),right=FALSE,labels=c("< 0.01","0.01–<0.05","≥ 0.05"))
      l$width <- cut(abs(l$r),c(-Inf,.2,.4,Inf),right=FALSE,labels=c("< 0.2","0.2–<0.4","≥ 0.4"))
      l$sign <- ifelse(l$r<0,"负","非负")
      p <- p+geom_curve(data=l,aes(xend=tx,yend=ty,colour=level,linewidth=width,linetype=sign),curvature=-.16)+
        geom_point(data=l,shape=21,fill="#FF0000",colour="blue",size=2)+
        geom_text(data=l[!duplicated(l$target),],aes(tx,ty,label=target),hjust=0,family=s$family,size=3.1)+
        expand_limits(x=n+1.4+max(nchar(keys,type="width"))*.14)+
        scale_colour_manual(values=setNames(s$links,c("< 0.01","0.01–<0.05","≥ 0.05")),name="Mantel p")+
        scale_linewidth_manual(values=c("< 0.2"=.25,"0.2–<0.4"=.58,"≥ 0.4"=.92),name="|r|")+
        scale_linetype_manual(values=c("负"=2,"非负"=1),name="方向")
      note <- c(note,"连线来自外部已核验的 Mantel 结果，未在此执行置换。")
    }
    p <- p+coord_fixed()+theme(axis.text.x=element_text(angle=50,hjust=1,vjust=1),
      axis.line=element_blank(),axis.ticks=element_blank(),panel.grid=element_blank())+labs(x=NULL,y=NULL)
  } else {
    if(anyDuplicated(ids)) stop("行标签需唯一，请提供唯一观测编号。")
    rownames(m) <- ids
    if(isTRUE(o$standardize)) {
      if(any(apply(m,2,sd)==0)) stop("常数列不能标准化。")
      m <- scale(m); note <- "列标准化至均值 0、样本标准差 1。"
    }
    if(isTRUE(o$cluster)) {
      if(nrow(m)<2) stop("行聚类至少需要两行。")
      rr <- hclust(dist(m),method="complete")$order; cc <- hclust(dist(t(m)),method="complete")$order
      m <- m[rr,cc,drop=FALSE]; g <- g[rr]
      note <- c(note,"按行列欧氏距离、完全连接层次聚类排序，不绘制树。")
    }
    z <- expand.grid(row=rownames(m),variable=colnames(m),stringsAsFactors=FALSE)
    z$value <- as.vector(m); z$x <- match(z$variable,colnames(m)); z$y <- nrow(m)+1-match(z$row,rownames(m))
    rg <- range(m)
    if(prod(rg)<0) rg <- c(-1,1)*max(abs(rg))
    p <- ggplot(z,aes(x,y))+geom_tile(aes(fill=value),colour="white",linewidth=.25)+
      scale_fill_gradientn(colours=col,limits=rg,name=if(isTRUE(o$standardize)) "Z" else "值")
    if(a=="annotated") {
      if(!length(f$group)) stop("注释热图需指定 group 行注释。")
      side <- data.frame(x=0,y=nrow(m):1,group=g)
      p <- p+geom_point(data=side,aes(colour=group),shape=15,size=min(4,88/nrow(m)))+
        scale_colour_manual(values=s$annotation,name=f$group)
      note <- c(note,"最左侧方点为实验组注释。")
    }
    if(a=="polar") {
      p <- p+coord_polar(theta="x")+scale_y_continuous(limits=c(-nrow(m)*.5,nrow(m)+.6),breaks=NULL)+
          scale_x_continuous(breaks=seq_len(ncol(m)),labels=colnames(m),limits=c(0,ncol(m)+1),expand=expansion(add=0))
      if(nrow(m)<=11 && ncol(m)<=10 && max(nchar(rownames(m),type="width"))<=5)
        p <- p+annotate("text",x=0,y=seq_len(nrow(m)),label=rev(rownames(m)),size=2.85,family=s$family)
      else p <- p+labs(caption="从外向内按 values.csv 中的行顺序排列。")
      note <- c(note,"由外到内的行顺序见 values.csv。")
    } else p <- p+scale_x_continuous(breaks=seq_len(ncol(m)),labels=colnames(m),expand=expansion(add=.53))+
      scale_y_continuous(breaks=seq_len(nrow(m)),labels=rev(rownames(m)),expand=expansion(add=.51))+
      theme(axis.text.x=element_text(angle=50,hjust=1,vjust=1))
    if(nrow(m)>32) {p <- p+theme(axis.text.y=element_blank());note <- c(note,"行数多，标签见 values.csv。")}
    p <- p+theme(axis.line=element_blank(),axis.ticks=element_blank(),panel.grid=element_blank())+labs(x=NULL,y=NULL)
  }
  list(plot=p,values=z,note=note)
}

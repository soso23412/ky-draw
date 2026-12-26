# 按每行的完整成员模式计数。显示前 k 个，CSV 保留全部模式和总数。
ky_upset <- function(d,s) {
  f <- s$fields; col <- s$colors
  if(length(f$cols)<2 || (length(f$id) && anyDuplicated(d[[f$id]]))) stop("至少两个集合，每个元素只能有一行。")
  m <- sapply(d[f$cols],function(x) if(is.logical(x)) as.integer(x) else match(as.character(x),c("0","1"))-1L)
  if(is.null(dim(m))) m <- matrix(m,nrow=nrow(d),dimnames=list(NULL,f$cols))
  if(anyNA(m)) stop("成员关系仅允许 0/1 或 TRUE/FALSE。")
  nm <- f$cols; r <- ncol(m)
  key <- apply(m,1,paste0,collapse="")
  tab <- sort(table(key),decreasing=TRUE)
  patterns <- do.call(rbind,strsplit(names(tab),"",fixed=TRUE))=="1"
  colnames(patterns) <- nm
  res <- data.frame(pattern=names(tab),count=as.integer(tab),patterns,check.names=FALSE)
  use <- which(rowSums(patterns)>0)
  if(!length(use)) stop("没有非空交集。")
  take <- head(use,s$opt$top %||% 15L)
  b <- patterns[take,,drop=FALSE]; k <- nrow(b)
  v <- data.frame(x=seq_len(k),n=as.numeric(tab[take]),shared=rowSums(b)==r)
  v$fill <- ifelse(v$shared,col[3],col[1])
  # 上方计数与下方点阵使用同一列坐标，左侧专用条带显示集合总数。
  hm <- max(v$n); step <- hm/max(5,r+1); w <- max(4,k*.39)
  set <- data.frame(y=-seq_len(r)*step,label=nm,n=colSums(m))
  set$left <- -w*.52-set$n/max(set$n)*w*.72
  pts <- expand.grid(x=seq_len(k),i=seq_len(r))
  pts$y <- -step*pts$i
  pts$fill <- ifelse(as.vector(b),ifelse(v$shared[pts$x],col[3],"#333A3F"),"#DFE3E5")
  seg <- data.frame(x=seq_len(k),bot=-step*apply(b,1,function(x)max(which(x))),
    top=-step*apply(b,1,function(x)min(which(x))),c=ifelse(v$shared,col[3],"#333A3F"))
  ticks <- pretty(c(0,hm),4); ticks <- ticks[ticks>=0 & ticks<=hm]
  p <- ggplot()+
    geom_rect(data=set[seq(2,r,by=2),,drop=FALSE],aes(ymin=y-step*.49,ymax=y+step*.49),
      xmin=.5,xmax=k+.5,fill="#F4F6F7")+
    geom_segment(data=data.frame(y=ticks),aes(y=y,yend=y),x=.5,xend=k+.5,colour="#E3E7E9",linewidth=.32)+
    geom_text(data=data.frame(y=ticks),aes(y=y,label=y),x=.27,hjust=1,size=3.1,family=s$family)+
    geom_rect(data=v,aes(xmin=x-.31,xmax=x+.31,ymin=0,ymax=n,fill=fill))+
    geom_text(data=v,aes(x=x,y=n,label=n,colour=fill),vjust=-.55,size=3.25,family=s$family)+
    geom_rect(data=set,aes(xmin=left,ymin=y-.28*step,ymax=y+.28*step),xmax=-w*.52,fill=col[2])+
    geom_text(data=set,aes(x=left,y=y,label=n),nudge_x=-.12,hjust=1,size=3.1,family=s$family)+
    geom_text(data=set,aes(y=y,label=label),x=.27,hjust=1,size=3.2,family=s$family)+
    geom_segment(data=seg,aes(x=x,xend=x,y=bot,yend=top,colour=c),linewidth=.87)+
    geom_point(data=pts,aes(x=x,y=y,colour=fill),size=3.45)+
    annotate("text",x=-w*.88,y=-step*.12,label="集合大小",size=3.3,family=s$family)+
    annotate("text",x=-w*.85,y=.92*hm,label="交集计数",size=3.4,family=s$family)+
    scale_colour_identity()+scale_fill_identity()+expand_limits(x=-w*1.42,y=hm*1.11)+
    theme(axis.line=element_blank(),axis.title=element_blank(),axis.text=element_blank(),
          axis.ticks=element_blank(),panel.grid=element_blank())
  note <- sprintf("共 %d 个元素，不属任一集合 %d 个。按互斥组合显示 %d/%d 个非空交集。%s",
    nrow(d),sum(rowSums(m)==0),k,length(use),if(any(v$shared)) "绿色为所有集合共有。" else "")
  list(plot=p+labs(x=NULL,y=NULL,caption=note),values=res,note=c(note,paste(nm,colSums(m),collapse="，")))
}

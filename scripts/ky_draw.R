if(.Platform$OS.type=="windows" && !l10n_info()[["UTF-8"]]) invisible(Sys.setlocale("LC_ALL",".UTF-8"))
# 可 source 的入口，或用 Rscript ky_draw.R 文件 输出目录 [目的] [样式编号] [色板编号]
.ky_src <- if(sys.nframe()>0) sys.frame(1)$ofile else sub("^--file=","",grep("^--file=",commandArgs(),value=TRUE)[1])
.ky_base <- dirname(dirname(normalizePath(.ky_src,winslash="/",mustWork=TRUE)))
.ky_load <- function(n) source(file.path(.ky_base,"scripts",paste0(n,".R")),local=parent.frame(),encoding="UTF-8")
for(.ky_n in c("runtime","inspect_data","palettes","theme_ky_draw","export_plot",
              "plot_templates","volcano","matrix","intersections","special")) .ky_load(.ky_n)
ky_module <- function(chart) {
  if(chart %in% c("volcano","multi_volcano")) return(c("volcano","ky_volcano"))
  if(chart=="upset") return(c("intersections","ky_upset"))
  if(chart %in% c("pca","pcoa","nmds","corr","mantel","heatmap","annotated","polar")) return(c("matrix","ky_matrix"))
  if(chart %in% c("sankey","network","circos","swimmer","survival","manhattan","rose","mosaic")) return(c("special","ky_special"))
  c("plot_templates","ky_basic")
}
ky_standalone <- function(d,s,target) {
  # 只嵌入绘图使用的列，保留精度、因子顺序和日期类型。无需原文件或 Skill。
  files <- c("runtime","theme_ky_draw",ky_module(s$chart)[1],"export_plot")
  txt <- unlist(lapply(files,function(n) readLines(file.path(.ky_base,"scripts",paste0(n,".R")),encoding="UTF-8",warn=FALSE)))
  literal <- function(x) capture.output(dput(x,control=c("keepNA","keepInteger","showAttributes","hexNumeric")))
  lines <- c("# UTF-8. Rscript reproduce.R [output-directory]",
    "# 复现此图。需安装 ggplot2，NMDS 另需 MASS，生存曲线另需 survival。",
    "# 脚本末尾内嵌绘图数据，含原始观测，分享前请检查隐私。",txt,
    "# 绘图参数、颜色映射、随机种子和版面。", "s <- ",literal(s),
    "# 作图所用数据快照。", "d <- ",literal(d),
    "args <- commandArgs(trailingOnly=TRUE)",
    'out <- if(length(args)) args[1] else "reproduced"',
    'if(.Platform$OS.type!="windows" && s$family=="Microsoft YaHei") s$family <- ky_font()',
    "result <- ky_make(d,s)",
    "ky_export(result$plot,out,s$width,s$height,s$dpi,s$formats,s$family)",
    'write.csv(result$values,file.path(out,"values.csv"),row.names=FALSE,fileEncoding="UTF-8")')
  writeLines(enc2utf8(lines),target,useBytes=TRUE)
}
ky_draw <- function(data,out="ky-output",goal="auto",chart=NULL,fields=NULL,ref=NULL,palette=NULL,
                    project=file.path(getwd(),"ky-groups.csv"),title=NULL,subtitle=NULL,
                    opt=list(),width=NULL,height=NULL,dpi=600,formats=c("png","pdf"),family=ky_font(),
                    base_size=11,seed=20261226L,sheet=1,encoding="UTF-8",legend=NULL) {
  d <- if(is.character(data) && length(data)==1) ky_read(data,sheet,encoding) else ky_frame(data)
  if(is.null(chart) && identical(goal,"auto") && length(ref)) {
    goal <- switch(as.character(as.integer(ref)),"35"=,"36"="error","37"="multi_volcano",
        "42"=,"43"="upset","49"=if(is.data.frame(opt$links)) "mantel" else "corr",
        "50"="corr","52"="polar",goal)
  }
  rec <- ky_recommend(d,chart %||% goal)
  a <- chart %||% rec$chart
  if(!length(a) || !a %in% names(ky_defaults)) stop("图型未匹配，请先运行 ky_recommend。")
  if(is.null(fields) && length(rec$questions)) {
    resolved <- switch(a,error=!is.null(opt$interval) && length(rec$fields$low)>0 && length(rec$fields$high)>0,
       nmds=,pcoa=!is.null(opt$distance),survival=isTRUE(opt$event_one),
       mantel=is.data.frame(opt$links),FALSE)
    if(!resolved) stop(paste(rec$questions,collapse="\n"))
  }
  if(!identical(a,rec$chart) || !is.null(fields)) {
    rec$reason <- opt$reason %||% paste("使用明确指定的图型和字段。",if(identical(a,rec$chart)) rec$reason else "")
    rec$alternatives <- setdiff(rec$alternatives,a)
  }
  rec$chart <- a; rec$questions <- character()
  f <- fields %||% rec$fields
  f <- f[lengths(f)>0]
  rec$fields <- f
  if(a=="error" && !length(opt$interval) && length(f$low) && length(f$high) &&
    (grepl("95.*CI|95.*置信",goal,ignore.case=TRUE) || all(grepl("95.*ci|ci.*95",c(f$low,f$high),ignore.case=TRUE)))) opt$interval <- "95% CI"
  need <- switch(a,histogram="x",upset=,pca=,pcoa=,nmds=,corr=,heatmap=,polar=,mantel="cols",
    annotated=c("cols","group"),survival=c("time","event"),swimmer=c("x","y","id"),
    multi_volcano=,manhattan=,stacked=c("x","y","group"),bubble=c("x","y","size"),c("x","y"))
  if(length(setdiff(need,names(f)))) stop("还缺必要字段 ",paste(setdiff(need,names(f)),collapse=", "))
  cn <- unique(unlist(f,use.names=FALSE))
  if(!is.character(cn) || !all(cn %in% names(d))) stop("fields 只能使用真实列名。")
  if(anyDuplicated(f$cols)) stop("矩阵特征列不可重复。")
  src <- d[cn]
  bad <- !complete.cases(src) | Reduce("|",lapply(src,function(x) if(is.numeric(x)) !is.finite(x) else rep(FALSE,length(x))))
  if(any(bad) && (!identical(opt$missing,"complete") || a %in% c("upset","line","area","survival","swimmer") ||
       any(vapply(src,function(x) is.numeric(x) && any(is.infinite(x)),logical(1)))))
    stop(sum(bad)," 行的所选字段缺失或无穷，请核实处理方式。不会自动填补或删除。")
  src <- src[!bad,,drop=FALSE]
  if(!nrow(src)) stop("没有完整观测。")
  module <- ky_module(a)
  default <- unname(ky_defaults[a])
  style <- as.integer(ref %||% switch(a,upset=42,multi_volcano=37,annotated=11,as.integer(substr(default,1,2))))
  if(is.na(style) || !style %in% 1:52) stop("参考图编号应在 1–52。")
  pick <- if(is.null(ref)) default else switch(as.character(style),"36"="35a","37"=if(a=="multi_volcano") "38a" else "37a",
    "38"=if(a=="volcano") "37a" else "38a","42"="43a","51"=if(a=="annotated") "10a" else "51a",ky_id(style))
  id <- palette %||% pick
  grouping <- if(a=="mosaic") f$y else if(a %in% c("box","raincloud","violin","error","bar","stacked","scatter","bubble","line","area",
    "pca","nmds","pcoa","survival","swimmer","sankey","network","circos","rose","multi_volcano")) f$group
  if(!length(grouping) && a %in% c("box","raincloud","violin","error","bar","rose")) grouping <- f$x
  labels <- if(length(grouping)) levels(ky_factor(src[[grouping]]))
  pal <- ky_resolve(id,if(length(labels)) length(labels),a)
  if(length(labels) && pal$type!="categorical") stop("分类映射需使用分类色板，请核对 palette。")
  if(a %in% c("corr","mantel","heatmap","annotated","polar","lollipop") && !pal$type %in% c("continuous","diverging"))
    stop("数值热图及渐变图需要连续或发散色板。")
  if(a=="upset" && !pal$id %in% c("42a","43a")) stop("交集图需用 42a 或 43a，保留三个语义角色。")
  if(a=="volcano" && pal$id!="37a") stop("请使用 37a 保持效应方向色。")
  if(length(labels)) pal <- ky_map(labels,pal,project)
  if(!length(labels) && a %in% c("scatter","line","area","bubble","pca","pcoa","nmds","histogram")) pal$colors <- pal$colors[1]
  more <- character()
  dirs <- links <- anno <- reg <- NULL
  reg <- pal$registry
  if(a %in% c("volcano","multi_volcano")) {
    dirs <- ky_palette(37)
    more <- c(more,paste("方向 37a 下调、上调、背景",paste(dirs,collapse=" "), "其他 #A8B1BA"))
  }
  if(a=="mantel") {
    links <- ky_palette("49b")
    more <- c(more,paste("Mantel 49b",paste(links,collapse=" ")))
  }
  if(a=="annotated") {
    lev <- levels(ky_factor(src[[f$group]]))
    ap <- ky_map(lev,ky_resolve(opt$annotation %||% "11b",length(lev),a),project)
    anno <- ap$colors; reg <- ap$registry
    more <- c(more,paste("注释",ap$id,paste(names(anno),anno,collapse=" ")),ap$note)
  }
  wide <- a %in% c("upset","multi_volcano","manhattan","error")
  square <- a %in% c("corr","heatmap","polar","annotated","network","circos","pca","pcoa","nmds")
  s <- list(chart=a,fields=f,opt=opt,ref=style,colors=pal$colors,directions=dirs,links=links,annotation=anno,
    seed=seed,family=family,base_size=base_size,fn=module[2],title=title,subtitle=subtitle,
    width=width %||% (if(wide) 8.6 else if(a=="mantel") 9.2 else 7),
    height=height %||% (if(square || a=="mantel") 6 else if(a=="upset") 5.6 else 4.8),dpi=dpi,
    formats=formats,legend=legend %||% (if(a %in% c("mantel","heatmap","annotated") || length(labels)>6) "right" else "bottom"))
  result <- ky_make(src,s)
  info <- ky_inspect(d)
  msg <- c(if(any(bad)) "以下摘要基于原始输入。",ky_report(d,rec),paste("映射",paste(names(f),vapply(f,paste,collapse=",",FUN.VALUE=""),sep="=",collapse=" | ")),
    sprintf("参考图 %02d，色板 %s %s（%s）",style,pal$id,pal$name,if(pal$source=="code") "源码" else "图像近似"),
    paste("颜色",paste(if(length(names(pal$colors))) paste0(names(pal$colors),"=") else "",pal$colors,sep="",collapse="  ")),
    pal$note,more,sprintf("纳入绘图 %d 行。",nrow(src)),if(any(bad)) sprintf("按完整记录规则排除 %d 行，详见 missing-rows.csv。",sum(bad)),
    result$note,paste("种子",seed,"|",R.version.string,"| ggplot2",getNamespaceVersion("ggplot2")),
    paste(s$width,"×",s$height,"in /",s$dpi,"dpi /",family))
  ky_export(result$plot,out,s$width,s$height,dpi,formats,family)
  csv <- function(x,n) write.csv(x,file.path(out,n),row.names=FALSE,fileEncoding="UTF-8")
  csv(result$values,"values.csv"); csv(info$variables,"variables.csv")
  if(nrow(info$relations)) csv(info$relations,"relations.csv")
  if(any(bad)) csv(data.frame(input_row=which(bad)),"missing-rows.csv")
  if(length(links)) csv(opt$links,"mantel-links.csv")
  writeLines(enc2utf8(msg),file.path(out,"report.txt"),useBytes=TRUE)
  ky_standalone(src,s,file.path(out,"reproduce.R"))
  if(!is.null(reg) && !is.null(project)) {
    dir.create(dirname(project),recursive=TRUE,showWarnings=FALSE)
    write.csv(reg,project,row.names=FALSE,fileEncoding="UTF-8")
  }
  writeLines(msg)
  invisible(c(result,list(spec=s,rec=rec,report=msg)))
}
if(sys.nframe()==0) {
  args <- commandArgs(trailingOnly=TRUE)
  if(!length(args)) stop("Rscript ky_draw.R INPUT [OUT] [GOAL] [REF] [PALETTE]")
  arg <- function(i,default=NULL) if(length(args)>=i && args[i]!="auto") args[i] else default
  if(identical(arg(2),"--inspect")) {
    d <- ky_read(args[1]); r <- ky_recommend(d,arg(3,"auto")); writeLines(ky_report(d,r)); print(r$fields); print(ky_inspect(d)$variables)
  } else ky_draw(args[1],arg(2,"ky-output"),arg(3,"auto"),ref=arg(4),palette=arg(5))
}

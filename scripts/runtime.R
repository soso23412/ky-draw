# Windows 终端有时隐藏用户包目录。只修改当前 R 进程。
if (.Platform$OS.type=="windows") {
  if(!l10n_info()[["UTF-8"]]) invisible(Sys.setlocale("LC_CTYPE",".UTF-8"))
  v <- paste(R.version$major,strsplit(R.version$minor,".",fixed=TRUE)[[1]][1],sep=".")
  lib <- file.path(Sys.getenv("USERPROFILE"),"AppData","Local","R","win-library",v)
  if(dir.exists(lib)) .libPaths(c(lib,.libPaths()))
}
suppressPackageStartupMessages(library(ggplot2))
`%||%` <- function(a,b) if(is.null(a) || !length(a)) b else a
ky_factor <- function(x) if(is.factor(x)) droplevels(x) else factor(x,levels=unique(x))
ky_make <- function(d,s) {
  set.seed(s$seed)
  out <- get(s$fn, mode="function")(d,s)
  p <- out$plot
  t <- theme_ky_draw(s$base_size,s$family,s$ref,s$legend)
  # 保留模板专用主题，覆盖通用主题中的部分元素。
  if(length(p$theme)) t <- t + p$theme
  p$theme <- t
  # 连续图例也使用矢量矩形，避免默认色条在 PDF 里变成位图。
  if(s$chart %in% c("corr","mantel","heatmap","polar","annotated"))
    p <- p+guides(fill=guide_colourbar(display="rectangles",nbin=180))
  if(s$chart=="lollipop") p <- p+guides(colour=guide_colourbar(display="rectangles",nbin=180))
  if(length(s$title)) p <- p+labs(title=s$title)
  if(length(s$subtitle)) p <- p+labs(subtitle=s$subtitle)
  if(length(s$opt$xlab)) p <- p+labs(x=s$opt$xlab)
  if(length(s$opt$ylab)) p <- p+labs(y=s$opt$ylab)
  if(length(s$opt$caption)) p <- p+labs(caption=s$opt$caption)
  out$plot <- p
  out
}

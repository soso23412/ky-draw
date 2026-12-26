# 直接用向量图形设备输出 PDF/SVG，另绘高分辨率位图。
ky_export <- function(p,out=".",width=7,height=4.8,dpi=600,formats=c("png","pdf"),family=ky_font()) {
  if(!capabilities("cairo")) stop("需要支持 Cairo 的 R 才能可靠导出中文字形。")
  if(!all(c(width,height,dpi)>0) || !all(is.finite(c(width,height,dpi)))) stop("尺寸和分辨率必须为正数。")
  dir.create(out,recursive=TRUE,showWarnings=FALSE)
  one <- function(fmt) {
    path <- file.path(out,if(fmt=="preview") "preview.png" else paste0("figure.",fmt))
    res <- if(fmt=="preview") 155 else dpi
    switch(fmt,
      preview=,png=png(path,width=width,height=height,units="in",res=res,type="cairo",bg="white",family=family),
      pdf=cairo_pdf(path,width=width,height=height,family=family,bg="white",onefile=FALSE),
      svg=svg(path,width=width,height=height,family=family,bg="white"),
      tiff=tiff(path,width=width,height=height,units="in",res=res,type="cairo",compression="lzw",bg="white",family=family),
      stop("格式仅支持 png pdf svg tiff。"))
    on.exit(dev.off())
    print(p)
  }
  invisible(lapply(unique(c("preview",tolower(formats))),one))
}

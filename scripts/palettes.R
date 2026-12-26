if(.Platform$OS.type=="windows" && !l10n_info()[["UTF-8"]]) invisible(Sys.setlocale("LC_CTYPE",".UTF-8"))
# 可独立 source。只读取精简索引，不依赖 JSON 包，也不扫描原图。
.ky_dir <- if (exists(".ky_base")) .ky_base else {
  src <- tryCatch(sys.frame(1)$ofile, error=function(e) NULL)
  if (is.null(src)) src <- sub("^--file=", "", grep("^--file=",commandArgs(),value=TRUE)[1])
  dirname(dirname(normalizePath(src, winslash="/")))
}
ky_index <- function() read.delim(file.path(.ky_dir,"references","palette-index.tsv"),
    colClasses="character", check.names=FALSE, quote="", comment.char="", fileEncoding="UTF-8", na.strings=character())
ky_id <- function(id) {
  id <- as.character(id)
  if (grepl("^[0-9]+$",id)) sprintf("%02da",as.integer(id)) else id
}
ky_defaults <- c(raincloud="27a",violin="27a",box="26a",bar="44a",stacked="20a",error="35a",
  lollipop="16a",scatter="15a",bubble="15a",line="25a",area="24a",histogram="15a",pca="05a",
  pcoa="03a",nmds="04a",volcano="37a",multi_volcano="38a",manhattan="39a",survival="06a",
  swimmer="40a",upset="43a",corr="49a",heatmap="10a",mantel="49a",annotated="10a",
  polar="52a",sankey="28a",network="48a",circos="47a",rose="23a",mosaic="32a")
ky_resolve <- function(id,n=NULL,chart=NULL) {
  tb <- ky_index()
  k <- match(ky_id(id),tb$id)
  if (is.na(k)) stop("色板编号不存在，请查 palette-index.tsv。")
  if (tb$charts[k]=="") stop("该页面只有装饰色，不能直接作为数据色板。")
  getcols <- function(i) strsplit(tb$colors[i]," ",fixed=TRUE)[[1]]
  v <- getcols(k)
  note <- character()
  if (!is.null(n)) {
    if (length(n)!=1 || !is.finite(n) || n<1 || n!=as.integer(n)) stop("色数必须为正整数。")
    if (tb$type[k] %in% c("diverging","continuous")) {
      if(n!=length(v)) v <- grDevices::colorRampPalette(v,space="Lab")(n)
    } else {
      if (n>length(v) && tb$type[k]=="accent") stop("语义色不可循环分配，请另选分类色板。")
      if (n>length(v)) {
        cap <- lengths(strsplit(tb$colors," ",fixed=TRUE))
        candidates <- which(tb$type=="categorical" & cap>=n & nzchar(tb$charts) &
          !grepl("#FFFFF[E-F]",tb$colors) & !tb$id %in% c("51b","41b","40a","51c","39a"))
        if(length(candidates)) {
          same <- if(length(chart)) grepl(paste0("(^| )",chart,"( |$)"),tb$charts) else rep(FALSE,nrow(tb))
          j <- candidates[order(!same[candidates],tb$id[candidates]!="38a",cap[candidates])[1]]
          note <- sprintf("%s 容量不足，改用原图 %s。",tb$id[k],tb$id[j])
          k <- j
          v <- getcols(k)
        } else {
          v <- c(v,grDevices::hcl.colors(n-length(v),"Dark 3"))
          note <- sprintf("原色板容量不足，后 %d 色为 HCL 扩展，建议分面或结合形状。",n-cap[k])
        }
      }
      v <- v[seq_len(n)]
    }
  }
  list(id=tb$id[k],colors=v,type=tb$type[k],source=tb$source[k],name=tb$name[k],note=note)
}
ky_palette <- function(id,n=NULL) {
  if(is.null(n)) {
    tab <- ky_index()
    z <- match(ky_id(id),tab$id)
    if (is.na(z)) stop("未知色板。")
    return(strsplit(tab$colors[z]," ",fixed=TRUE)[[1]])
  }
  a <- ky_resolve(id,n)
  if (length(a$note)) message(a$note)
  a$colors
}
# 实验组映射按项目保存在易检查的 CSV 中，先复用已知标签，再分配未使用颜色。
ky_map <- function(labels,pal,project=NULL) {
  labels <- as.character(labels)
  prior <- data.frame(group=character(),hex=character(),palette=character())
  if(!is.null(project) && file.exists(project)) {
    prior <- read.csv(project,colClasses="character",na.strings=character(),fileEncoding="UTF-8")
    if(!identical(names(prior),c("group","hex","palette")) || anyDuplicated(prior$group) ||
       any(!grepl("^#[0-9A-Fa-f]{6}([0-9A-Fa-f]{2})?$",prior$hex))) stop("项目色表无效，请核对 group,hex,palette。")
  }
  ix <- match(labels,prior$group)
  fresh <- labels[is.na(ix)]
  original <- ky_palette(pal$id)
  pool <- unique(c(pal$colors,original))
  free <- setdiff(pool,prior$hex)
  src <- ifelse(free %in% original,pal$id,"HCL")
  if (length(free)<length(fresh)) {
    extra <- setdiff(ky_palette(38),c(free,prior$hex))
    src <- c(src,rep("38a",length(extra)))
    free <- c(free,extra)
    if(length(extra)) pal$note <- c(pal$note,"保留项目内已有映射，补用 38a。")
  }
  if (length(free)<length(fresh)) {
    extra <- setdiff(grDevices::hcl.colors(max(36L,2L*(nrow(prior)+length(fresh))),"Dark 3"),c(prior$hex,free))
    src <- c(src,rep("HCL",length(extra)))
    free <- c(free,extra)
    pal$note <- c(pal$note,"项目已占用原色，新增 HCL 扩展色。")
  }
  if (length(free)<length(fresh)) stop("可辨颜色不足，请分面或提供项目映射。")
  if(length(fresh)) prior <- rbind(prior,data.frame(group=fresh,hex=free[seq_along(fresh)],palette=src[seq_along(fresh)]))
  sub <- prior[match(labels,prior$group),]
  if(anyDuplicated(sub$hex)) stop("项目色表中同图有重色，请核对 ky-groups.csv。")
  pal$colors <- setNames(sub$hex,labels)
  if (any(!is.na(ix))) pal$note <- c(pal$note,paste("沿用项目颜色，来源",paste(unique(sub$palette),collapse=" / ")))
  pal$registry <- if (!is.null(project) && length(fresh)) prior else NULL
  pal
}

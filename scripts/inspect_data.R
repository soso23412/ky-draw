# UTF-8。所有探查和推荐都只读，不替换观测、不做推断检验。
ky_frame <- function(d) {
  if (is.matrix(d)) d <- as.data.frame(d, optional = FALSE, stringsAsFactors = FALSE)
  if (!is.data.frame(d) || !nrow(d) || !ncol(d))
    stop("需要有观测值和列名的二维数据框或矩阵。")
  if (anyNA(names(d)) || any(!nzchar(trimws(names(d)))) || anyDuplicated(names(d)))
    stop("列名存在空值或重复，请明确各列含义后重命名。")
  if (any(vapply(d, function(x) is.list(x) || !is.null(dim(x)), logical(1))))
    stop("包含嵌套列，请先按研究单位展开，并确认重复测量关系。")
  as.data.frame(d, check.names = FALSE, stringsAsFactors = FALSE)
}

ky_key <- function(x) tolower(gsub("[[:space:][:punct:]]+", "", x))
ky_id_pattern <- "^(id|uid|编号|序号|编码|样本名|样本|对象|受试者|患者|个体|病人|参与者|donor|patient|subject|individual|participant|sample|specimen|animal|mouse|pair|配对|donorid|barcode|条形码)(id|no|name|编号|号|代码)?$"

ky_read <- function(path, sheet = 1, encoding = "UTF-8") {
  if (!file.exists(path)) stop("找不到数据文件：", path)
  ext <- tolower(tools::file_ext(path))
  if (ext == "rds") return(ky_frame(readRDS(path)))
  if (ext %in% c("xls","xlsx")) {
    if (!requireNamespace("readxl", quietly = TRUE)) stop("读取 Excel 需要安装 readxl。")
    # 混合类型列不能因前若干行的类型猜测而丢失后续值。
    d <- readxl::read_excel(path, sheet = sheet, .name_repair = "minimal", guess_max = 1048576)
    return(ky_frame(d))
  }
  if (!ext %in% c("csv","tsv","txt")) stop("支持 CSV、TSV、制表符 TXT、XLS、XLSX 或二维 RDS。")
  d <- withCallingHandlers(utils::read.table(path, header = TRUE, sep = if (ext == "csv") "," else "\t",
       row.names = NULL, quote = '"', check.names = FALSE, fileEncoding = encoding,
       colClasses = "character", comment.char = "", fill = FALSE, na.strings = c("", "NA")),
       warning=function(w) {
         if (grepl("invalid input|输入.*无效|无效.*输入|invalid multibyte|无效.*字节|embedded nul",conditionMessage(w),ignore.case=TRUE))
           stop("文件可能编码不符或包含非法字节，停止读取以免丢行。请核对 encoding。")
       })
  names(d) <- sub("^\ufeff","", names(d))
  for (nm in names(d)) {
    x <- d[[nm]]
    ok <- x[!is.na(x)]
    if (!length(ok) || grepl(ky_id_pattern, ky_key(nm))) next
    if (all(toupper(ok) %in% c("TRUE","FALSE"))) {
      d[[nm]] <- as.logical(toupper(x))
    } else if (all(grepl("^[0-9]{4}[-/][0-9]{1,2}[-/][0-9]{1,2}$", ok))) {
      date <- as.Date(gsub("/", "-", x), format = "%Y-%m-%d")
      if (sum(!is.na(date)) == length(ok)) d[[nm]] <- date
    } else if (!any(grepl("^0[0-9]+$",ok))) {
      # 不自动把 T/F 代码转成逻辑值，不把前导零的标识符转成整数。
      precision <- if (any(grepl("^[+-]?[0-9]{16,}$",ok))) "no.loss" else "allow.loss"
      z <- utils::type.convert(x, as.is = TRUE, numerals = precision)
      if (is.numeric(z)) d[[nm]] <- z
    }
  }
  ky_frame(d)
}

# 用户明确指定图型时优先沿用；自然语言匹配只作提示，由调用者核对领域语义。
ky_intent <- function(goal) {
  q <- tolower(trimws(goal))
  if (q %in% c("auto","自动","")) return("auto")
  rules <- c(multi_volcano="multi.?volcano|多(组别?|比较).*火山",volcano="volcano|火山|差异表达",
    manhattan="manhattan|曼哈顿|gwas",survival="survival|kaplan|生存曲线|生存分析",
    swimmer="swimmer|游泳图",upset="upset|venn|intersection|交集|韦恩|维恩",
    sankey="sankey|桑基",network="network|网络",circos="circos|圈图",mosaic="mosaic|马赛克",rose="rose|玫瑰图",
    mantel="mantel|曼特尔",annotated="annotated|注释热图|综合热图",polar="polar|极坐标热图|环形热图",
    nmds="nmds|非度量",pcoa="pcoa|主坐标",pca="pca|主成分|样本结构|样本分离|降维|ordination",
    corr="^corr$|correlation heat|相关(性)?(热图|矩阵)|多变量相关",heatmap="heatmap|聚类热图|热图",
    raincloud="raincloud|云雨",violin="violin|小提琴",box="box|箱[线形式]",histogram="histogram|直方",
    error="error|interval|误差(点|线)|置信区间|区间估计",bubble="bubble|气泡",scatter="scatter|散点|回归",
    area="area|面积图",line="^line$|trend|time[ -]?series|趋势|时间变化|折线|时序|时间序列",
    stacked="stacked|堆积|堆叠",lollipop="lollipop|棒棒糖",bar="^bar$|bar chart|柱状|条形",
    relationship="相关|关系|association|relationship|correlation",distribution="比较|分布|distribution|compare")
  hit <- names(rules)[vapply(rules, function(p) grepl(p,q,perl=TRUE),logical(1))]
  if(length(hit)) hit[1] else "auto"
}

ky_recommend <- function(d, goal = "auto") {
  d <- ky_frame(d)
  s <- ky_inspect(d)
  want <- ky_intent(goal)
  key <- ky_key(names(d))
  first <- function(z) head(z,1L)
  named <- function(regex, pool=names(d)) intersect(names(d)[grepl(regex,key,perl=TRUE)],pool)
  val <- s$measure
  feat <- s$variable_cols
  group <- first(c(s$explicit_groups, setdiff(names(s$groups),s$binary)))
  label <- first(s$labels)
  sid <- s$id
  tm <- first(s$time)
  axis <- first(c(group,setdiff(s$categorical,s$binary),label,sid))
  questions <- character()
  ask <- function(x) questions <<- unique(c(questions,x))
  make <- function(chart, reason, alternatives=character(), ...) {
    fields <- list(...)
    fields <- fields[lengths(fields)>0]
    mapped <- s$variables$name %in% unlist(fields)
    if (any(s$variables$n[mapped]==0))
      ask("所选字段存在整列缺失，请核对数据范围和字段。")
    if (any(s$variables$infinite[mapped]>0))
      ask("所选字段包含无穷值，原始含义和展示规则是什么？")
    list(chart=chart,reason=reason,alternatives=head(setdiff(alternatives,chart),2L),
         fields=fields,questions=questions)
  }
  # 效应量、显著性和区间的定义不能由数值范围决定。
  fc <- first(named("^(avg|mean)?(log2fc|log2foldchange|log2ratio|log2倍数变化|log2差异倍数)$",val))
  fc_other <- first(named("^(avg|mean)?(logfc|lfc|fc|foldchange|倍数变化)$",val))
  p_adj <- named("^(adjpval|adjpvalue|adjp|pvaladj|pvalueadj|padj|padjust|padjusted|adjustedp|adjustedpvalue|pvalueadjusted|qval|qvalue|fdr|校正后?p值|调整后?p值|校正显著性)$",val)
  p_raw <- named("^(p|pval|pvalue|p值|显著性p值)$",val)
  pv <- first(c(p_adj,p_raw))
  center <- first(named("^(effect|estimate|est|value|mean|average|median|coef|coefficient|估计值?|点估计|效应值|效应量|均数|均值|平均值|中位数|数值)$",val))
  low <- first(named("^(ci|conf|95ci|ci95|95|置信区间|95置信区间)?(lcl|low|lower|lwr|下限|下界)(95|ci|ci95)?$",val))
  high <- first(named("^(ci|conf|95ci|ci95|95|置信区间|95置信区间)?(ucl|high|upper|upr|上限|上界)(95|ci|ci95)?$",val))
  err <- first(named("^(sd|se|sem|stderr|standarderror|error|标准差|标准误|误差)$",val))
  chr <- first(named("^(chr|chrom|chromosome|染色体|染色体号)$"))
  pos <- first(named("^(pos|position|bp|basepair|位置|坐标|碱基位置)$",val))
  event <- first(named("^(event|status|dead|death|事件|结局|状态|生存状态|事件状态)$"))
  survtime <- first(c(named("^(survivaltime|os|pfs|duration|生存时间|随访时间|生存期)$",val),tm))
  if (want=="auto") {
    want <- if (length(chr) && length(pos) && length(pv)) "manhattan" else
      if ((length(fc) || length(fc_other)) && length(pv)) "volcano" else
      if ((length(center) && length(err)) || (length(low) && length(high))) "error" else
      if (length(event) && length(survtime)) "survival" else
      if (length(s$binary)>=2 && !length(setdiff(val,s$binary))) "upset" else
      if (length(tm) && length(val)) "line" else
      if (length(center) && length(setdiff(axis,sid)) && !length(setdiff(val,c(center,named("^(n|样本量|count)$"))))) "distribution" else
      if (length(val)>=2L) "relationship" else
      if (length(setdiff(axis,sid))) "distribution" else "histogram"
  }
  if (want %in% c("volcano","multi_volcano","manhattan")) {
    if (!length(pv)) ask("哪一列提供未取对数的 P 值或校正后显著性值？")
    else {
      p <- d[[pv]]
      if (!any(is.finite(p)) || any(p<=0 | p>1,na.rm=TRUE))
        ask("显著性字段存在零、越界或没有有效值，请核对精度与原始定义，不能擅加伪计数。")
    }
    if (want=="manhattan") {
      if (!length(chr) || !length(pos)) ask("哪些字段表示染色体和该染色体内的位置？")
      return(make("manhattan","按染色体和坐标展示关联强度。",x=pos,y=pv,group=chr,label=label))
    }
    if (!length(fc)) ask("哪一列是有方向的 log2 倍数变化？请确认变换底数和比较方向。")
    contrast <- first(s$explicit_groups)
    multi <- want=="multi_volcano" || (length(contrast) && length(unique(stats::na.omit(d[[contrast]])))>1)
    if (multi && !length(contrast)) ask("哪一列标识每个比较或细胞群？")
    return(make(if(multi) "multi_volcano" else "volcano","同时有方向性效应与显著性信息时，可区分变化幅度和证据强度。", "scatter",
                x=fc,y=pv,group=if(multi) contrast,label=label))
  }
  if (want=="error") {
    if (!length(center)) center <- first(setdiff(val,c(low,high,err,named("^(n|样本量|count)$"))))
    if (!length(center) || !length(axis)) ask("哪些字段对应点估计及其项目名称或分组？")
    if (!length(low) || !length(high)) ask("需上下界，或确认误差列含义及展示方式（如均值 ± SD、± SE 或指定置信区间）。")
    else if (!all(grepl("95",ky_key(c(low,high)))) && !grepl("95",goal))
      ask("上下界是哪个水平的置信区间、SD、SE，还是其他范围？")
    if (length(low) && length(high) && any(d[[low]]>d[[high]],na.rm=TRUE)) ask("存在下界大于上界的记录，请核对区间字段。")
    term <- first(named("^(term|item|parameter|variable|outcome|项目|条目|变量|因子|参数|指标)$"))
    subgroup <- NULL
    if(length(term) && length(s$explicit_groups) && term!=group) {
      axis <- term
      subgroup <- group
    }
    return(make("error","以点和区间直接展示估计量及其已定义的不确定性。",x=axis,y=center,low=low,high=high,group=subgroup))
  }
  if (want=="survival") {
    if (!length(survtime) || !length(event)) ask("请指出随访时长和事件字段。")
    ask("请确认时间起点与单位、事件及删失编码，并说明是否存在竞争风险或延迟入组。")
    return(make("survival","在事件定义及删失机制明确时展示随时间变化的生存概率。",time=survtime,event=event,group=first(s$explicit_groups),id=sid))
  }
  if (want %in% c("sankey","network","circos","swimmer","mosaic","rose")) {
    size <- first(named("^(size|weight|value|freq|frequency|count|flow|n|数量|流量|频数|权重|计数)$",val))
    if (want=="swimmer") {
      x <- first(named("^(start|begin|from|starttime|起始|起始时间|开始|开始时间)$"))
      y <- first(named("^(end|stop|to|endtime|结束|结束时间|终止时间)$"))
      when <- first(named("^(eventtime|事件时间|事件时点)$"))
      if (!length(sid) || !length(x) || !length(y)) ask("请指出个体编号及各时间段的起止字段。")
      return(make(want,"按个体排列起止区间，可在时间轴上叠加事件。",id=sid,x=x,y=y,group=first(s$explicit_groups),time=when,event=if(length(when)) event))
    }
    if (want=="rose") {
      x <- first(c(tm,axis))
      if (!length(x) || !length(val)) ask("请指出有序类别及非负数值列。")
      return(make(want,"按有意义的周期顺序比较非负量。","bar",x=x,y=first(c(size,val)),group=first(setdiff(s$explicit_groups,x))))
    }
    if (want=="mosaic") {
      xy <- s$categorical
      if (length(xy)!=2L || (length(val) && !length(size))) ask("哪两列是分类变量？每行是一条观测，还是另有频数列？")
      return(make(want,"用矩形面积表示交叉分类频数。","stacked",x=first(xy),y=first(xy[-1]),size=size))
    }
    x <- first(named("^(source|from|origin|node1|发送方|起点|源|来源|源节点)$"))
    y <- first(named("^(target|to|destination|node2|接收方|终点|目标|去向|目标节点)$"))
    if (!length(x) || !length(y) || (length(setdiff(val,c(x,y))) && !length(size)))
      ask("请确认连接两端和权重，或说明是否每行一条等权连接。")
    return(make(want,if(want=="sankey") "以带宽展示两端的非负流量。" else "以连接关系显示节点之间的已有联系。",
                x=x,y=y,size=size,group=first(s$explicit_groups)))
  }
  if (want=="upset") {
    sid <- first(c(sid,named("^(element|item|元素|条目)(id|编号)?$"),label))
    if (length(s$binary)<2) ask("请指出集合成员列及其编码，或提供元素与集合的对应关系。")
    if (anyNA(d[s$binary])) ask("集合成员列有缺失，未知成员关系应如何处理？")
    if (length(sid) && anyDuplicated(d[[sid]])) ask("同一编号有多行，如何界定集合元素和合并重复记录？")
    return(make("upset","二元列可表达多个集合的成员关系，交集按成员组合互斥计数。",cols=s$binary,id=sid))
  }
  if (want %in% c("line","area")) {
    x <- first(c(tm,val))
    yset <- setdiff(val,x)
    y <- first(c(intersect(center,yset),yset))
    if (!length(x) || !length(y) || (!length(tm) && !is.ordered(d[[x]])))
      ask("请明确横轴的时间或有序变量、单位及纵轴指标。")
    if (length(yset)>1 && !length(intersect(center,yset))) ask("有多个数值指标，要随时间跟踪哪一项？")
    track <- if (isTRUE(s$repeated)) sid
    if (length(x) && is.character(d[[x]])) ask("时间包含文本标签，正确的先后顺序是什么？")
    if (length(x) && anyDuplicated(d[unique(c(x,group,track))]))
      ask("同一序列在同一时点有多行，请确认个体编号或汇总口径，避免跨个体连线。")
    if (want=="area" && !grepl("堆[叠积]|stack",tolower(goal))) ask("希望展示单条曲线下的面积、重叠变化，还是可加总的组成？")
    return(make(want,"沿有序横轴连接同一序列，保留观测时点和变化方向。",c("scatter","area"),x=x,y=y,group=group,id=track))
  }
  if (want=="relationship") want <- if(length(val)>2) "corr" else "scatter"
  if (want %in% c("pca","pcoa","nmds","corr","heatmap","annotated","mantel","polar")) {
    cols <- if(want %in% c("pca","corr")) feat else val
    if (length(cols)<2L) ask("请指出至少两个适用的数值指标，并核对常数列。")
    if (want %in% c("pca","pcoa","nmds","mantel") && anyNA(d[cols])) ask("矩阵有缺失，研究允许哪种缺失处理规则？")
    if (want %in% c("pcoa","nmds")) ask("请确认样本方向、距离定义及预处理方式。")
    if (want=="mantel") ask("请给出两组变量或距离矩阵、样本对齐键、距离度量及置换限制。")
    why <- switch(want,corr="比较多列数值指标的两两相关方向与强度。",
       pca="以主成分概括数值特征的主要线性变异，检查样本结构。",
       pcoa="在主坐标轴上展示样本间的距离结构。",nmds="按适用距离的秩次展示样本间差异。",mantel="用矩阵及连线展示经核验的距离关联结果。",
       "矩阵的行列与颜色共同展示多变量模式。")
    return(make(want,why,c("heatmap",if(nrow(d)>=3) "pca" else "corr"),cols=cols,group=group,id=sid))
  }
  if (want %in% c("scatter","bubble")) {
    if (length(val)<2L || (want=="bubble" && length(val)<3L))
      ask(if(want=="bubble") "请指出横纵轴数值字段及气泡大小字段。" else "请指出横纵轴数值字段。")
    if (length(val)>if(want=="bubble") 3L else 2L) ask("有多个候选指标，哪两个是横轴、纵轴？")
    return(make(want,"逐点展示两项观测的关系，可检查离群值、非线性与分组差异。",if(length(feat)>=2) "corr" else character(),
       x=first(val),y=first(val[-1]),group=group,size=if(want=="bubble") first(val[-c(1,2)])))
  }
  if (want %in% c("raincloud","violin","box","bar","lollipop","stacked","distribution","histogram")) {
    y <- first(c(center,val))
    if (!length(y)) ask("哪一列是待展示的数值？如需计数，请确认每行的计数单位。")
    if (length(val)>1 && !length(center)) ask("请明确要比较的数值指标。")
    if (want=="histogram" || (!length(axis) && want=="distribution"))
      return(make("histogram","单个数值指标可用频数分布展示集中位置和离散程度。",x=y))
    if (!length(axis)) ask("哪一列标识类别或实验组？")
    sparse <- FALSE
    if (length(axis) && length(y)) {
      n <- tapply(d[[y]],d[[axis]],function(z) sum(is.finite(z)))
      uniq <- tapply(d[[y]],d[[axis]],function(z) length(unique(z[is.finite(z)])))
      if (all(is.na(n)) || !length(n)) ask("分组字段没有有效观测，请核对。")
      sparse <- any(n<5L | uniq<3L,na.rm=TRUE)
      if (want=="distribution") {
        want <- if (all(n<=1L,na.rm=TRUE)) "lollipop" else
          if (sparse || length(n)>10) "box" else "raincloud"
      }
      if (want %in% c("bar","lollipop") && any(n>1L,na.rm=TRUE)) ask("每类有多条记录，应展示原始分布、计数还是指定统计量？")
      if (want %in% c("box","violin","raincloud") && grepl("汇总",s$layout))
        ask("各行是否为原始观测？不能把组均值或模型输出当作个体分布。")
    }
    if (isTRUE(s$repeated) && want %in% c("box","violin","raincloud"))
      ask("同一编号多次出现，是配对、重复测量还是编号在组内重复使用？")
    if (want %in% c("bar","lollipop","stacked")) {
      layer <- if(want=="stacked") first(setdiff(s$categorical,axis))
      if(want=="stacked" && !length(layer)) ask("请指出可相加的组成类别及总量单位。")
      return(make(want,"按类别直接展示各条目数值，不生成不存在的组内分布。",if(want!="stacked") c("bar","lollipop") else character(),x=axis,y=y,group=layer))
    }
    return(make(want, if(want=="box") "组内观测较少或类别多时，用箱线和原始点保留可见观测。" else
      "比较各组原始观测、分布形状及中心位置。", if(sparse) "box" else c("box","violin","raincloud"),x=axis,y=y))
  }
  ask("请明确对象、起止位置或连接两端、权重及其单位。")
  make(want,"研究目的已指定图型，需结合数据语义核对映射。")
}

ky_report <- function(d, rec=ky_recommend(d)) {
  d <- ky_frame(d)
  s <- ky_inspect(d)
  v <- s$variables
  g <- names(s$groups)
  c(sprintf("%d 行 × %d 列，%d 个数值候选，缺失 %d 格，无穷值 %d 格。%s。",
    s$nrow,s$ncol,length(s$measure),sum(v$missing),sum(v$infinite),s$layout),
    if(length(s$id)) sprintf("%s 有 %d 个非缺失唯一编号，独立样本数需按设计核实。",s$id,s$sample_n),
    if(length(g)) paste("分组候选",paste(vapply(head(g,4),function(n) {
      a <- s$groups[[n]]
      if(length(a)<=8) paste0(n,"（",paste(names(a),as.integer(a),sep="=",collapse="，"),"）")
      else paste0(n,"（",length(a)," 个水平）")
    },character(1)),collapse="、")),
    if(length(s$time)) paste("时间候选",paste(s$time,collapse="、")),
    if(length(s$measure)) paste("数值摘要",paste(vapply(head(s$measure,4),function(n) {
      a <- v[v$name==n,]
      sprintf("%s 有限值 %d，中位数 %.4g，四分位数 [%.4g, %.4g]",n,a$n-a$infinite,a$median,a$q1,a$q3)
    },character(1)),collapse="。")),
    if(rec$chart=="scatter" && length(rec$fields$x) && length(rec$fields$y)) {
      z <- s$relations
      if(nrow(z)) {
        z <- z[z$x %in% c(rec$fields$x,rec$fields$y) & z$y %in% c(rec$fields$x,rec$fields$y),,drop=FALSE]
        if(nrow(z) && z$n[1]>=3 && is.finite(z$r[1])) sprintf("原表完整观测对 %d，描述性 Pearson r = %.3f。",z$n[1],z$r[1])
      }
    },
    s$notes,
    paste("推荐",rec$chart,rec$reason),
    if(length(rec$alternatives)) paste("备选",paste(rec$alternatives,collapse="、")),
    if(length(rec$questions)) paste("需确认",rec$questions))
}

ky_inspect <- function(d) {
  d <- ky_frame(d)
  nm <- names(d)
  key <- ky_key(nm)
  named <- function(regex) nm[grepl(regex,key,perl=TRUE)]
  first <- function(x) head(x, 1L)
  numeric_names <- nm[vapply(d, is.numeric, logical(1))]
  dates <- nm[vapply(d, function(z) inherits(z,c("Date","POSIXt")), logical(1))]
  ids <- named(ky_id_pattern)
  # 受试者编号优先于每行唯一的采样号；仅报告重复结构，不假定独立性或配对设计。
  ids <- c(ids[grepl("subject|donor|patient|animal|mouse|participant|pair|患者|受试|个体|配对",ky_key(ids))],ids)
  id <- first(unique(ids))
  time <- setdiff(unique(c(dates,named("^(date|datetime|time|times|timestamp|visit|week|month|year|day|hour|minute|followup|日期|时间|时点|天数|随访|年份|周次|月份|年|月|日|时间点|时间序列|采样时间)(point|points|days|day|weeks|months|years|hours|mins|min|h|d|s|天|月|年|小时|分钟|点)?$"))),ids)
  count <- vapply(d, function(z) length(unique(z[!is.na(z)])), integer(1))
  explicit_groups <- named("^(group|groups|arm|treat|treatment|condition|class|cohort|genotype|dose|sex|gender|batch|cluster|comparison|contrast|category|site|type|species|series|分组|组别|组|处理|条件|类别|实验组|试验组|处理组|组名|样本组|性别|分类|品种|物种|剂量组|批次|比较|比较组|比较组合|对比组|细胞类型|细胞群|系列)(id|name|group|组|组别|名称|编号)?$")
  # 大量不同的数值剂量更像连续暴露，不宜逐值当作独立组别。
  explicit_groups <- setdiff(explicit_groups,intersect(numeric_names,nm[key=="dose" & count>8]))
  labels <- named("^(gene|symbol|protein|marker|label|name|feature|snp|基因|标记|蛋白|名称|标签|特征)(name|symbol|id|名称|名|编号)?$")
  categorical <- setdiff(union(explicit_groups,setdiff(nm,numeric_names)), c(ids,time,labels))
  groups <- intersect(categorical, nm[count > 0 & (count < nrow(d) | nm %in% explicit_groups)])
  # 二元变量可表示集合成员，也可能是结局或协变量。留给推荐阶段结合目的判断。
  binary <- setdiff(nm[vapply(d, function(z) {
    z <- unique(z[!is.na(z)])
    length(z)>0 && length(z)<=2 && (is.logical(z) || all(as.character(z) %in% c("0","1")))
  }, logical(1))], c(ids,time,explicit_groups))
  measure <- setdiff(numeric_names, c(ids,time,explicit_groups))
  summary_keys <- named("^(估计值?|均值|平均值|中位数|标准误|标准差|样本量|置信区间|上限|下限|mean|average|median|estimate|est|sd|se|sem|stderr|n|count|ci|ci95|lower|upper|lwr|upr|low|high|padj|fdr|pvalue|log2fc|log2foldchange)(95|ci|lower|upper|low|high|下限|上限|值)?$")
  layout <- if (length(summary_keys) >= 2L) "疑似汇总或模型输出" else if (length(summary_keys)) "可能含汇总字段" else "逐行观测或矩阵，需核对行单位"
  vars <- do.call(rbind, lapply(nm, function(n) {
    z <- d[[n]]
    type <- if (n %in% ids) "标识" else if (n %in% time) "时间候选" else if (n %in% labels)
      "标签" else if (n %in% explicit_groups) "分组" else if (n %in% binary) "二元" else if (n %in% numeric_names)
      "数值" else "分类或文本"
    num <- n %in% numeric_names
    vals <- if (num) z[is.finite(z)] else numeric()
    qu <- stats::quantile(vals, c(0,.25,.5,.75,1), names=FALSE)
    iq <- qu[4]-qu[2]
    extreme <- if (length(vals)>=4) sum(vals < qu[2]-1.5*iq | vals > qu[4]+1.5*iq) else NA_integer_
    data.frame(name=n, storage=class(z)[1], type=type, n=sum(!is.na(z)), unique=count[[n]],
      missing=sum(is.na(z)), infinite=if(num) sum(is.infinite(z)) else 0L,
      min=qu[1], q1=qu[2], median=qu[3], q3=qu[4], max=qu[5],
      mean=if(length(vals)) mean(vals) else NA_real_, sd=stats::sd(vals), iqr_flags=extreme)
  }))
  # 只探查带变异的数值列；成对完整值的样本数与相关系数一并返回。
  cols <- intersect(measure,vars$name[vars$unique>1 & is.finite(vars$sd) & vars$sd>0])
  notes <- character()
  if(length(setdiff(measure,cols))) notes <- c(notes,"相关与 PCA 候选已排除常数或有效值不足的列，请核对原始变量表。")
  if (length(cols)>32L) notes <- c(notes,"变量多，相关探查仅覆盖前 32 个有变异的数值字段。")
  relcols <- head(cols,32L)
  relations <- data.frame()
  if (length(relcols)>1) {
    m <- as.matrix(d[relcols]); m[!is.finite(m)] <- NA_real_
    n <- crossprod(!is.na(m))
    r <- suppressWarnings(stats::cor(m, use="pairwise.complete.obs"))
    ix <- which(upper.tri(r),arr.ind=TRUE)
    relations <- data.frame(x=relcols[ix[,1]], y=relcols[ix[,2]], n=n[ix], r=r[ix])
    relations <- relations[order(abs(relations$r),decreasing=TRUE),,drop=FALSE]
  }
  repeated <- paired <- NA
  sample_n <- NA_integer_
  if (length(id)) {
    sid <- d[[id]]
    sample_n <- count[[id]]
    repeated <- anyDuplicated(sid[!is.na(sid)])>0L
    if (repeated) notes <- c(notes, sprintf("%s 有重复，请区分独立单位、重复采样与技术重复。", id))
    axis <- first(c(time,groups))
    if (length(axis) && count[[axis]]==2L && sample_n>0L) {
      a <- d[[axis]]
      paired <- !anyNA(sid) && !anyNA(a) && nrow(d)==2*sample_n && !anyDuplicated(data.frame(sid,a))
      if (paired) notes <- c(notes, "每个编号在两个水平各出现一次，结构上可配对，设计仍需核实。")
    }
    if (anyNA(sid)) notes <- c(notes,"编号含缺失，唯一编号数仅统计非缺失部分。")
  }
  if (any(vars$missing>0)) notes <- c(notes,"存在缺失，按所用字段报告有效数及排除原因，不自动填补。")
  if (any(vars$infinite>0)) notes <- c(notes,"存在无穷值，需核对来源与变换。")
  if (any(vars$iqr_flags>0,na.rm=TRUE)) notes <- c(notes,"四分位距围栏仅标记潜在极端值，保留原始观测。")
  list(nrow=nrow(d),ncol=ncol(d),variables=vars,groups=lapply(d[groups],function(x) table(x,useNA="ifany")),
       sample_n=sample_n,id=id,time=time,repeated=repeated,paired=paired,layout=layout,relations=relations,notes=notes,
       measure=measure,variable_cols=cols,binary=binary,labels=labels,categorical=categorical,explicit_groups=explicit_groups)
}
